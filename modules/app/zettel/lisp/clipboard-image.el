;;; clipboard-image.el --- images in the composer, pasted from the clipboard -*- lexical-binding: t; -*-

;;; Commentary:

;; PASTING AN IMAGE IS PASTING.  When the system clipboard holds an image
;; and no text, the composer's ordinary paste commands (`yank', `C-y',
;; `s-v', evil's `p' and `P') put the IMAGE at point instead of text: a
;; screenshot (Cmd-Ctrl-Shift-4), an image copied in a browser, or a
;; picture copied from Preview all paste the way words do.  With text on
;; the clipboard the paste is the ordinary one.  `C-c C-i' attaches the
;; clipboard's image even when text rides beside it.
;;
;; AN IMAGE IS ONE CHARACTER OF THE COMPOSER'S TEXT.  It is inserted where
;; the paste happened, drawn as the image itself (a thumbnail
;; `zettel-workspace-image-thumbnail-height' pixels tall; a frame that cannot
;; draw images shows "[Copied Image]"), and clicking it opens it large over
;; the feed, in the webapp (`OpenFeedImage').  It carries
;; `zettel-workspace--input-image-marker-property' (input.el), whose value names
;; the file and its MIME type, and that property is the whole record:
;; input.el reads the buffer in order, so words and images are submitted
;; as the `UserSaid' blocks they stand as, and deleting, killing or
;; yanking the character detaches, removes or moves the image.  One
;; character, so one keystroke deletes it.
;;
;; THE CLIPBOARD IS READ THROUGH EMACS'S OWN SELECTION API, on every
;; platform: `gui-get-selection' names the clipboard's types (TARGETS) and
;; hands back an image type's bytes.  The bytes are written into the
;; workspace's image directory under a name derived from their digest, so
;; pasting the same image twice is one file.  A TIFF-only clipboard (some
;; macOS apps) is converted to PNG with `sips', because the vendor takes
;; PNG, JPEG, GIF and WebP only; elsewhere a TIFF-only clipboard is a
;; reported refusal.
;;
;; Every shell-out and every clipboard read goes through an external-
;; boundary wrapper -- `zettel-workspace--image-call-process' and
;; `zettel-workspace--image-clipboard-selection' -- each registered in
;; `zettel-workspace--external-boundary-functions' (core.el) so the batch test
;; harness stubs the boundary instead of reaching the host.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'image)
(require 'seq)
(require 'cl-lib)

(declare-function zettel-workspace--buffer-owner "zettel-workspace-core" (buf))
(declare-function zettel-workspace--input-image-present-p "zettel-workspace-input" (path))
(declare-function zettel-workspace--input-open-feed-image "zettel-workspace-input" (ws image))
(declare-function zettel-workspace--write-file-atomically "zettel-workspace-core" (file text &optional binary))
(declare-function zettel-workspace-refill-keymap "zettel-workspace-core" (map fill))
(declare-function zettel-workspace--ws-current-name "zettel-workspace-workspace" ())
(declare-function zettel-workspace--ws-dir "zettel-workspace-status" (ws))
(declare-function evil-paste-after "evil-commands")
(declare-function evil-paste-before "evil-commands")
(defvar zettel-workspace-input-mode-map)
(defvar evil-this-register)
;; Defined by input.el, which loads first; the marker this file inserts
;; and the reader that turns it into an `ImageBlock' name the SAME
;; property, from one declaration.
(defvar zettel-workspace--input-image-marker-property)

(defcustom zettel-workspace-image-thumbnail-height 40
  "Pixel height every image in the composer is drawn at, large or small.
A third of the feed's thumbnail height (proto/vocab/image-thumbnail.json):
the composer's images are small previews, the feed's are read.
Affects display only; the agent is sent the image file itself."
  :type 'integer
  :group 'zettel-workspace)

(defcustom zettel-workspace-image-thumbnail-max-width 160
  "Pixel width no image in the composer is drawn wider than.
A very wide image is scaled down to it, keeping its aspect ratio, rather
than drawn at the full thumbnail height."
  :type 'integer
  :group 'zettel-workspace)

(defconst zettel-workspace--image-subdir ".claude/emacs/images/"
  "Workspace-relative directory pasted images are written to.
Under `.claude/emacs/', which is the workspace's own Emacs-side data
directory: the file lives and dies with the workspace that pasted it.")

(defconst zettel-workspace--image-marker-text "\ufffc"
  "The one character that stands for an image in the composer's text.
U+FFFC OBJECT REPLACEMENT CHARACTER: what it is is said by the
`zettel-workspace--input-image-marker-property' it carries, and what is drawn
is said by its `display'.")

(defconst zettel-workspace--image-fallback-display "[Copied Image]"
  "What an image is drawn as in a frame that cannot draw images.")

(defconst zettel-workspace--image-missing-display "[Image no longer available]"
  "What an image whose file is gone is drawn as (its worktree was deleted).
The feed says the same words in the same place: both sides are asserted
against proto/vocab/image-thumbnail.json.")

;;;; ---- External boundary ----------------------------------------------------

(defun zettel-workspace--image-call-process (program &rest args)
  "Run PROGRAM with ARGS synchronously; return its exit code (output discarded).
An external-boundary wrapper for `sips';
registered in `zettel-workspace--external-boundary-functions' (core.el) so
tests stub it via `cl-letf' rather than shelling out."
  (apply #'call-process program nil nil nil args)) ;; ALLOW-EXTERNAL-BOUNDARY

(defun zettel-workspace--image-clipboard-selection (type)
  "Return the system clipboard's TYPE selection, or nil when it has none.
TYPE `TARGETS' answers the vector of types the clipboard holds; an image
MIME type such as `image/png' answers that image's bytes as a unibyte
string.  The clipboard is external state, so this is a boundary of its
own and is registered in `zettel-workspace--external-boundary-functions'
\(core.el): a test decides what the clipboard holds."
  (gui-get-selection 'CLIPBOARD type)) ;; ALLOW-EXTERNAL-BOUNDARY

;;;; ---- What the clipboard holds ---------------------------------------------

(defconst zettel-workspace--image-clipboard-types
  '((image/png "png" "image/png")
    (image/jpeg "jpg" "image/jpeg")
    (image/gif "gif" "image/gif")
    (image/webp "webp" "image/webp")
    (image/tiff "tiff" "image/png"))
  "The clipboard image types a paste takes, in preference order.
Each entry is (TARGET EXTENSION ATTACHED-MEDIA-TYPE).  The first four are
attached as they are; `image/tiff' is the last resort and is converted
to PNG (`zettel-workspace--image-convert-tiff'), so it is attached as PNG.")

(defconst zettel-workspace--image-text-targets
  '(STRING UTF8_STRING TEXT COMPOUND_TEXT text/plain text/plain\;charset=utf-8)
  "Clipboard types that mean the clipboard holds TEXT.
Text on the clipboard makes a paste the ordinary text paste even when an
image rides beside it (a file copied in Finder carries its name AND its
icon), because the words are what the user copied.")

(defun zettel-workspace--image-clipboard-targets (&optional ws)
  "Return the list of types the clipboard holds, as symbols."
  (let* ((targets (zettel-workspace--image-clipboard-selection 'TARGETS))
         (listed (cond ((vectorp targets) (append targets nil))
                       ((listp targets) targets)
                       (t nil))))
    (zettel-workspace--log ws "clipboard-image: clipboard targets={targets}" :targets (prin1-to-string listed))
    listed))

(defun zettel-workspace--image-clipboard-image-type (targets)
  "Return the entry of `zettel-workspace--image-clipboard-types' TARGETS offers, or
nil."
  (seq-find (lambda (entry) (memq (car entry) targets))
            zettel-workspace--image-clipboard-types))

(defun zettel-workspace--image-clipboard-paste-type (&optional ws)
  "Return the image type a paste in WS's composer should take, or nil.
Nil when the clipboard holds text, or holds no image this file takes;
the paste is then the ordinary one."
  (let* ((targets (zettel-workspace--image-clipboard-targets ws))
         (text (seq-some (lambda (target) (memq target targets))
                         zettel-workspace--image-text-targets))
         (image (zettel-workspace--image-clipboard-image-type targets))
         (paste (and image (not text) image)))
    (zettel-workspace--log ws "clipboard-image: paste decision text={text} image={image} paste={paste}"
                     :text (and text t) :image (car image) :paste (car paste))
    paste))

;;;; ---- Capture --------------------------------------------------------------

(defun zettel-workspace--image-ensure-dir (scope dir)
  "Return DIR, creating it, recording the step under log SCOPE."
  (let ((already-exists (file-directory-p dir)))
    (zettel-workspace--log scope
                     "clipboard-image: ensure image directory path={path} already-exists={already_exists}"
                     :path dir :already_exists already-exists)
    (make-directory dir t)
    dir))

(defun zettel-workspace--image-dir (ws)
  "Return (creating) the pasted-image directory for workspace WS."
  (zettel-workspace--image-ensure-dir
   ws (expand-file-name zettel-workspace--image-subdir (zettel-workspace--ws-dir ws))))

(defun zettel-workspace--image-path (dir data extension)
  "Return the path under DIR that image bytes DATA are kept at.
Named by the bytes' digest, so the same image pasted twice is one file
and a name never stands for two different images."
  (expand-file-name (format "clip-%s.%s" (substring (secure-hash 'sha256 data) 0 16) extension)
                    dir))

(defun zettel-workspace--image-write (path data &optional ws)
  "Write image bytes DATA to PATH, unless PATH already holds them.
The write is ATOMIC, and that is what makes skipping an existing PATH
sound: a file under a digest's name is only ever the whole image.  A
failed write is recorded at error with its cause and re-signalled."
  (if (file-exists-p path)
      (zettel-workspace--log ws "clipboard-image: image already kept path={path}" :path path)
    (condition-case err
        (zettel-workspace--write-file-atomically path data t)
      (error
       (zettel-workspace--error ws "clipboard-image: image write failed path={path} bytes={bytes} err={err}"
                          :path path :bytes (length data) :err (prin1-to-string err))
       (signal (car err) (cdr err))))
    (zettel-workspace--log ws "clipboard-image: image written path={path} bytes={bytes}" :path path :bytes (length data))))

(defun zettel-workspace--image-convert-tiff (tiff &optional ws)
  "Convert the TIFF file at path TIFF to PNG beside it; return the PNG's path.
macOS only, through `sips'; anywhere else, and on a failed conversion,
the refusal is recorded at error and signalled as a `user-error'."
  (let ((png (concat (file-name-sans-extension tiff) ".png")))
    (unless (eq system-type 'darwin)
      (zettel-workspace--error ws "clipboard-image: tiff conversion unsupported system-type={system_type} tiff={tiff}"
                         :system_type system-type :tiff tiff)
      (user-error "zettel: the clipboard image is a TIFF, which cannot be converted on %s"
                  system-type))
    (if (file-exists-p png)
        (zettel-workspace--log ws "clipboard-image: converted image already kept path={path}" :path png)
      (let ((exit (zettel-workspace--image-call-process "sips" "-s" "format" "png" tiff "--out" png)))
        (zettel-workspace--log ws "clipboard-image: tiff conversion tiff={tiff} png={png} exit={exit}" :tiff tiff :png png :exit exit)
        (unless (and (eq 0 exit) (file-exists-p png))
          (zettel-workspace--error ws "clipboard-image: tiff conversion failed tiff={tiff} png={png} exit={exit}"
                             :tiff tiff :png png :exit exit)
          (user-error "zettel: the clipboard image could not be converted to PNG"))))
    png))

(defun zettel-workspace--image-capture (ws entry)
  "Keep the clipboard's ENTRY image for WS; return (PATH . MEDIA-TYPE).
The image is kept in WS\='s own image directory
\=(`zettel-workspace--image-capture-into')."
  (zettel-workspace--image-capture-into ws (lambda () (zettel-workspace--image-dir ws)) entry))

(defun zettel-workspace--image-capture-into (scope dir-fn entry)
  "Keep the clipboard's ENTRY image in the directory DIR-FN answers.
Return (PATH . MEDIA-TYPE).  SCOPE is the log scope every step records
under.  ENTRY is one of `zettel-workspace--image-clipboard-types'.  A clipboard
that answers no bytes for it is recorded at error and signalled as a
`user-error' -- an empty attachment would be a silent no-op the user
could not tell from a successful one.  DIR-FN is called only once the
bytes are in hand, so a refused paste makes no directory."
  (pcase-let* ((`(,target ,extension ,media-type) entry)
               (data (zettel-workspace--image-clipboard-selection target)))
    (unless (and (stringp data) (> (length data) 0))
      (zettel-workspace--error scope "clipboard-image: clipboard answered no image bytes target={target}" :target target)
      (user-error "zettel: no image found on the clipboard"))
    (let* ((path (zettel-workspace--image-path (funcall dir-fn) data extension)))
      (zettel-workspace--image-write path data scope)
      (cons (if (eq target 'image/tiff) (zettel-workspace--image-convert-tiff path scope) path)
            media-type))))

;;;; ---- The image in the composer ------------------------------------------

(defun zettel-workspace--image-display (path &optional ws)
  "Return the `display' an image at PATH is drawn with in the composer.
The image itself, scaled to `zettel-workspace-image-thumbnail-height' pixels
tall (up or down) and no wider than
`zettel-workspace-image-thumbnail-max-width',
when this frame draws images; otherwise
`zettel-workspace--image-fallback-display'."
  (let* ((drawable (display-images-p))
         (image (and drawable
                     (create-image path nil nil
                                   :height zettel-workspace-image-thumbnail-height
                                   :max-width zettel-workspace-image-thumbnail-max-width
                                   :ascent 'center))))
    (zettel-workspace--log ws "clipboard-image: display path={path} drawable={drawable} image={image}"
                     :path path :drawable drawable :image (and image t))
    (or image zettel-workspace--image-fallback-display)))

(defvar zettel-workspace--image-marker-map (make-sparse-keymap)
  "Keymap on an image in the composer: a click opens it.")

(zettel-workspace-refill-keymap
 zettel-workspace--image-marker-map
 (lambda (map) (define-key map [mouse-1] #'zettel-workspace-input-open-image-at-mouse)))

(defun zettel-workspace--image-marker (path media-type)
  "Return the one-character composer string that stands for the image at PATH.
See `zettel-workspace--image-marker-text'.  It carries the image's record and
nothing drawn: how it looks and what a click does are DERIVED from that
record each time it is drawn (`zettel-workspace--image-decorate'), so an image
recalled from history or yanked back is drawn from what is true now.
`rear-nonsticky' keeps the words typed after it the user's own."
  (propertize zettel-workspace--image-marker-text
              zettel-workspace--input-image-marker-property (list :path path :media-type media-type)
              'rear-nonsticky t))

(defun zettel-workspace--image-decorate (start end)
  "Draw every image character between START and END from its record.
A `jit-lock' function, so it runs whenever that text is about to be
drawn after a change -- an insertion, a yank, a history recall.  An
image whose file exists is drawn as the image and opens on a click; one
whose file is gone is drawn as `zettel-workspace--image-missing-display' and
opens nothing."
  (let ((ws (zettel-workspace--buffer-owner (current-buffer)))
        (pos start))
    (with-silent-modifications
      (while (< pos end)
        (let ((image (get-text-property pos zettel-workspace--input-image-marker-property))
              (next (min end (next-single-property-change
                              pos zettel-workspace--input-image-marker-property nil end))))
          (when image
            (dotimes (i (- next pos))
              (let* ((at (+ pos i))
                     (image (get-text-property at zettel-workspace--input-image-marker-property))
                     (path (plist-get image :path)))
                (if (zettel-workspace--input-image-present-p path)
                    (add-text-properties
                     at (1+ at)
                     (list 'display (zettel-workspace--image-display path ws)
                           'keymap zettel-workspace--image-marker-map
                           'mouse-face 'highlight
                           'help-echo (format "mouse-1: show %s over the feed" path)))
                  (zettel-workspace--log ws "clipboard-image: drawn as no longer available path={path}" :path path)
                  (remove-list-of-text-properties at (1+ at) '(keymap mouse-face))
                  (add-text-properties
                   at (1+ at)
                   (list 'display zettel-workspace--image-missing-display
                         'help-echo (format "%s no longer exists" path)))))))
          (setq pos next))))))

(defun zettel-workspace--image-enable-decoration ()
  "Have this composer draw its images (`zettel-workspace--image-decorate')."
  (jit-lock-register #'zettel-workspace--image-decorate))

(add-hook 'zettel-workspace-input-mode-hook #'zettel-workspace--image-enable-decoration)
;; A reload reaches composers that already exist, which the mode hook
;; never will again.
(dolist (buffer (buffer-list))
  (with-current-buffer buffer
    (when (derived-mode-p 'zettel-workspace-input-mode)
      (zettel-workspace--image-enable-decoration))))

;;;###autoload
(defun zettel-workspace-input-attach-image (path media-type)
  "Put the image at PATH (MIME MEDIA-TYPE) into THIS composer at point.
The ONE entry point that attaches an image: a paste, `C-c C-i' and a
rollback's refill all come through here, in the CURRENT buffer, which
must be a composer.  Returns the image character's position.

The file is NOT read here: an `ImageBlock' carries a REFERENCE, and the
daemon and the shim run on this same host, so the path is the whole
payload."
  (unless (derived-mode-p 'zettel-workspace-input-mode)
    (zettel-workspace--fatal '(:zettel-workspace-central "the attachment request has no composer workspace")
                       "elisp.input.attach-outside-composer buffer={buffer} path={path}"
                       :buffer (buffer-name) :path path))
  (let ((ws (zettel-workspace--buffer-owner (current-buffer)))
        (at (point)))
    (insert (zettel-workspace--image-marker path media-type))
    (zettel-workspace--info ws "elisp.input.attached ws={ws} path={path} media-type={media_type} at={at}"
                      :ws ws :path path :media_type media-type :at at)
    at))

(defun zettel-workspace--image-open (image ws)
  "Open IMAGE, a composer image (:path :media-type), large over WS's feed.
The webapp draws it over the feed's rows
(`zettel-workspace--input-open-feed-image').
A file that is gone (its worktree was deleted) is recorded at info and
signalled as a `user-error'; nothing is asked of the daemon."
  (let ((path (plist-get image :path)))
    (unless (zettel-workspace--input-image-present-p path)
      (zettel-workspace--info ws "clipboard-image: open refused, file missing path={path}" :path path)
      (user-error "zettel: the image %s no longer exists" path))
    (zettel-workspace--log ws "clipboard-image: opening over the feed path={path}" :path path)
    (zettel-workspace--input-open-feed-image ws image)))

(defun zettel-workspace-input-open-image-at-mouse (event)
  "Open the composer image clicked in EVENT large over the workspace's feed."
  (interactive "e")
  (let* ((position (event-start event))
         (buffer (window-buffer (posn-window position)))
         (image (with-current-buffer buffer
                  (get-text-property (posn-point position)
                                     zettel-workspace--input-image-marker-property)))
         (ws (zettel-workspace--buffer-owner buffer)))
    (unless image
      (zettel-workspace--fatal ws "clipboard-image: a click opened no image buffer={buffer} point={point}"
                         :buffer (buffer-name buffer) :point (posn-point position)))
    (zettel-workspace--image-open image ws)))

;;;; ---- Pasting --------------------------------------------------------------

(defun zettel-workspace--image-attach-clipboard (ws entry)
  "Keep the clipboard's ENTRY image for WS and attach it at point; return its path."
  (pcase-let ((`(,path . ,media-type) (zettel-workspace--image-capture ws entry)))
    (zettel-workspace-input-attach-image path media-type)
    (zettel-workspace--info ws "clipboard-image: pasted ws={ws} path={path} media-type={media_type}"
                      :ws ws :path path :media_type media-type)
    path))

;; THE PASTE DECISIONS ARE SHARED by every place an image is pasted into
;; -- the composer and a creation prompt's minibuffer -- and each takes
;; ATTACH, the one function that keeps the clipboard's ENTRY image and puts
;; it at point THERE, so the two places differ only in what they insert.

(defun zettel-workspace--image-attach-forced (scope attach)
  "Run ATTACH on the clipboard's image, even when text rides beside it.
SCOPE is the log scope.  Signals a `user-error' when the clipboard holds
no image."
  (let ((entry (zettel-workspace--image-clipboard-image-type (zettel-workspace--image-clipboard-targets scope))))
    (unless entry
      (zettel-workspace--log scope "clipboard-image: attach refused, no image on the clipboard")
      (user-error "zettel: no image found on the clipboard"))
    (funcall attach entry)))

(defun zettel-workspace--image-yank (scope attach)
  "Run ATTACH on the clipboard's image, or `yank' as usual.
The image is pasted when the clipboard holds one and no text, and no
prefix argument asks for an older kill.  SCOPE is the log scope."
  (let ((entry (and (null current-prefix-arg) (zettel-workspace--image-clipboard-paste-type scope))))
    (if entry
        (funcall attach entry)
      (setq this-command 'yank)
      (call-interactively #'yank))))

(defun zettel-workspace--image-evil-paste (command after scope attach)
  "Run ATTACH on the clipboard's image for evil's COMMAND, or run COMMAND.
AFTER says the image goes after the cursor's character, as `p' pastes.
The image is pasted only for the unnamed or a clipboard register: a named
register holds what the user put in it.  SCOPE is the log scope."
  (let* ((register (bound-and-true-p evil-this-register))
         (entry (and (memq register '(nil ?+ ?*))
                     (zettel-workspace--image-clipboard-paste-type scope))))
    (if (null entry)
        (progn
          (setq this-command command)
          (call-interactively command))
      (when (and after (not (eolp))) (forward-char))
      (funcall attach entry))))

(defun zettel-workspace--image-composer-attach ()
  "Return the composer's ATTACH: keep an entry's image for the current workspace."
  (let ((ws (zettel-workspace--ws-current-name)))
    (lambda (entry) (zettel-workspace--image-attach-clipboard ws entry))))

;;;###autoload
(defun zettel-workspace-attach-clipboard-image ()
  "Attach the clipboard's image at point, even when text rides beside it.
Signals a `user-error' when the clipboard holds no image."
  (interactive)
  (zettel-workspace--image-attach-forced (zettel-workspace--ws-current-name) (zettel-workspace--image-composer-attach)))

(defun zettel-workspace-input-yank ()
  "Paste the clipboard's image at point, or `yank' as usual.
The image is pasted when the clipboard holds one and no text, and no
prefix argument asks for an older kill."
  (interactive "*")
  (zettel-workspace--image-yank (zettel-workspace--ws-current-name) (zettel-workspace--image-composer-attach)))

(defun zettel-workspace-input-evil-paste-after ()
  "Evil's `p' in the composer: the clipboard's image, or `evil-paste-after'."
  (interactive "*")
  (zettel-workspace--image-evil-paste #'evil-paste-after t (zettel-workspace--ws-current-name)
                                (zettel-workspace--image-composer-attach)))

(defun zettel-workspace-input-evil-paste-before ()
  "Evil's `P' in the composer: the clipboard's image, or `evil-paste-before'."
  (interactive "*")
  (zettel-workspace--image-evil-paste #'evil-paste-before nil (zettel-workspace--ws-current-name)
                                (zettel-workspace--image-composer-attach)))

;;;; ---- Pasting into a creation prompt -------------------------------------
;;
;; A CREATION PROMPT READ IN THE MINIBUFFER (`SPC TAB o', `SPC TAB n', a
;; fork's prompt) TAKES PASTED IMAGES TOO, by the same paste keys and the
;; same decisions.  The image is the same one marker character the composer
;; uses, carrying the same `zettel-workspace--input-image-marker-property', so
;; `zettel-workspace--input-string-parts' reads the prompt's text as words and
;; images exactly as it reads the composer's.  It is DRAWN as
;; `zettel-workspace--image-prompt-display' rather than as a thumbnail: a
;; one-line minibuffer has no room for a picture.  The workspace the prompt
;; creates does not exist yet, so the image is kept in the process-wide
;; `zettel-workspace--image-prompt-subdir'.

(defconst zettel-workspace--image-prompt-display "[pasted image]"
  "What an image pasted into a creation prompt\='s minibuffer is drawn as.")

(defconst zettel-workspace--image-prompt-subdir "prompt-images/"
  "Where images pasted into a creation prompt are kept, under the global state dir.
Process-wide, because the prompt is read before the workspace it creates
exists, and from any workspace or none.")

(defconst zettel-workspace--image-prompt-log-scope
  '(:zettel-workspace-central "a creation prompt's pasted image belongs to no workspace yet")
  "The log scope an image pasted into a creation prompt records under.")

(declare-function zettel-workspace--global-state-file "zettel-workspace-core" (relative))

(defun zettel-workspace--image-prompt-marker (path media-type)
  "Return the one-character prompt string that stands for the image at PATH.
The composer\='s marker (`zettel-workspace--image-marker'), drawn as
`zettel-workspace--image-prompt-display': the `display' rides the character,
because a minibuffer runs no decoration of its own."
  (let ((marker (zettel-workspace--image-marker path media-type)))
    (put-text-property 0 1 'display zettel-workspace--image-prompt-display marker)
    marker))

(defun zettel-workspace--image-prompt-text (parts)
  "Return creation-prompt text that reads back as PARTS.
PARTS are words and image plists (`zettel-workspace--input-string-parts');
each image becomes its prompt marker.  The prompt\='s persisted history
keeps this form, so a recalled draft carries its images and nothing
else of the minibuffer\='s properties."
  (mapconcat (lambda (part)
               (if (stringp part)
                   part
                 (zettel-workspace--image-prompt-marker (plist-get part :path)
                                                  (plist-get part :media-type))))
             parts ""))

(defun zettel-workspace--image-prompt-attach (entry)
  "Keep the clipboard\='s ENTRY image for a creation prompt and insert it at point.
Return the image\='s path."
  (let ((scope zettel-workspace--image-prompt-log-scope))
    (pcase-let ((`(,path . ,media-type)
                 (zettel-workspace--image-capture-into
                  scope
                  (lambda ()
                    (zettel-workspace--image-ensure-dir
                     scope (zettel-workspace--global-state-file zettel-workspace--image-prompt-subdir)))
                  entry)))
      (insert (zettel-workspace--image-prompt-marker path media-type))
      (zettel-workspace--info scope "clipboard-image: pasted into a creation prompt path={path} media-type={media_type}"
                        :path path :media_type media-type)
      path)))

(defun zettel-workspace-prompt-attach-clipboard-image ()
  "Attach the clipboard\='s image to a creation prompt, even beside text."
  (interactive "*")
  (zettel-workspace--image-attach-forced zettel-workspace--image-prompt-log-scope
                                   #'zettel-workspace--image-prompt-attach))

(defun zettel-workspace-prompt-yank ()
  "Paste the clipboard\='s image into a creation prompt, or `yank' as usual."
  (interactive "*")
  (zettel-workspace--image-yank zettel-workspace--image-prompt-log-scope #'zettel-workspace--image-prompt-attach))

(defun zettel-workspace-prompt-evil-paste-after ()
  "Evil\='s `p' in a creation prompt: the clipboard\='s image, or `evil-paste-after'."
  (interactive "*")
  (zettel-workspace--image-evil-paste #'evil-paste-after t zettel-workspace--image-prompt-log-scope
                                #'zettel-workspace--image-prompt-attach))

(defun zettel-workspace-prompt-evil-paste-before ()
  "Evil\='s `P' in a creation prompt.
The clipboard\='s image, or else `evil-paste-before'."
  (interactive "*")
  (zettel-workspace--image-evil-paste #'evil-paste-before nil zettel-workspace--image-prompt-log-scope
                                #'zettel-workspace--image-prompt-attach))

(defvar zettel-workspace-image-prompt-map (make-sparse-keymap)
  "Keys a creation prompt\='s minibuffer adds so its paste keys paste images.
The remaps mirror the composer\='s, and `C-c C-i' attaches the
clipboard\='s image even beside text, as it does in the composer.")

(zettel-workspace-refill-keymap
 zettel-workspace-image-prompt-map
 (lambda (map)
   (define-key map [remap yank] #'zettel-workspace-prompt-yank)
   (define-key map [remap clipboard-yank] #'zettel-workspace-prompt-yank)
   (define-key map [remap evil-paste-after] #'zettel-workspace-prompt-evil-paste-after)
   (define-key map [remap evil-paste-before] #'zettel-workspace-prompt-evil-paste-before)
   (define-key map (kbd "C-c C-i") #'zettel-workspace-prompt-attach-clipboard-image)))

;;;; ---- Keybinding -----------------------------------------------------------

;; Bound into the input mode map (defined in input.el, loaded first).  The
;; remaps make every paste key the composer already has paste images too.
(define-key zettel-workspace-input-mode-map [remap yank] #'zettel-workspace-input-yank)
(define-key zettel-workspace-input-mode-map [remap clipboard-yank] #'zettel-workspace-input-yank)
(define-key zettel-workspace-input-mode-map [remap evil-paste-after] #'zettel-workspace-input-evil-paste-after)
(define-key zettel-workspace-input-mode-map [remap evil-paste-before] #'zettel-workspace-input-evil-paste-before)
;; `map!' is a no-op stub in the batch harness, so this binding is not test-covered.
(map! :map zettel-workspace-input-mode-map
      :ni "C-c C-i" #'zettel-workspace-attach-clipboard-image)

(provide 'clipboard-image)

;;; clipboard-image.el ends here
