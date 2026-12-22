;;; held-ingress.el --- the durable held-prompt ingress's writer -*- lexical-binding: t; -*-

;;; Commentary:

;; A PROMPT THE DAEMON DID NOT TAKE IS WRITTEN TO DISK, NEVER KEPT IN MEMORY.
;; Owner ruling, 2026-09-28: held prompts survive outages and restarts of
;; Emacs, the daemon and the shim alike.  So when a submission gets no
;; answer (no daemon, a stuck one) or a handover refusal, the composer hands
;; the prompt HERE, and this file writes it into the daemon-owned ingress
;; at `$ZETTEL_STATE_DIR/held-prompts/' -- a directory that needs no
;; live daemon.  The daemon sweeps it at start and every 250ms, submits each
;; entry through SubmitPrompt's own body under the entry's idempotency key,
;; and removes the file only once the queue accepted it
;; (daemon/ARCHITECTURE.md "heldingress").  From there the prompt is an
;; ordinary daemon-held prompt: it shows in the feed's held tray and is
;; delivered by the queue's rules.
;;
;; THE KEY IS THE ATTEMPT'S OWN.  A daemon that was stuck rather than gone
;; may have accepted the submission before Emacs gave up; the entry carries
;; that attempt's key, so the daemon answers it as a duplicate and never
;; delivers it twice.
;;
;; THE WRITE IS ATOMIC: the body goes to a dot-prefixed temporary name,
;; which the daemon's glob does not match, and is renamed into place.
;;
;; THE FILE NAME IS
;;   held_<UTC %Y%m%dT%H%M%S.%N>_<workspace dir hash>_<idempotency key>.json
;; so name order is write order (the daemon ingests in name order) and the
;; composer can count a workspace's waiting prompts from the names alone.
;;
;; THE WAITING LINE.  While a workspace has entries on disk its composer
;; records "N prompts waiting for the daemon"; the page draws the prompts
;; themselves, so no view draws the count.  It is read from the
;; directory, never from memory, so an Emacs restart shows it again as soon
;; as the composer exists.  It is re-counted when an entry is written, when
;; the composer is created, and on every host push while it stands: the
;; daemon re-pushes a workspace's host state right AFTER it removes an
;; ingested entry, so that push is the edge the line goes away on.
;;
;; THE PAGE DRAWS THEM TOO.  On the same edges the whole list of entries is
;; handed to the workspace's page through its web view
;; (`zettel-workspace-webhost-set-held-ingress'), whenever its keys changed.  The
;; page draws them while it cannot reach the daemon, so a prompt sent during
;; an outage shows in the feed as taken instead of nowhere, and nobody sends
;; it twice; while the page's feed is live the daemon lists them itself
;; (webapp/src/held/section.ts).

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace--global-state-file "zettel-workspace-core" (relative))
(declare-function zettel-workspace--write-file-atomically "zettel-workspace-core" (file text))
(declare-function zettel-workspace--ws-dir-hash-cached "zettel-workspace-core" (ws))
(declare-function zettel-workspace--ws-get "zettel-workspace-workspace" (ws key))
(declare-function zettel-workspace--input-set-waiting "zettel-workspace-input" (ws text))
(declare-function zettel-workspace--input-waiting "zettel-workspace-input" (ws))
(declare-function zettel-workspace-wire-encode-user-said "zettel-workspace-wire-common" (value))
(declare-function zettel-workspace-wire-encode-prompt-origin "zettel-workspace-wire-common" (value))
(declare-function zettel-workspace-wire-call "zettel-workspace-wire-common" (direction codec value))
(declare-function zettel-workspace-wire-encode-submit-prompt-delivery "zettel-workspace-wire-verbs" (value))
(declare-function zettel-workspace-webhost-set-held-ingress "webhost" (ws entries))

(defvar zettel-workspace-host-update-functions)

(defvar zettel-workspace--held-ingress-pushed (make-hash-table :test #'equal)
  "Workspace name -> the keys of the entries last handed to its page, in order.")

(defconst zettel-workspace-held-ingress-format-version 1
  "The entry format the daemon's held-prompt ingress reads.")

(defconst zettel-workspace-held-ingress--key-regexp "\\`[A-Za-z0-9-]+\\'"
  "What an idempotency key must look like to ride in a file name.
Every key Emacs mints is a UUID; anything else would make the name
ambiguous to the counting below, so it is refused rather than escaped.")

(defun zettel-workspace-held-ingress-dir ()
  "Return the held-prompt ingress directory, with a trailing slash.
Resolved on every call, never baked at load: the state root follows
`ZETTEL_STATE_DIR' at the moment of the write."
  (file-name-as-directory (zettel-workspace--global-state-file "held-prompts")))

(defun zettel-workspace-held-ingress--hash (ws)
  "Return WS's directory hash, or signal: an entry must name its workspace."
  (or (zettel-workspace--ws-dir-hash-cached ws)
      (error "zettel held-ingress: workspace %s has no project directory" ws)))

(defun zettel-workspace-held-ingress--name-regexp (hash &optional key)
  "Return the regexp matching HASH's entry names; KEY's alone when given."
  (format "\\`held_[0-9T.]+_%s_%s\\.json\\'"
          (regexp-quote hash)
          (if key (regexp-quote key) "[A-Za-z0-9-]+")))

(defun zettel-workspace-held-ingress-entries (ws)
  "Return WS's entry files still waiting in the ingress, oldest first."
  (let ((dir (zettel-workspace-held-ingress-dir))
        (hash (zettel-workspace--ws-dir-hash-cached ws)))
    (and hash (file-directory-p dir)
         (sort (directory-files dir t (zettel-workspace-held-ingress--name-regexp hash) t)
               #'string<))))

(defun zettel-workspace-held-ingress-waiting (ws)
  "Return how many of WS's prompts wait in the ingress for the daemon."
  (length (zettel-workspace-held-ingress-entries ws)))

(defun zettel-workspace-held-ingress--waiting-text (count)
  "Return the composer's waiting line for COUNT prompts, nil for none."
  (cond
   ((zerop count) nil)
   ((= count 1) "1 prompt waiting for the daemon")
   (t (format "%d prompts waiting for the daemon" count))))

(defun zettel-workspace-held-ingress--entry-key (path)
  "Return the idempotency key the entry file PATH is named by."
  (unless (string-match "_\\([A-Za-z0-9-]+\\)\\.json\\'" path)
    (error "zettel held-ingress: %s is not an entry name" path))
  (match-string 1 path))

(defun zettel-workspace-held-ingress--entry-view (ws path)
  "Return WS's entry PATH as its page draws it, or nil when it cannot be read.
The view is a hash table of the entry's `key', `queuedAt' and `said'
\(webapp/src/host/protocol.ts `HeldIngressWireEntry').  An entry that cannot
be read is an ERROR naming it, and is left out: the daemon quarantines what
it cannot read, and the page must not draw a guess at it."
  (condition-case err
      (let* ((body (with-temp-buffer
                     (insert-file-contents path)
                     (json-parse-buffer :object-type 'hash-table
                                        :null-object nil :false-object :json-false)))
             (view (make-hash-table :test #'equal)))
        (puthash "key" (gethash "idempotency_key" body) view)
        (puthash "queuedAt" (gethash "queued_at" body) view)
        (puthash "said" (gethash "said" body) view)
        view)
    (file-missing
     ;; The daemon ingested it between the listing and the read; its host
     ;; push after the removal hands the page the list without it.
     (zettel-workspace--log ws "elisp.held-ingress.entry-gone ws={ws} file={file}" :ws ws :file path)
     nil)
    (error
     (zettel-workspace--error ws "elisp.held-ingress.entry-unreadable ws={ws} file={file} cause={cause}" :ws ws :file path :cause (prin1-to-string err))
     nil)))

(defun zettel-workspace-held-ingress--push (ws paths)
  "Hand WS's page its entries at PATHS when their keys changed since the last."
  (let ((keys (mapcar #'zettel-workspace-held-ingress--entry-key paths)))
    (if (equal keys (gethash ws zettel-workspace--held-ingress-pushed 'unpushed))
        (zettel-workspace--log ws "elisp.held-ingress.page-unchanged ws={ws} count={count}" :ws ws :count (length keys))
      (puthash ws keys zettel-workspace--held-ingress-pushed)
      (zettel-workspace--info ws "elisp.held-ingress.page-pushed ws={ws} keys={keys}" :ws ws :keys (prin1-to-string keys))
      (zettel-workspace-webhost-set-held-ingress
       ws (vconcat (delq nil (mapcar (lambda (path) (zettel-workspace-held-ingress--entry-view ws path))
                                     paths)))))))

(defun zettel-workspace-held-ingress-refresh (ws)
  "Re-count WS's waiting prompts, redraw its composer's waiting line, and hand
its page the entries when they changed.  Returns the count."
  (let* ((paths (zettel-workspace-held-ingress-entries ws))
         (count (length paths))
         (text (zettel-workspace-held-ingress--waiting-text count))
         (shown (zettel-workspace--input-waiting ws)))
    (if (equal text shown)
        (zettel-workspace--log ws "elisp.held-ingress.waiting ws={ws} count={count} unchanged" :ws ws :count count)
      (zettel-workspace--info ws "elisp.held-ingress.waiting ws={ws} count={count} was={was}" :ws ws :count count :was (prin1-to-string shown))
      (zettel-workspace--input-set-waiting ws text))
    (zettel-workspace-held-ingress--push ws paths)
    count))

(defun zettel-workspace-held-ingress--body (ws said origin key &optional delivery)
  "Return the JSON body of WS's entry for SAID under ORIGIN and KEY.
DELIVERY is the attempt's own `SubmitPromptDelivery' keyword, nil for the
ordinary delivery; a set one rides the entry as `delivery', so the daemon
re-drives the prompt exactly as it was asked for -- a deferred prompt stays
deferred, never classified and never interjected.
`json-serialize' answers UTF-8 BYTES; they are decoded to text here so
the file is written as the UTF-8 it already is, never re-encoded byte by
byte."
  (decode-coding-string
   (json-serialize
    (append
     `((version . ,zettel-workspace-held-ingress-format-version)
       (project_dir . ,(directory-file-name
                        (expand-file-name (zettel-workspace--ws-get ws :project-dir))))
       (idempotency_key . ,key)
       (origin . ,(zettel-workspace-wire-call 'encode #'zettel-workspace-wire-encode-prompt-origin origin))
       (said . ,(zettel-workspace-wire-call 'encode #'zettel-workspace-wire-encode-user-said said))
       (queued_at . ,(format-time-string "%Y-%m-%dT%H:%M:%S.%NZ" nil t)))
     (when delivery
       `((delivery . ,(zettel-workspace-wire-call 'encode #'zettel-workspace-wire-encode-submit-prompt-delivery delivery))))))
   'utf-8))

(defun zettel-workspace-held-ingress-write (ws said origin key &optional delivery)
  "Write SAID, submitted for WS under ORIGIN and KEY, into the ingress.
DELIVERY is the attempt's `SubmitPromptDelivery' keyword, nil for the
ordinary delivery (see `zettel-workspace-held-ingress--body').
Returns the entry's path.  An entry already written under KEY for WS is
left as it is and its path returned: one attempt is one prompt, however
many failure paths report it.  A failure to write SIGNALS -- the caller
owns telling the user their words were not saved."
  (unless (and (stringp key) (string-match-p zettel-workspace-held-ingress--key-regexp key))
    (error "zettel held-ingress: key %S cannot name an entry" key))
  (let* ((dir (zettel-workspace-held-ingress-dir))
         (hash (zettel-workspace-held-ingress--hash ws))
         (existing (and (file-directory-p dir)
                        (car (directory-files
                              dir t (zettel-workspace-held-ingress--name-regexp hash key) t)))))
    (if existing
        (progn
          (zettel-workspace--info ws "elisp.held-ingress.already-written ws={ws} key={key} file={file}"
                            :ws ws :key key :file existing)
          existing)
      (let* ((name (format "held_%s_%s_%s.json"
                           (format-time-string "%Y%m%dT%H%M%S.%N" nil t) hash key))
             (path (expand-file-name name dir)))
        (zettel-workspace--write-file-atomically
         path (zettel-workspace-held-ingress--body ws said origin key delivery))
        (zettel-workspace--info ws "elisp.held-ingress.written ws={ws} key={key} origin={origin} delivery={delivery} file={file}"
                          :ws ws :key key :origin (prin1-to-string origin) :delivery (prin1-to-string delivery) :file path)
        (zettel-workspace-held-ingress-refresh ws)
        path))))

(defun zettel-workspace-held-ingress--on-host-update (ws _host)
  "Re-count WS's waiting prompts on a host push, while any are shown.
The daemon re-pushes a workspace's host state right after it removes an
ingested entry, so this is the edge the line clears on, and the edge the
page is handed the shorter list on.

AN OPTIMIZATION: a composer showing nothing, beside a page handed no
entries, has nothing to clear, and only this file writes entries
\(re-counting as it does), so such a push is skipped without listing the
directory.  Host pushes are frequent; the listing is only paid while a line
or a page's entries stand."
  (when (or (zettel-workspace--input-waiting ws)
            (gethash ws zettel-workspace--held-ingress-pushed))
    (zettel-workspace-held-ingress-refresh ws)))


(add-hook 'zettel-workspace-host-update-functions #'zettel-workspace-held-ingress--on-host-update)

(provide 'held-ingress)

;;; held-ingress.el ends here
