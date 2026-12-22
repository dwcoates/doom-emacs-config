;;; prompt-entries.el --- a prompt's entries, marked in the composer -*- lexical-binding: t; -*-

;;; Commentary:

;; A PROMPT ANSWERS A RESPONSE'S TREE BY LABEL (`3.1.2 - my answer'), and the
;; composer marks every such entry's label while it is typed, so the person
;; sees which lines the daemon will read as entries.  What an entry IS comes
;; from the one grammar every program reads it with
;; (tree-sitter-tldr/tldr_prompt): the daemon parses a sent prompt with it
;; (daemon/internal/prose), and the composer parses its own text with it
;; here, through `treesit'.  No regular expression stands in for it.
;;
;; THE GRAMMAR IS BUILT HERE, FROM THE CHECKOUT.  Emacs loads a tree-sitter
;; grammar as a native library, which nothing else in Zettel builds:
;; the generated parser and its scanner are compiled with `cc' into
;; Zettel's own cache (`zettel-workspace-prompt-entries--library-dir'), never
;; the user's own `~/.emacs.d/tree-sitter', and rebuilt whenever their
;; content changes (the source hash beside the library).  The build is
;; asynchronous: a composer opened before it finishes is marked the moment
;; it does.  A build that fails is recorded at ERROR with the compiler's
;; output, and the composer marks nothing while the grammar is broken.
;;
;; WHAT IS MARKED.  Every heading the grammar reads whose line carries no
;; marker: a line opening on a label and a marker (`1 🔧 text') is a pasted
;; tree's root, not an entry -- the daemon's own rule (ParsePrompt).  The
;; label and its separator are drawn in `zettel-workspace-prompt-entry-label'
;; through an overlay, restated after every edit.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'treesit)

(declare-function zettel-workspace--async-command "core" (label dir command callback &optional input))
(declare-function zettel-workspace-serial-create "core" (&rest slots))
(declare-function zettel-workspace-serial-send "core" (serial report send))
(declare-function zettel-workspace-host-ref "host" (ws))
(declare-function zettel-workspace--ws-of-composer "workspace" (buffer))
(declare-function zettel-workspace-host-conn-or-primary "host" (ws))
(declare-function zettel-workspace-host-unanswered-entries "host" (ws))
(declare-function zettel-workspace--input-flash "input" (ws text))
(declare-function zettel-workspace--input-buffer "input" (ws))
(declare-function zettel-workspace-rpc-report-composer-entries "rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-find-entry-neighbor-sync "rpc" (conn request &optional timeout))
(declare-function evil-open-below "evil-commands" (count))
(declare-function evil-open-above "evil-commands" (count))
(declare-function evil-insert-state "evil-states" (&optional arg))
(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))
(defvar zettel-workspace-input-mode-map)
(defvar zettel-workspace-host-update-functions)
(defvar zettel-workspace--frontend-root)

(defface zettel-workspace-prompt-entry-label
  '((t :inherit font-lock-constant-face :weight bold))
  "The face of an entry's label in the composer: a line answering a label."
  :group 'zettel-workspace)

(defcustom zettel-workspace-input-entry-marking t
  "Non-nil marks a prompt's entries in the composer as you type.
Read when a composer is born, so a change applies to composers created
after it."
  :type 'boolean
  :group 'zettel-workspace)

(defconst zettel-workspace-prompt-entries--language 'tldr_prompt
  "The tree-sitter language of a prompt's entries.")

(defconst zettel-workspace-prompt-entries--sources '("parser.c" "scanner.c")
  "The grammar's C sources, in its `src' directory.")

(defvar zettel-workspace-prompt-entries--library-dir
  (expand-file-name ".cache/zettel/tree-sitter" "~")
  "Where the built grammar library lives, zettel's own.
It is put on `treesit-extra-load-path', never the user's own grammar dir.")

(defvar zettel-workspace-prompt-entries--compiler "cc"
  "The C compiler the grammar is built with.")

(defun zettel-workspace-prompt-entries--grammar-dir ()
  "The grammar's generated `src' directory in this checkout."
  (expand-file-name "tree-sitter-tldr/tldr_prompt/src" zettel-workspace--frontend-root))

(defun zettel-workspace-prompt-entries--library ()
  "The path of the built grammar library."
  (expand-file-name (format "libtree-sitter-%s%s" zettel-workspace-prompt-entries--language
                            (if (eq system-type 'darwin) ".dylib" ".so"))
                    zettel-workspace-prompt-entries--library-dir))

(defun zettel-workspace-prompt-entries--stamp ()
  "The file recording which sources the built library was compiled from."
  (concat (zettel-workspace-prompt-entries--library) ".source"))

(defun zettel-workspace-prompt-entries--source-hash ()
  "The content hash of the grammar's C sources, as they stand now."
  (let ((dir (zettel-workspace-prompt-entries--grammar-dir)))
    (secure-hash
     'sha256
     (mapconcat (lambda (name)
                  (with-temp-buffer
                    (insert-file-contents-literally (expand-file-name name dir))
                    (buffer-string)))
                zettel-workspace-prompt-entries--sources
                "\0"))))

(defun zettel-workspace-prompt-entries--fresh-p ()
  "Whether the built library stands and was compiled from today's sources."
  (and (file-exists-p (zettel-workspace-prompt-entries--library))
       (file-exists-p (zettel-workspace-prompt-entries--stamp))
       (equal (with-temp-buffer
                (insert-file-contents (zettel-workspace-prompt-entries--stamp))
                (string-trim (buffer-string)))
              (zettel-workspace-prompt-entries--source-hash))))

(defconst zettel-workspace-prompt-entries--build-log-scope
  '(:zettel-workspace-central "the prompt grammar is built once for the whole Emacs")
  "Log scope of the grammar build's records.
One library serves every composer, so its build belongs to no workspace.")

(defvar zettel-workspace-prompt-entries--building nil
  "Non-nil while the grammar library is being built.")

(defvar zettel-workspace-prompt-entries--waiting nil
  "What waits for the grammar: functions called once it loads.")

(defun zettel-workspace-prompt-entries--on-load-path ()
  "Put the library's directory on `treesit-extra-load-path'."
  (add-to-list 'treesit-extra-load-path zettel-workspace-prompt-entries--library-dir))

(defun zettel-workspace-prompt-entries-ensure (on-ready)
  "Call ON-READY once the prompt grammar is loadable, building it when stale.
A fresh library is put on the load path and ON-READY called at once;
otherwise ON-READY waits for the one build in flight, which this starts
when none is."
  (if (zettel-workspace-prompt-entries--fresh-p)
      (progn
        (zettel-workspace-prompt-entries--on-load-path)
        (funcall on-ready))
    (push on-ready zettel-workspace-prompt-entries--waiting)
    (unless zettel-workspace-prompt-entries--building
      (zettel-workspace-prompt-entries--start-build))))

(defun zettel-workspace-prompt-entries--start-build ()
  "Compile the grammar library asynchronously; answer the waiting when it ends.
The compiler runs through `zettel-workspace--async-command', the one spawn of a
program that is not git."
  (let* ((dir (zettel-workspace-prompt-entries--grammar-dir))
         (library (zettel-workspace-prompt-entries--library))
         (hash (zettel-workspace-prompt-entries--source-hash))
         (command (append (list zettel-workspace-prompt-entries--compiler
                                "-std=c11" "-fPIC" "-shared" "-O2" "-I" dir "-o" library)
                          (mapcar (lambda (name) (expand-file-name name dir))
                                  zettel-workspace-prompt-entries--sources))))
    (make-directory zettel-workspace-prompt-entries--library-dir t)
    (zettel-workspace--info zettel-workspace-prompt-entries--build-log-scope "elisp.prompt-entries.build-started library={library} source={source}" :library library :source hash)
    (setq zettel-workspace-prompt-entries--building t)
    (zettel-workspace--async-command
     "prompt-grammar" dir command
     (lambda (ok output)
       (zettel-workspace-prompt-entries--build-ended ok library hash output)))))

(defun zettel-workspace-prompt-entries--build-ended (ok library hash output)
  "Finish the build into LIBRARY from sources HASH, which succeeded when OK.
OUTPUT is the compiler's own words.  A success stamps HASH beside LIBRARY
and calls everything waiting; a failure is recorded at ERROR with OUTPUT,
and nothing waiting is called."
  (setq zettel-workspace-prompt-entries--building nil)
  (let ((waiting (nreverse zettel-workspace-prompt-entries--waiting)))
    (setq zettel-workspace-prompt-entries--waiting nil)
    (if (not ok)
        (zettel-workspace--error zettel-workspace-prompt-entries--build-log-scope "elisp.prompt-entries.build-failed library={library} output={output}"
                           :library library :output (prin1-to-string (string-trim output)))
      (with-temp-file (zettel-workspace-prompt-entries--stamp) (insert hash "\n"))
      (zettel-workspace-prompt-entries--on-load-path)
      (zettel-workspace--info zettel-workspace-prompt-entries--build-log-scope "elisp.prompt-entries.built library={library} waiting={waiting}" :library library :waiting (length waiting))
      (mapc #'funcall waiting))))

;;;; ---- Marking the composer ----

(defvar-local zettel-workspace-prompt-entries--parser nil
  "This composer's parser of the prompt grammar, or nil before it loads.")

(defvar-local zettel-workspace-prompt-entries--edits 0
  "How many text edits this composer has had, only ever rising.
Reported with the entries, so the webapp can tell the person typed.")

(defun zettel-workspace-prompt-entries--ws ()
  "The workspace the current composer is, or nil when no live one owns it.
Asked each time, never captured at enable: a captured name goes stale when
the workspace is renamed (`zettel-workspace--ws-of-composer')."
  (zettel-workspace--ws-of-composer (current-buffer)))

(defvar-local zettel-workspace-prompt-entries--serial nil
  "This composer's report serializer (`zettel-workspace-serial-send'), once
enabled.")

(defun zettel-workspace-prompt-entries-enable (ws)
  "Mark the entries of WS's composer, the current buffer, from now on.
Marking starts once the grammar loads, which may be after this returns,
and so does reporting them to the daemon after each command
\(`zettel-workspace-prompt-entries--report').  Off when
`zettel-workspace-input-entry-marking' is nil."
  (if (not zettel-workspace-input-entry-marking)
      (zettel-workspace--info ws "elisp.prompt-entries.enable ws={ws} outcome=off reason=zettel-workspace-input-entry-marking-nil" :ws ws)
    (let ((buf (current-buffer)))
      (zettel-workspace-prompt-entries-ensure
       (lambda ()
         (when (buffer-live-p buf)
           (with-current-buffer buf
             (setq zettel-workspace-prompt-entries--parser
                   (treesit-parser-create zettel-workspace-prompt-entries--language)
                   zettel-workspace-prompt-entries--serial (zettel-workspace-serial-create))
             (add-hook 'after-change-functions #'zettel-workspace-prompt-entries--on-change nil t)
             (add-hook 'post-command-hook #'zettel-workspace-prompt-entries--report nil t)
             (zettel-workspace-prompt-entries-mark)
             (zettel-workspace--info ws "elisp.prompt-entries.enabled ws={ws}" :ws ws))))))))

(defun zettel-workspace-prompt-entries--on-change (_beg _end _len)
  "Re-mark the composer's entries after an edit.
The composer's `after-change-functions' entry; unlogged, as it runs per
keystroke.  A whole-buffer pass: an edit can move where every later entry
begins, and a composer is short.  Counts the edit, which the next report
carries."
  (cl-incf zettel-workspace-prompt-entries--edits)
  (zettel-workspace-prompt-entries-mark))

(defun zettel-workspace-prompt-entries--entries ()
  "Every entry of the current buffer, in order, as (LABEL BEG END).
LABEL is the label as written; BEG and END span the label and its
separator.  A heading carrying a marker is a pasted tree's root and is left
out.  THE ONE READ of the composer's entries: marking, reporting and
opening a line beside an entry all go through it."
  (let (entries)
    (dolist (capture (treesit-query-capture zettel-workspace-prompt-entries--parser
                                            '((heading) @heading)))
      (let* ((heading (cdr capture))
             (marker (treesit-search-subtree heading (lambda (n) (equal (treesit-node-type n) "marker")) nil nil 1))
             (label (treesit-search-subtree heading (lambda (n) (equal (treesit-node-type n) "label")) nil nil 1))
             (separator (treesit-search-subtree heading (lambda (n) (equal (treesit-node-type n) "separator")) nil nil 1)))
        (when (and label (null marker))
          (push (list (string-trim (buffer-substring-no-properties (treesit-node-start label) (treesit-node-end label)))
                      (treesit-node-start label)
                      (treesit-node-end (or separator label)))
                entries))))
    (nreverse entries)))

(defun zettel-workspace-prompt-entries--entry-at-point (entries)
  "The label of the entry among ENTRIES whose line point is on, or nil."
  (let ((bol (line-beginning-position)))
    (car (seq-find (lambda (entry) (= (nth 1 entry) bol)) entries))))

(defface zettel-workspace-prompt-entry-unanswered
  '((t :inherit warning :weight bold))
  "The face of an entry's label that answers nothing.
No response the entry targets holds its label."
  :group 'zettel-workspace)

(defun zettel-workspace-prompt-entries-mark ()
  "Restate the overlays marking the current composer's entry labels.
A label the daemon says answers nothing
(`zettel-workspace-host-unanswered-entries')
wears `zettel-workspace-prompt-entry-unanswered'; every other label
`zettel-workspace-prompt-entry-label'."
  (when zettel-workspace-prompt-entries--parser
    (let ((unanswered (when-let* ((ws (zettel-workspace-prompt-entries--ws)))
                         (zettel-workspace-host-unanswered-entries ws))))
      (remove-overlays (point-min) (point-max) 'zettel-workspace-prompt-entry t)
      (dolist (entry (zettel-workspace-prompt-entries--entries))
        (let ((ov (make-overlay (nth 1 entry) (nth 2 entry))))
          (overlay-put ov 'zettel-workspace-prompt-entry t)
          (overlay-put ov 'face (if (member (nth 0 entry) unanswered)
                                    'zettel-workspace-prompt-entry-unanswered
                                  'zettel-workspace-prompt-entry-label)))))))

(defun zettel-workspace-prompt-entries--host-updated (ws _host)
  "Re-mark WS's composer after a host push, which may move what answers nothing.
An `zettel-workspace-host-update-functions' entry."
  (let ((buf (zettel-workspace--input-buffer ws)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (zettel-workspace-prompt-entries-mark)))))

(add-hook 'zettel-workspace-host-update-functions #'zettel-workspace-prompt-entries--host-updated)

;;;; ---- Reporting the composer's entries ----
;;
;; THE DAEMON IS TOLD WHAT THE COMPOSER HOLDS, after every command that moves
;; it: the label of every entry, and the one point is on
;; (ReportComposerEntries).  It answers with state: the node that entry
;; answers, highlighted in the feed, and the labels that answer nothing,
;; marked here.  ONE REPORT IS IN FLIGHT AT A TIME, the latest one owed once
;; it is answered (`zettel-workspace-serial-send'): two reports racing could land
;; in either order, and the daemon would then hold the older.

(defvar-local zettel-workspace-prompt-entries--reported nil
  "The (LABELS AT EDITS) last sent from this composer, or nil.")

(defun zettel-workspace-prompt-entries--report ()
  "Report the composer's entries to the daemon when they moved since last sent.
The composer's `post-command-hook' entry.  While a report is in flight the
new one is owed, and sent once that one is answered."
  (when (and zettel-workspace-prompt-entries--parser (zettel-workspace-prompt-entries--ws))
    (let* ((entries (zettel-workspace-prompt-entries--entries))
           (state (list (mapcar #'car entries) (zettel-workspace-prompt-entries--entry-at-point entries)
                        zettel-workspace-prompt-entries--edits)))
      (unless (equal state zettel-workspace-prompt-entries--reported)
        (let ((buf (current-buffer)))
          (zettel-workspace-serial-send
           zettel-workspace-prompt-entries--serial
           (lambda () (when (buffer-live-p buf) (with-current-buffer buf (zettel-workspace-prompt-entries--report))))
           (lambda (done) (zettel-workspace-prompt-entries--send state done))))))))

(defun zettel-workspace-prompt-entries-report-now ()
  "Report the current composer's entries now, outside any command.
Text the editor puts in a composer by itself (a restored draft, a refused
prompt put back) runs under no command, so `post-command-hook' never reports
it and the feed would keep showing the highlight of what the composer held
before.  Called after each such restore."
  (zettel-workspace-prompt-entries--report))

(defun zettel-workspace-prompt-entries--send (state done)
  "Send STATE, (LABELS AT EDITS), as this composer's report; then call DONE.
With no daemon-minted ref or no connection nothing is sent and nothing is
marked reported, so the next command tries again."
  (let* ((ws (zettel-workspace-prompt-entries--ws))
         (buf (current-buffer))
         (ref (zettel-workspace-host-ref ws))
         (conn (zettel-workspace-host-conn-or-primary ws)))
    (if (not (and ref conn))
        (progn
          (zettel-workspace--log ws "elisp.prompt-entries.report-skipped ws={ws} ref={ref} conn={conn}" :ws ws :ref (and ref t) :conn (and conn t))
          (funcall done))
      (setq zettel-workspace-prompt-entries--reported state)
      (zettel-workspace--log ws "elisp.prompt-entries.report ws={ws} labels={labels} at={at}" :ws ws :labels (prin1-to-string (car state)) :at (prin1-to-string (cadr state)))
      (zettel-workspace-rpc-report-composer-entries
       conn (list :workspace ref :labels (car state)
                  :at-point (if (cadr state) (list :arm :entry :value (list :label (cadr state))) (list :arm :none))
                  :edits (nth 2 state))
       :on-response (lambda (response) (zettel-workspace-prompt-entries--answered ws state response done))
       :on-failure (lambda (detail) (zettel-workspace-prompt-entries--failed buf ws state detail done))))))

(defun zettel-workspace-prompt-entries--answered (ws state response done)
  "Record the daemon's RESPONSE to WS's report of STATE, then end it with DONE."
  (pcase (plist-get response :arm)
    (:success nil)
    (:error (zettel-workspace--info ws "elisp.prompt-entries.report-refused ws={ws} labels={labels} cause={cause}"
                              :ws ws :labels (prin1-to-string (car state)) :cause (prin1-to-string (plist-get (plist-get response :value) :cause))))
    (other (zettel-workspace--error ws "elisp.prompt-entries.report-unknown-arm ws={ws} arm={arm}" :ws ws :arm (prin1-to-string other))))
  (funcall done))

(defun zettel-workspace-prompt-entries--failed (buf ws state detail done)
  "Record BUF's report of STATE for WS, which the daemon never answered.
DETAIL is the transport's failure.  Nothing is marked reported, so the next
command sends it again; DONE ends the report."
  (zettel-workspace--warn ws "elisp.prompt-entries.report-failure ws={ws} labels={labels} detail={detail}" :ws ws :labels (prin1-to-string (car state)) :detail (prin1-to-string detail))
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq zettel-workspace-prompt-entries--reported nil)))
  (funcall done))

;;;; ---- Opening a line beside an entry ----
;;
;; The daemon finds a node's neighbor in the tree an entry targets
;; (FindEntryNeighbor), for the label of the line a stepping key was pressed
;; on.  A line opened beside an entry answering a sibling that the composer
;; already holds that way is never opened twice: point goes to the end of
;; that entry's line, in insert mode, as if the line had just been opened.

(defconst zettel-workspace-prompt-entries--neighbor-timeout 1.0
  "Seconds `C-i' and `C-o' wait for the daemon to name the neighbor label.")

(defun zettel-workspace-prompt-entries--neighbor (label way)
  "The label of LABEL's node WAY from it in its target tree, or nil.
WAY is `:next', `:previous', `:following' or `:enclosing'
(EntryNeighborDirection).
Nil, with the reason logged, when the composer is not reporting, no ref or
connection stands, the daemon refused, or it never answered."
  (let* ((ws (zettel-workspace-prompt-entries--ws))
         (ref (and ws (zettel-workspace-host-ref ws)))
         (conn (and ws (zettel-workspace-host-conn-or-primary ws))))
    (if (not (and ref conn))
        (progn (zettel-workspace--log ws "elisp.prompt-entries.neighbor-skipped ws={ws} label={label} way={way}" :ws ws :label label :way way) nil)
      (condition-case err
          (let ((response (zettel-workspace-rpc-find-entry-neighbor-sync
                           conn (list :workspace ref :label label
                                      :direction (list :arm way))
                           zettel-workspace-prompt-entries--neighbor-timeout)))
            (pcase (plist-get response :arm)
              (:success
               (let ((neighbor (plist-get (plist-get response :value) :neighbor)))
                 (zettel-workspace--log ws "elisp.prompt-entries.neighbor ws={ws} label={label} way={way} neighbor={neighbor}"
                                  :ws ws :label label :way way :neighbor (prin1-to-string neighbor))
                 (when (eq (plist-get neighbor :arm) :found)
                   (plist-get (plist-get neighbor :value) :label))))
              (:error
               (zettel-workspace--info ws "elisp.prompt-entries.neighbor-refused ws={ws} label={label} cause={cause}"
                                 :ws ws :label label :cause (prin1-to-string (plist-get (plist-get response :value) :cause)))
               nil)
              (other
               (zettel-workspace--error ws "elisp.prompt-entries.neighbor-unknown-arm ws={ws} arm={arm}" :ws ws :arm (prin1-to-string other))
               nil)))
        (zettel-workspace-connect-error
         (zettel-workspace--warn ws "elisp.prompt-entries.neighbor-failure ws={ws} label={label} error={error}" :ws ws :label label :error (prin1-to-string err))
         nil)))))

(defun zettel-workspace-prompt-entries-opening (label)
  "The words that open a blank entry answering LABEL: `LABEL - '.
Every line Emacs opens on an entry is opened with them: `M-j', `M-k',
`C-SPC' and `C-S-SPC' beside an entry, and a click on a response's branch in
the webview \(`zettel-workspace-input-compose-entry')."
  (concat label " - "))

(defun zettel-workspace-prompt-entries--label-at-point ()
  "The label of the entry point's line holds, or nil off an entry line."
  (and zettel-workspace-prompt-entries--parser
       (zettel-workspace-prompt-entries--entry-at-point (zettel-workspace-prompt-entries--entries))))

(defun zettel-workspace-prompt-entries--existing (label next)
  "The start of the nearest entry answering LABEL below (NEXT) or above point.
Nil when there is none."
  (let* ((bol (line-beginning-position))
         (entries (zettel-workspace-prompt-entries--entries)))
    (nth 1 (seq-find (lambda (entry)
                       (and (equal (car entry) label)
                            (if next (> (nth 1 entry) bol) (< (nth 1 entry) bol))))
                     (if next entries (reverse entries))))))

(defun zettel-workspace-prompt-entries--open-on (label neighbor next)
  "From LABEL's line, open a line below (NEXT) or above, answering NEIGHBOR.
THE ONE OPENING of a line beside an entry, for the sibling-opening keys:
the new line opens on `NEIGHBOR - ', or empty when NEIGHBOR is nil.  An
entry already answering NEIGHBOR that way is not opened again: point moves
to the end of that entry's line, in insert mode."
  (let ((existing (and neighbor (zettel-workspace-prompt-entries--existing neighbor next))))
    (if existing
        (progn
          (goto-char existing)
          (end-of-line)
          (evil-insert-state)
          (let ((ws (zettel-workspace-prompt-entries--ws)))
            (zettel-workspace--log ws "elisp.prompt-entries.open-existing ws={ws} label={label} neighbor={neighbor} at={at}"
                             :ws ws :label label :neighbor neighbor :at existing)))
      (if next (evil-open-below 1) (evil-open-above 1))
      (when neighbor (insert (zettel-workspace-prompt-entries-opening neighbor))))))

;;;; ---- Opening an entry's sibling ----
;;
;; `M-j' and `M-k' on an entry line in insert mode open the entry's sibling:
;; `M-j' opens a line above answering the previous one (`3.3 - ' opens
;; `3.2 - '), `M-k' a line below answering the next one (`3.4 - ').  The
;; sibling is the label's last numeral stepped by one, whether or not the
;; tree the entry targets holds it, so nothing is asked of the daemon.  A
;; first sibling has none above: the line stays as it was and the composer
;; says so.  An entry already answering the sibling that way is gone to
;; rather than opened twice.  Off an entry line either key is what it always
;; was.

(defun zettel-workspace-prompt-entries--sibling (label offset)
  "The label of LABEL's sibling OFFSET places along, or nil before the first.
Only LABEL's last numeral moves: `3.3' with -1 is `3.2', with 1 `3.4', and
`3.1' with -1 is nil.  LABEL is one the grammar read, so a label that is no
dotted run of numerals is an error."
  (unless (string-match "\\`\\(\\(?:[0-9]+\\.\\)*\\)\\([0-9]+\\)\\'" label)
    (error "prompt-entries: %S is no dotted label" label))
  (let ((parent (match-string 1 label))
        (index (+ (string-to-number (match-string 2 label)) offset)))
    (and (> index 0) (concat parent (number-to-string index)))))

(defun zettel-workspace-prompt-entries--on-entry (kind way target none act)
  "Run ACT on point's entry label and the label TARGET names WAY from it.
THE ONE SHAPE of a command acting on point's entry and another label:
TARGET maps the entry's label to that label, or nil when none stands, and
ACT runs with both.  Off an entry line the command is refused; with no
label that way the composer flashes NONE, a format of the entry's label.
KIND names the command in its records (`step', `sibling'), which carry
WAY, a direction keyword."
  (let* ((ws (zettel-workspace-prompt-entries--ws))
         (label (zettel-workspace-prompt-entries--label-at-point))
         (to (and label (funcall target label))))
    (cond
     ((null label)
      (zettel-workspace--info ws "elisp.prompt-entries.{kind}-off-entry ws={ws} way={way} point={point}" :kind kind :ws ws :way way :point (point))
      (user-error "Point is on no entry line"))
     ((null to)
      (zettel-workspace--info ws "elisp.prompt-entries.{kind}-none ws={ws} label={label} way={way}" :kind kind :ws ws :label label :way way)
      (zettel-workspace--input-flash ws (format none label)))
     (t (funcall act label to)))))

(defun zettel-workspace-prompt-entries--open-sibling (next)
  "Open a line below (NEXT) or above point's entry, answering its sibling that way.
A first sibling has none above: nothing opens, and the composer says so."
  (let ((way (if next :next :previous)))
    (zettel-workspace-prompt-entries--on-entry
     "sibling" way
     (lambda (label) (zettel-workspace-prompt-entries--sibling label (if next 1 -1)))
     "%s is the first sibling"
     (lambda (label sibling)
       (let ((ws (zettel-workspace-prompt-entries--ws)))
         (zettel-workspace--info ws "elisp.prompt-entries.sibling ws={ws} label={label} way={way} sibling={sibling}"
                           :ws ws :label label :way way :sibling sibling))
       (zettel-workspace-prompt-entries--open-on label sibling next)))))

(defun zettel-workspace-prompt-entries-open-sibling-above ()
  "Open a line above point's entry, answering its previous sibling.
The composer's `M-j' in insert mode on an entry line: `3.3 - ' opens
`3.2 - ' above it."
  (interactive)
  (zettel-workspace-prompt-entries--open-sibling nil))

(defun zettel-workspace-prompt-entries-open-sibling-below ()
  "Open a line below point's entry, answering its next sibling.
The composer's `M-k' in insert mode on an entry line: `3.3 - ' opens
`3.4 - ' below it."
  (interactive)
  (zettel-workspace-prompt-entries--open-sibling t))

;;;; ---- Stepping an entry along its tree ----
;;
;; `C-i' and `C-o' on an entry line, in command or insert mode, relabel the
;; entry to answer another node of the tree the entry targets, the entry's
;; words kept.  `C-i' steps on, to the node read after it: its first child
;; (`3.2 - ' becomes `3.2.1 - '), else its next sibling (`3.3 - '), else the
;; next sibling of its nearest ancestor that has one (`4 - ').  `C-o' steps
;; out, to its parent (`3.2 - ' becomes `3 - '), else back to its previous
;; sibling, so a root steps back to the previous root (`3 - ' becomes
;; `2 - ').  The daemon finds the node
;; (FindEntryNeighbor's `following' and `enclosing').  Off an entry line either
;; key is what it always was; `C-i' is Doom's GUI-only `[C-i]' event, so `TAB'
;; is never taken.

(defun zettel-workspace-prompt-entries--relabel (from to)
  "Replace point's entry label FROM with TO, point keeping its place after it.
Point after the label stays as far from the line's end as it was; point in
or before the label moves to the new label's end."
  (let* ((beg (line-beginning-position))
         (end (+ beg (length from)))
         (from-eol (- (line-end-position) (point)))
         (after (> (point) end)))
    (unless (equal (buffer-substring-no-properties beg end) from)
      (error "prompt-entries: the entry line does not open on its label %S" from))
    (delete-region beg end)
    (goto-char beg)
    (insert to)
    (when after (goto-char (- (line-end-position) from-eol)))))

(defun zettel-workspace-prompt-entries--step (way none)
  "Relabel point's entry to answer its node's neighbor WAY.
WAY is `:following', `:enclosing' or `:previous' (EntryNeighborDirection).
A node with no neighbor that way keeps its label, and the composer flashes
NONE, a format of the label."
  (zettel-workspace-prompt-entries--on-entry
   "step" way
   (lambda (label) (zettel-workspace-prompt-entries--neighbor label way))
   none
   (lambda (label to)
     (zettel-workspace-prompt-entries--relabel label to)
     (let ((ws (zettel-workspace-prompt-entries--ws)))
       (zettel-workspace--info ws "elisp.prompt-entries.stepped ws={ws} label={label} way={way} to={to}"
                         :ws ws :label label :way way :to to)))))

(defun zettel-workspace-prompt-entries-step-on ()
  "Relabel point's entry to answer the node read after its own.
The composer's `C-i' on an entry line: `3.2 - ' becomes `3.2.1 - ', or
`3.3 - ' when 3.2 has no child, or `4 - ' when 3 has no later child, its
words kept, the node found in the tree the entry targets.  The tree's
last node keeps its label, and the composer says so."
  (interactive)
  (zettel-workspace-prompt-entries--step :following "%s is the last node to answer"))

(defun zettel-workspace-prompt-entries-step-back ()
  "Relabel point's entry to answer its node's parent, `C-i' stepped out of.
The composer's `C-o' on an entry line: `3.2 - ' becomes `3 - ', its words
kept, the node found in the tree the entry targets.  A root has no parent, so
it steps back to the previous root (`3 - ' becomes `2 - ').  The first root
keeps its label, and the composer says so."
  (interactive)
  (zettel-workspace-prompt-entries--step :enclosing "%s is the first node to answer"))

(defun zettel-workspace-prompt-entries--entry-empty-p ()
  "Non-nil when point's entry line holds only ` -' and blanks after its label."
  (let ((label (zettel-workspace-prompt-entries--label-at-point)))
    (and label
         (string-match-p "\\`[ \t]*-?[ \t]*\\'"
                         (buffer-substring-no-properties
                          (+ (line-beginning-position) (length label)) (line-end-position))))))

(defun zettel-workspace-prompt-entries--advance-or-open (next none)
  "Relabel an empty entry to its neighbor node, else open that node.
The neighbor is below (NEXT) or above point's entry.
THE ONE SHAPE of `C-SPC' and `C-S-SPC': the daemon names the node NEXT
`:next' or else `:previous' from the entry's own.  An entry with nothing
after its label is relabeled to that node; a filled entry opens a line
below (NEXT) or above answering it, or goes to the entry already answering
it that way.  With no such node the composer flashes NONE, a format of the
entry's label."
  (let ((way (if next :next :previous)))
    (if (zettel-workspace-prompt-entries--entry-empty-p)
        (zettel-workspace-prompt-entries--step way none)
      (zettel-workspace-prompt-entries--on-entry
       "advance" way
       (lambda (label) (zettel-workspace-prompt-entries--neighbor label way))
       none
       (lambda (label to)
         (let ((ws (zettel-workspace-prompt-entries--ws)))
           (zettel-workspace--info ws "elisp.prompt-entries.advance-open ws={ws} label={label} way={way} to={to}"
                             :ws ws :label label :way way :to to))
         (zettel-workspace-prompt-entries--open-on label to next))))))

(defun zettel-workspace-prompt-entries--blank-line-p ()
  "Non-nil when point's line holds nothing but blanks."
  (save-excursion
    (beginning-of-line)
    (looking-at-p "[ \t]*$")))

(defun zettel-workspace-prompt-entries--label-above ()
  "The label of the nearest entry whose line is above point's, or nil.
The nearest one, filled or blank: an entry holding only its label counts."
  (let ((bol (line-beginning-position)))
    (car (car (last (seq-filter (lambda (entry) (< (nth 1 entry) bol))
                                (and zettel-workspace-prompt-entries--parser
                                     (zettel-workspace-prompt-entries--entries))))))))

(defun zettel-workspace-prompt-entries--open-from-blank ()
  "On a blank line, write the next node after the nearest entry above, in place.
The line takes `LABEL - ' for the node the daemon names `:next' from the
nearest entry above, as `C-SPC' on that entry would open a line below it,
except that no line is opened: point's own blank line is the one filled.
The nearest entry above is the nearest of any kind, blank ones included.
With no such node the composer flashes that it is the last sibling."
  (let* ((ws (zettel-workspace-prompt-entries--ws))
         (label (zettel-workspace-prompt-entries--label-above))
         (to (and label (zettel-workspace-prompt-entries--neighbor label :next))))
    (cond
     ((null label)
      (zettel-workspace--info ws "elisp.prompt-entries.blank-no-entry-above ws={ws} point={point}" :ws ws :point (point))
      (user-error "No entry above point"))
     ((null to)
      (zettel-workspace--info ws "elisp.prompt-entries.blank-none ws={ws} label={label} way=:next" :ws ws :label label)
      (zettel-workspace--input-flash ws (format "%s is the last sibling to answer" label)))
     (t
      (zettel-workspace--info ws "elisp.prompt-entries.blank-open ws={ws} label={label} way=:next to={to}" :ws ws :label label :to to)
      (delete-region (line-beginning-position) (line-end-position))
      (insert (zettel-workspace-prompt-entries-opening to))))))

(defun zettel-workspace-prompt-entries--no-entries-p ()
  "Non-nil when the composer's buffer holds no entry at all."
  (and zettel-workspace-prompt-entries--parser
       (null (zettel-workspace-prompt-entries--entries))))

(defun zettel-workspace-prompt-entries--open-first ()
  "Start the first entry, `1 - ', at the bottom of a buffer with no entries.
Point ends after the separator.  Text already at the bottom keeps its line:
the entry opens on a new line below it."
  (let ((ws (zettel-workspace-prompt-entries--ws)))
    (zettel-workspace--info ws "elisp.prompt-entries.open-first ws={ws}" :ws ws)
    (goto-char (point-max))
    (unless (or (bobp) (bolp) (zettel-workspace-prompt-entries--blank-line-p))
      (insert "\n"))
    (delete-region (line-beginning-position) (line-end-position))
    (insert (zettel-workspace-prompt-entries-opening "1"))))

(defun zettel-workspace-prompt-entries-advance-or-open-sibling ()
  "Advance an empty entry to its next sibling, else open the next sibling below.
The composer's `C-SPC' in insert mode on an entry line.  An entry with
nothing after its label (`1.2 - ') is relabeled to the next sibling in the
tree the entry targets, else its nearest ancestor's next sibling
\(`1.2 - ' becomes `1.3 - ', or `2 - ' when 1 has no later child), as
`zettel-workspace-prompt-entries-step-on' relabels.  A filled entry opens a line
below answering that same node, so a last sibling opens its aunt
\(`1.3 - yes' opens `2 - ' when 1 has no later child), never a sibling
the tree lacks.  With no such node the composer says so.
On a blank line the line is filled with that node of the nearest entry
above instead, whether or not that entry is blank
\(`zettel-workspace-prompt-entries--open-from-blank').  With no entry in the
buffer yet, `1 - ' is started at the bottom
\(`zettel-workspace-prompt-entries--open-first')."
  (interactive)
  (cond
   ((zettel-workspace-prompt-entries--no-entries-p)
    (zettel-workspace-prompt-entries--open-first))
   ((zettel-workspace-prompt-entries--label-at-point)
    (zettel-workspace-prompt-entries--advance-or-open t "%s is the last sibling to answer"))
   (t (zettel-workspace-prompt-entries--open-from-blank))))

(defun zettel-workspace-prompt-entries-retreat-or-open-previous ()
  "Step an empty entry back to the node before it, else open that node above.
The composer's `C-S-SPC' in insert mode on an entry line, `C-SPC' undone.
The node before is the previous sibling in the tree the entry targets, else
the parent (`1.2' gives `1.1', `1.1' gives `1').  An entry with nothing
after its label is relabeled to it; a filled entry opens a line above
answering it.  With no such node the composer says so."
  (interactive)
  (zettel-workspace-prompt-entries--advance-or-open nil "%s is the first node to answer"))

(defun zettel-workspace-prompt-entries-newline ()
  "Insert a newline, first clearing point's line when it is an empty entry.
The composer's `S-RET' on an entry line.  An entry with nothing after its
label (`2.1 - ') is emptied, so the label is not left behind, and point
moves to the new line below.  A filled entry keeps its text."
  (interactive)
  (when (zettel-workspace-prompt-entries--entry-empty-p)
    (delete-region (line-beginning-position) (line-end-position)))
  (newline))

(defun zettel-workspace-prompt-entries--on-entry-filter (command)
  "COMMAND on an entry line, else nil, so the key off one keeps its own binding."
  (and (zettel-workspace-prompt-entries--label-at-point) command))

(defun zettel-workspace-prompt-entries--on-entry-or-blank-filter (command)
  "COMMAND on an entry line, a blank line below an entry, or with no entry at all."
  (and (or (zettel-workspace-prompt-entries--label-at-point)
           (zettel-workspace-prompt-entries--no-entries-p)
           (and zettel-workspace-prompt-entries--parser
                (zettel-workspace-prompt-entries--blank-line-p)
                (zettel-workspace-prompt-entries--label-above)))
       command))

(defun zettel-workspace-prompt-entries--on-entry-binding (command &optional filter)
  "A binding running COMMAND on an entry line and falling through elsewhere.
THE ONE SHAPE of every entry-only key: a `menu-item' whose filter
(`zettel-workspace-prompt-entries--on-entry-filter', or FILTER when given)
yields
nil off an entry line, so the key lookup goes on to the next map."
  `(menu-item "" ,command :filter ,(or filter 'zettel-workspace-prompt-entries--on-entry-filter)))

(defconst zettel-workspace-prompt-entries--entry-keys
  `(([C-i] . ,(zettel-workspace-prompt-entries--on-entry-binding #'zettel-workspace-prompt-entries-step-on))
    (,(kbd "C-o") . ,(zettel-workspace-prompt-entries--on-entry-binding #'zettel-workspace-prompt-entries-step-back)))
  "The composer's entry-only keys in command and insert mode, as (KEY . BINDING).
`C-i' steps on and `C-o' steps out on an entry line, and both fall through
elsewhere.  `[C-i]' is the event Doom decodes a GUI `C-i' into when a
binding for it stands, so `TAB' keeps its own meaning.")

(defconst zettel-workspace-prompt-entries--insert-entry-keys
  `((,(kbd "M-j") . ,(zettel-workspace-prompt-entries--on-entry-binding #'zettel-workspace-prompt-entries-open-sibling-above))
    (,(kbd "M-k") . ,(zettel-workspace-prompt-entries--on-entry-binding #'zettel-workspace-prompt-entries-open-sibling-below))
    (,(kbd "C-SPC") . ,(zettel-workspace-prompt-entries--on-entry-binding #'zettel-workspace-prompt-entries-advance-or-open-sibling 'zettel-workspace-prompt-entries--on-entry-or-blank-filter))
    (,(kbd "C-S-SPC") . ,(zettel-workspace-prompt-entries--on-entry-binding #'zettel-workspace-prompt-entries-retreat-or-open-previous))
    (,(kbd "S-RET") . ,(zettel-workspace-prompt-entries--on-entry-binding #'zettel-workspace-prompt-entries-newline)))
  "The composer's entry-only keys in insert mode, as (KEY . BINDING).
`M-j' opens the previous sibling above and `M-k' the next one below.
`C-SPC' advances an empty entry to its next sibling or aunt, else opens
that node below.  `C-S-SPC' steps an empty entry back to the node before
it, else opens that node above.  `S-RET' clears an empty entry as it
opens the next line.  All act on an entry line and fall through elsewhere.")

(defun zettel-workspace-prompt-entries-bind-keys ()
  "Bind the composer's entry-aware keys.
`C-i' and `C-o' in command and insert mode step an entry line's entry
\(`zettel-workspace-prompt-entries--entry-keys'), and `M-j', `M-k', `C-SPC' and
`C-S-SPC' in insert mode open its sibling
\(`zettel-workspace-prompt-entries--insert-entry-keys')."
  (pcase-dolist (`(,key . ,binding) zettel-workspace-prompt-entries--entry-keys)
    (evil-define-key* '(normal insert) zettel-workspace-input-mode-map key binding))
  (pcase-dolist (`(,key . ,binding) zettel-workspace-prompt-entries--insert-entry-keys)
    (evil-define-key* 'insert zettel-workspace-input-mode-map key binding)))

(with-eval-after-load 'evil
  (zettel-workspace-prompt-entries-bind-keys))

(provide 'prompt-entries)

;;; prompt-entries.el ends here
