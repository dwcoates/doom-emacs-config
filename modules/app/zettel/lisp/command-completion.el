;;; command-completion.el --- slash-command completion in the composer -*- lexical-binding: t; -*-

;;; Commentary:

;; A WORD STARTING WITH `/' IN THE COMPOSER COMPLETES AGAINST THE WORKSPACE'S
;; RUNTIME.  The candidates are every slash command the workspace's agent
;; runtime answers -- its built-ins and every skill, custom command, plugin
;; command and MCP prompt the user added to it -- exactly as the runtime
;; itself listed them.  Nothing here knows a command by name: the closed set
;; the daemon recognizes is a different, smaller thing.
;;
;; WHERE THE LIST COMES FROM.  The shim reads the runtime's command list and
;; states it on its session stream; the daemon keeps the last statement per
;; workspace and answers it on `ListSlashCommands'.  This file asks for it
;; and keeps the answer buffer-locally in the composer.
;;
;; WHEN IT ASKS.  Each time the user types a slash that begins a word -- a
;; bare `/' the composer has not asked for at this edit -- so a skill added
;; mid-session is offered from the next slash word on.  A composer that has
;; never asked also asks for a longer slash word (one pasted whole).  The ask
;; is asynchronous: completion is served from the catalog already in hand
;; and never waits on the daemon.  Company asks this function for its prefix
;; on the bare `/', before its minimum prefix length lets it draw anything,
;; so the answer is normally in hand by the word's second character.
;;
;; A SLASH WORD NAMING NO COMMAND FALLS THROUGH.  `/usr/local', or any slash
;; word the catalog's styles match nothing for, answers nil, so the next
;; completion function answers it.  The capf decides that itself, by its own
;; styles (`zettel-workspace-completion-match-capf', completion-match.el), never by
;; Emacs's prefix-only `:exclusive no' test, which dropped every substring
;; match before company saw it.
;;
;; MATCHING IS BY SUBSTRING, NOT ONLY PREFIX.  Typing `/profile' or `/prof'
;; offers `/zettel-profile'.  The candidates are not a plain list: they
;; are wrapped in a completion table (`zettel-workspace--command-completion-table')
;; that answers its own `metadata' category
;; (`zettel-workspace--command-completion-category'), and that category alone --
;; via `completion-category-defaults', never the user's own
;; `completion-category-overrides' -- is given the `substring' style.  Every
;; other completion in Emacs, including the user's own, still follows
;; whatever `completion-styles' they have set.
;;
;; THE ORDER IS THE READER'S, then the workspace's.  A command taken from this
;; completion before is offered first, then one the composer's own workspace
;; mentioned in its final responses, then the runtime's order
;; (completion-order.el).
;;
;; A POPUP ROW STAYS NARROW.  Each candidate's annotation (argument hint,
;; then description) is cut to `zettel-workspace-command-completion-annotation-width'
;; columns; the full description is the candidate's doc signature.
;;
;; PUNCTUATION AROUND A SLASH WORD IS NOT PART OF IT, so `(/merge-queue).'
;; completes and marks `/merge-queue' just as a whitespace-bounded one does:
;; a slash word is the `/' sigil word (sigil-word.el), which also owns the
;; table that completes the text after the slash.
;;
;; A KNOWN COMMAND IS PURPLE IN THE COMPOSER.  Every slash word naming a
;; command in the catalog in hand -- typed, completed or pasted -- takes
;; `zettel-workspace-composer-known' through an overlay (composer-mark.el).  An edit
;; re-marks the lines it touched; a newly installed catalog re-marks the
;; whole composer.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)
(require 'minibuffer)

(declare-function zettel-workspace--buffer-owner "zettel-workspace-core" (buf))
(declare-function zettel-workspace-host-ref "zettel-workspace-host" (ws))
(declare-function zettel-workspace-host-conn-or-primary "zettel-workspace-host" (ws))
(declare-function zettel-workspace-host-route-handover "zettel-workspace-host" (ws arm slug))
(declare-function zettel-workspace-completion-match-capf "completion-match" (beg end table &rest props))
(declare-function zettel-workspace-sigil-word-bounds "sigil-word" (sigil))
(declare-function zettel-workspace-sigil-word-table "sigil-word" (category sigil candidates &optional sort))
(declare-function zettel-workspace-sigil-word-ask-key "sigil-word" (bounds unanswered))
(declare-function zettel-workspace-sigil-word-next-known "sigil-word" (sigil known-p limit))
(declare-function zettel-workspace-completion-order-sorter "completion-order" (kind mentioned key))
(declare-function zettel-workspace-completion-order-exit-function "completion-order" (ws kind key))
(declare-function zettel-workspace-host-mentions "zettel-workspace-host" (ws kind))
(declare-function zettel-workspace-composer-mark-lines "composer-mark" (beg end tag find))
(declare-function zettel-workspace-rpc-list-slash-commands "zettel-workspace-rpc" (conn request &rest keys))

(defcustom zettel-workspace-command-completion-annotation-width 25
  "Columns a completion candidate's annotation may take in the popup."
  :type 'natnum
  :group 'zettel-workspace)

(defvar-local zettel-workspace--command-completion-catalog nil
  "The slash commands this composer completes, or nil when none are known.
A list of decoded `SessionCommandCatalogEntry' plists, in the runtime's
order, as the daemon last answered them.")

(defvar-local zettel-workspace--command-completion-asked-at nil
  "The edit the composer last asked for its catalog at, or nil if it never has.
A cons (START . TICK): the bare slash word's start and the buffer's
`buffer-chars-modified-tick' when it was typed.  Typing a slash again --
even at the same position, as every prompt after a send does -- is a new
TICK, and so a new ask.")

;;;; ---- The slash word at point ----

(defun zettel-workspace--command-completion-bounds ()
  "Return (START . END) of the slash word around point, or nil.
The slash word is the `/' sigil word (`zettel-workspace-sigil-word-bounds')."
  (zettel-workspace-sigil-word-bounds ?/))

;;;; ---- Candidates ----

(defun zettel-workspace--command-completion-candidates (catalog)
  "Return the completion strings CATALOG offers: each name and alias, slashed."
  (cl-loop for entry in catalog
           append (cons (concat "/" (plist-get entry :name))
                        (mapcar (lambda (alias) (concat "/" alias))
                                (plist-get entry :aliases)))))

(defconst zettel-workspace--command-completion-category 'zettel-workspace-slash-command
  "This capf's own completion category, named to no other table's.
Registered just below, in `completion-category-defaults', with the
`substring' style, then `flex' -- so `/profile' offers `/zettel-profile'
by substring, not only by prefix, and `/arinst' offers `/zettel-install'
by its characters in order -- without touching the user's own
`completion-styles' or reaching for `completion-category-overrides',
which is the user's to set.")

(add-to-list 'completion-category-defaults
             (list zettel-workspace--command-completion-category '(styles substring flex basic)))

(defun zettel-workspace--command-completion-name (candidate)
  "Return the command name CANDIDATE completes: CANDIDATE less any leading `/'.
A completion UI hands back the bare name the field after the slash holds,
or the whole slashed word; both name the same command."
  (string-remove-prefix "/" candidate))

(defun zettel-workspace--command-completion-table (candidates &optional sort)
  "Return a completion table over CANDIDATES, in this capf's own category.
SORT, when given, is the order a completion UI offers them in.  The table
is the `/' sigil table (`zettel-workspace-sigil-word-table'): its field starts
after the slash, so `/profile' matches `/zettel-profile' by the
command's NAME."
  (zettel-workspace-sigil-word-table zettel-workspace--command-completion-category "/" candidates sort))

(defun zettel-workspace--command-completion-entry (catalog candidate)
  "Return the CATALOG entry CANDIDATE names, as its name or an alias, or nil."
  (let ((name (zettel-workspace--command-completion-name candidate)))
    (cl-find-if (lambda (entry)
                  (or (equal (plist-get entry :name) name)
                      (member name (plist-get entry :aliases))))
                catalog)))

(defun zettel-workspace--command-completion-annotation (catalog candidate)
  "Return CANDIDATE's annotation from CATALOG: its argument hint, then description.
Cut to `zettel-workspace-command-completion-annotation-width' columns, ending in
an ellipsis when cut.  Empty when the runtime stated neither."
  (let* ((entry (zettel-workspace--command-completion-entry catalog candidate))
         (parts (delq nil (list (plist-get entry :argument-hint)
                                (plist-get entry :description)))))
    (if parts
        (concat " " (truncate-string-to-width
                     (string-join parts "  ")
                     zettel-workspace-command-completion-annotation-width nil nil "…"))
      "")))

(defun zettel-workspace--command-completion-description (catalog candidate)
  "Return CANDIDATE's description from CATALOG, or nil when it states none."
  (plist-get (zettel-workspace--command-completion-entry catalog candidate) :description))

;;;; ---- Marking known commands ----

(defun zettel-workspace--command-completion-next-known (limit)
  "Return (START . END) of the next known slash word before LIMIT, or nil.
A known slash word names a command in the composer's catalog, by its name
or an alias (`zettel-workspace-sigil-word-next-known').  Point is left past the
word answered."
  (when-let* ((catalog zettel-workspace--command-completion-catalog))
    (zettel-workspace-sigil-word-next-known
     ?/ (lambda (word) (zettel-workspace--command-completion-entry catalog word)) limit)))

(defun zettel-workspace--command-completion-mark (beg end)
  "Mark every known slash word on the lines BEG to END, and unmark the rest.
The words are `zettel-workspace--command-completion-next-known''s, marked
through `zettel-workspace-composer-mark-lines'."
  (zettel-workspace-composer-mark-lines beg end 'zettel-workspace-command-completion-known
                                  #'zettel-workspace--command-completion-next-known))

(defun zettel-workspace--command-completion-on-change (beg end _len)
  "Re-mark the composer's lines BEG to END after an edit.
The composer's `after-change-functions' entry; unlogged, as it runs per
keystroke."
  (zettel-workspace--command-completion-mark beg end))

(defun zettel-workspace--command-completion-install (buf catalog)
  "Make CATALOG composer BUF's catalog and re-mark the whole composer.
A BUF that died since it asked is left alone."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq zettel-workspace--command-completion-catalog catalog)
      (zettel-workspace--command-completion-mark (point-min) (point-max)))))

;;;; ---- Asking the daemon ----

(defun zettel-workspace--command-completion-answered (ws buf response)
  "Install RESPONSE, a decoded `ListSlashCommandsResponse', into composer BUF.
WS names the workspace for the log.  A refusal leaves the catalog in hand
as it stood and is logged; a handover arm is walked by host.el."
  (pcase (plist-get response :arm)
    (:success
     (let ((catalog (plist-get response :value)))
       (pcase (plist-get catalog :arm)
         (:stated
          (let ((commands (plist-get (plist-get (plist-get catalog :value) :catalog) :commands)))
            (zettel-workspace--log ws "elisp.command-completion.answered ws={ws} outcome=stated commands={commands}"
                             :ws ws :commands (length commands))
            (zettel-workspace--command-completion-install buf commands)))
         (:unstated
          (zettel-workspace--log ws "elisp.command-completion.answered ws={ws} outcome=unstated" :ws ws)
          (zettel-workspace--command-completion-install buf nil))
         (other
          (zettel-workspace--error ws "elisp.command-completion.unknown-catalog-arm ws={ws} arm={arm}"
                             :ws ws :arm (prin1-to-string other))))))
    (:error
     (let ((cause (plist-get (plist-get response :value) :cause)))
       (unless (zettel-workspace-host-route-handover
                ws cause "elisp.command-completion.handover-refusal")
         (zettel-workspace--warn ws "elisp.command-completion.refused ws={ws} cause={cause}" :ws ws :cause (prin1-to-string cause)))))
    (other
     (zettel-workspace--error ws "elisp.command-completion.unknown-response-arm ws={ws} arm={arm}"
                        :ws ws :arm (prin1-to-string other)))))

(defun zettel-workspace-command-completion-refresh (ws)
  "Ask the daemon for WS's slash commands, for WS's composer (the current buffer).
Asynchronous: the answer replaces the composer's catalog when it arrives.
A workspace the daemon has not registered, or no connection, asks nothing
and says so in the log -- the next slash word asks again."
  (let ((ref (zettel-workspace-host-ref ws))
        (conn (zettel-workspace-host-conn-or-primary ws))
        (buf (current-buffer)))
    (cond
     ((null ref)
      (zettel-workspace--log ws "elisp.command-completion.refresh-skipped ws={ws} reason=no-ref" :ws ws))
     ((null conn)
      (zettel-workspace--log ws "elisp.command-completion.refresh-skipped ws={ws} reason=no-connection" :ws ws))
     (t
      (zettel-workspace--log ws "elisp.command-completion.refresh ws={ws}" :ws ws)
      (zettel-workspace-rpc-list-slash-commands
       conn (list :workspace ref)
       :on-response (lambda (response)
                      (zettel-workspace--command-completion-answered ws buf response))
       :on-failure (lambda (detail)
                     (zettel-workspace--warn ws "elisp.command-completion.transport-failure ws={ws} detail={detail}"
                                       :ws ws :detail (prin1-to-string detail))))))))

;;;; ---- completion-at-point ----

(defun zettel-workspace--command-completion-ask-key (bounds)
  "Return the ask key for the slash word at BOUNDS, or nil when it asks nothing.
A bare `/' asks; a longer slash word asks only in a composer that has never
asked (`zettel-workspace-sigil-word-ask-key')."
  (zettel-workspace-sigil-word-ask-key bounds (null zettel-workspace--command-completion-asked-at)))

(defun zettel-workspace-command-completion-at-point ()
  "Complete the slash word at point against the workspace's slash commands.
The composer's `completion-at-point-functions' entry.  Asks the daemon
again when a slash has just been typed (see
`zettel-workspace--command-completion-ask-key'), and answers from the catalog
in hand, or nil when nothing in it matches.  Deliberately unlogged per call:
completion runs per keystroke."
  (when-let* ((bounds (zettel-workspace--command-completion-bounds))
              (ws (zettel-workspace--buffer-owner (current-buffer))))
    (let ((key (zettel-workspace--command-completion-ask-key bounds)))
      (when (and key (not (equal key zettel-workspace--command-completion-asked-at)))
        (setq zettel-workspace--command-completion-asked-at key)
        (zettel-workspace-command-completion-refresh ws)))
    (let ((catalog zettel-workspace--command-completion-catalog))
      (zettel-workspace-completion-match-capf
       (car bounds) (cdr bounds)
       (zettel-workspace--command-completion-table
        (zettel-workspace--command-completion-candidates catalog)
        (zettel-workspace-completion-order-sorter
         'command (zettel-workspace-host-mentions ws 'command) #'zettel-workspace--command-completion-name))
       :exit-function
       (zettel-workspace-completion-order-exit-function ws 'command #'zettel-workspace--command-completion-name)
       :annotation-function
       (lambda (candidate) (zettel-workspace--command-completion-annotation catalog candidate))
       :company-docsig
       (lambda (candidate) (zettel-workspace--command-completion-description catalog candidate))))))

(provide 'command-completion)
;;; command-completion.el ends here
