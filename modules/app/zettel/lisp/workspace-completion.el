;;; workspace-completion.el --- workspace-name completion in the composer -*- lexical-binding: t; -*-

;;; Commentary:

;; A WORD IN THE COMPOSER THAT BEGINS A PART OF A MENTIONABLE WORKSPACE'S
;; NAME COMPLETES TO IT: typing `zettel-workspace-ski', or `skill', or
;; `skill-mig', offers `zettel-workspace-skill-migration' while that workspace is
;; open.  The candidates are the composer's own workspace's mention targets
;; (`zettel-workspace-host-mention-targets'), the very set the daemon serves that
;; workspace's page as the names its feed links, so a name the composer
;; completes is always a link in the feed.  They are read from the push
;; already in hand, so completion never waits on the daemon.
;;
;; A NAME WORD is a run of the characters workspace names are made of
;; (`zettel-workspace--workspace-completion-name-chars').  A word that is part of a
;; slash word is the command completion's (command-completion.el), and one
;; that is part of a hash word the Slack channels' (slack-channel-completion.el),
;; never this one's.
;;
;; MATCHING IS AT A NAME PART'S START, NOT ANYWHERE.  A name's parts are
;; split at `-', `_' and `.' (`zettel-workspace--workspace-completion-separators'),
;; and a word matches a name it occurs in starting at the name's start or
;; just after a separator.  The slash commands match anywhere, and then
;; fuzzily, because a slash word is always a command; a name word is any
;; word of prose, so matching anywhere would offer `parser-migration' for
;; `on'.  The candidates are narrowed so here, and their table
;; (`zettel-workspace--workspace-completion-table') names its own category, given
;; the `substring' style, so a completion UI keeps every one of them.
;;
;; THE ORDER IS THE READER'S, then the workspace's.  A name taken from this
;; completion before is offered first, then one the composer's own workspace
;; mentioned in its final responses, then the rest (completion-order.el).
;;
;; EACH NAME IS ANNOTATED WITH ITS REPOSITORY, in a column aligned past the
;; longest name offered and drawn in a dimmer face
;; (`zettel-workspace-workspace-completion-repository'), read from the same push.
;; Every target names one workspace, so each annotation names one
;; repository.
;;
;; A WORD MATCHING NO OPEN WORKSPACE'S NAME FALLS THROUGH: the capf answers
;; nil, so the next completion function answers it.  It decides that by its
;; own table (`zettel-workspace-completion-match-capf', completion-match.el), never
;; by Emacs's prefix-only `:exclusive no' test, which would drop every match
;; past a name's first part.
;;
;; A MENTIONABLE WORKSPACE'S NAME IS PURPLE IN THE COMPOSER, as a known slash
;; command is: every name word that names a mention target exactly -- typed,
;; completed or pasted -- takes `zettel-workspace-composer-known' through an overlay
;; (composer-mark.el), the one face the known commands wear.  A name word
;; ending a sentence is matched without its trailing periods, as a slash word
;; is matched without its closing punctuation.  An edit re-marks the lines it
;; touched; a change of a workspace's mention targets re-marks its composer
;; whole.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace-host-mention-targets "zettel-workspace-host" (ws))
(declare-function zettel-workspace-annotation-column "zettel-workspace-core" (names gap))
(declare-function zettel-workspace-completion-match-capf "completion-match" (beg end table &rest props))
(declare-function zettel-workspace-completion-match-table "completion-match" (category collection &optional sort))
(declare-function zettel-workspace-completion-match-part-starts "completion-match" (word names separators))
(declare-function zettel-workspace-completion-order-sorter "completion-order" (kind mentioned key))
(declare-function zettel-workspace-completion-order-exit-function "completion-order" (ws kind key))
(declare-function zettel-workspace-host-mentions "zettel-workspace-host" (ws kind))
(declare-function zettel-workspace--buffer-owner "zettel-workspace-core" (buf))
(declare-function zettel-workspace-composer-mark-lines "composer-mark" (beg end tag find))
(declare-function zettel-workspace--input-composers "input" ())

(defvar zettel-workspace-host-mention-targets-functions)
(defvar zettel-workspace-sigil-word-sigils)

(defface zettel-workspace-workspace-completion-repository
  '((t :inherit shadow))
  "Face of the repository column beside each workspace name the composer offers.
Dimmer than the name, so the name stays what the eye reads first."
  :group 'zettel-workspace)

(defconst zettel-workspace--workspace-completion-name-chars "-a-zA-Z0-9_."
  "The characters a workspace name word is made of, as a `skip-chars' set.")

(defun zettel-workspace--workspace-completion-bounds ()
  "Return (START . END) of the name word around point, or nil.
Nil when point is in no name word, and when the word is part of a sigil
word: the character before it is `/' (a command) or `#' (a Slack
channel)."
  (save-excursion
    (let* ((here (point))
           (start (progn (skip-chars-backward zettel-workspace--workspace-completion-name-chars) (point)))
           (end (progn (goto-char here)
                       (skip-chars-forward zettel-workspace--workspace-completion-name-chars)
                       (point))))
      (when (and (< start end)
                 (not (memq (char-before start) zettel-workspace-sigil-word-sigils)))
        (cons start end)))))

(defconst zettel-workspace--workspace-completion-separators "-_."
  "The characters that split a workspace name into the parts a word may begin.")

(defun zettel-workspace--workspace-completion-matches (word names)
  "Return the NAMES WORD occurs in at a part's start, in NAMES's order.
A part starts at the name's start or just after one of
`zettel-workspace--workspace-completion-separators'
\(`zettel-workspace-completion-match-part-starts')."
  (zettel-workspace-completion-match-part-starts
   word names zettel-workspace--workspace-completion-separators))

(defconst zettel-workspace--workspace-completion-category 'zettel-workspace-workspace-name
  "This capf's own completion category, named to no other table's.
Registered just below, in `completion-category-defaults', with the
`substring' style: the candidates are already narrowed to the names a word
begins a part of (`zettel-workspace--workspace-completion-matches'), and the
style only keeps a completion UI from narrowing them again by prefix.")

(add-to-list 'completion-category-defaults
             (list zettel-workspace--workspace-completion-category '(styles substring basic)))

(defun zettel-workspace--workspace-completion-table (names &optional sort)
  "Return a completion table over NAMES, in this capf's own category.
SORT, when given, is the order a completion UI offers them in
\(`zettel-workspace-completion-match-table')."
  (zettel-workspace-completion-match-table zettel-workspace--workspace-completion-category names sort))

(defun zettel-workspace--workspace-completion-annotation (workspaces)
  "Return the `:annotation-function' over WORKSPACES.
WORKSPACES is a list of (NAME . REPOSITORIES).
Each name's annotation is its repositories' names, comma-joined, in
`zettel-workspace-workspace-completion-repository', padded so the column starts
two spaces past the longest name in WORKSPACES.  Empty for a name whose
repository the daemon did not state."
  (let ((column (zettel-workspace-annotation-column (mapcar #'car workspaces) 2)))
    (lambda (candidate)
      (let ((repositories (cdr (assoc candidate workspaces))))
        (if repositories
            (concat (make-string (- column (string-width candidate)) ?\s)
                    (propertize (string-join repositories ", ")
                                'face 'zettel-workspace-workspace-completion-repository))
          "")))))

(defun zettel-workspace--workspace-completion-workspaces (ws)
  "Return WS's composer's completable workspaces, as (NAME . REPOSITORIES).
One element per mention target of WS (`zettel-workspace-host-mention-targets'),
REPOSITORIES the one repository the daemon stated for it, or nil."
  (mapcar (lambda (target)
            (let ((repository (plist-get target :repository)))
              (cons (plist-get target :name) (and repository (list repository)))))
          (zettel-workspace-host-mention-targets ws)))

(defun zettel-workspace-workspace-completion-at-point ()
  "Complete the name word at point against its composer's mention targets.
The composer's `completion-at-point-functions' entry.  Answers nil when
point is in no name word, or the word begins a part of no target's name.
Each name is annotated with its repository
\(`zettel-workspace--workspace-completion-annotation').  Deliberately unlogged:
completion runs per keystroke."
  (when-let* ((bounds (zettel-workspace--workspace-completion-bounds))
              (ws (zettel-workspace--buffer-owner (current-buffer)))
              (word (buffer-substring-no-properties (car bounds) (cdr bounds)))
              (workspaces (zettel-workspace--workspace-completion-workspaces ws))
              (names (zettel-workspace--workspace-completion-matches
                      word (mapcar #'car workspaces))))
    (zettel-workspace-completion-match-capf
     (car bounds) (cdr bounds)
     (zettel-workspace--workspace-completion-table
      names
      (zettel-workspace-completion-order-sorter
       'workspace (zettel-workspace-host-mentions ws 'workspace) #'identity))
     :exit-function (zettel-workspace-completion-order-exit-function ws 'workspace #'identity)
     :annotation-function
     (zettel-workspace--workspace-completion-annotation
      (mapcar (lambda (name) (assoc name workspaces)) names)))))

;;;; ---- Marking mentionable workspaces' names ----

(defun zettel-workspace--workspace-completion-known-word (start end names)
  "Return (START . END'), the name word START to END naming one of NAMES, or nil.
END' is END, or END less the word's trailing periods when only the shorter
word names one."
  (let* ((word (buffer-substring-no-properties start end))
         (bare (string-trim-right word "\\.+")))
    (cond
     ((member word names) (cons start end))
     ((and (not (string-empty-p bare)) (member bare names))
      (cons start (+ start (length bare)))))))

(defun zettel-workspace--workspace-completion-next-known (names)
  "Return a finder of the next name word naming one of NAMES, for marking.
The finder takes a LIMIT and answers the next such word before it as
(START . END), or nil, leaving point past it.  A name word is
`zettel-workspace--workspace-completion-bounds''s: a word that is part of a
slash
word is never one."
  (let ((re (concat "[" zettel-workspace--workspace-completion-name-chars "]+")))
    (lambda (limit)
      (let (found)
        (while (and names (not found) (re-search-forward re limit t))
          (unless (memq (char-before (match-beginning 0)) zettel-workspace-sigil-word-sigils)
            (setq found (zettel-workspace--workspace-completion-known-word
                         (match-beginning 0) (match-end 0) names))))
        found))))

(defun zettel-workspace--workspace-completion-mark (beg end)
  "Mark every mention target's name on lines BEG to END, unmarking the rest.
The targets are the current buffer's owner's
\(`zettel-workspace-host-mention-targets'), none when the buffer has no owner.
Marked through `zettel-workspace-composer-mark-lines', in the face known slash
commands wear."
  (zettel-workspace-composer-mark-lines
   beg end 'zettel-workspace-workspace-completion-known
   (zettel-workspace--workspace-completion-next-known
    (when-let* ((ws (zettel-workspace--buffer-owner (current-buffer))))
      (mapcar (lambda (target) (plist-get target :name))
              (zettel-workspace-host-mention-targets ws))))))

(defun zettel-workspace--workspace-completion-on-change (beg end _len)
  "Re-mark the composer's lines BEG to END after an edit.
The composer's `after-change-functions' entry; unlogged, as it runs per
keystroke."
  (zettel-workspace--workspace-completion-mark beg end))

(defun zettel-workspace--workspace-completion-mark-composers (ws)
  "Re-mark WS's composers whole, as WS's mention targets changed.
Installed on `zettel-workspace-host-mention-targets-functions'; unlogged, as the
push it follows is logged."
  (dolist (buf (zettel-workspace--input-composers))
    (when (equal (zettel-workspace--buffer-owner buf) ws)
      (with-current-buffer buf
        (zettel-workspace--workspace-completion-mark (point-min) (point-max))))))

(add-hook 'zettel-workspace-host-mention-targets-functions #'zettel-workspace--workspace-completion-mark-composers)

(provide 'workspace-completion)
;;; workspace-completion.el ends here
