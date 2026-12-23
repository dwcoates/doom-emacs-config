;;; spell.el --- spellcheck the composer as you type -*- lexical-binding: t; -*-

;;; Commentary:

;; The composer is spellchecked by `flyspell-mode' running hunspell against
;; ONE dictionary: SCOWL size 80, the largest size SCOWL recommends for
;; spellchecking.  `bin/requirements.sh' installs it as the `spell-dictionary'
;; entry of `lisp/requirements.json' (a `download' kind, pinned by sha256),
;; and that manifest's `hunspell' entry installs the program.  The manifest
;; sits in `lisp/', beside the code that reads it.
;;
;; THE MANIFEST IS THE ONE RECORD of where the dictionary lives and what it is
;; called.  This file reads the `spell-dictionary' entry rather than naming
;; the directory or the file again, so the runner that installs the
;; dictionary and the editor that reads it cannot disagree about either.
;;
;; EMACS'S SPELLCHECKER IS GLOBAL, THE COMPOSER'S DICTIONARY IS LOCAL.
;; ispell.el reads its program and the process environment from inside
;; temporary buffers (`ispell-check-version', the hunspell dictionary
;; discovery), where a composer's buffer-local values are invisible: a
;; buffer-local program was answered by whatever `ispell' the global value
;; named, which then hung on hunspell's replies.  So the first composer
;; points Emacs's `ispell-program-name' at hunspell, puts the dictionary's
;; dir on hunspell's `DICPATH', and registers the dictionary in
;; `ispell-local-dictionary-alist' (`zettel-workspace--spell-configure-ispell').
;; Choosing that dictionary, the code-skipping predicate and the keys stay
;; local to each composer.
;;
;; A COMPOSER BORN WITHOUT THE PROGRAM OR THE DICTIONARY is not spellchecked,
;; and says so once on the log with the fix (`bin/requirements.sh install').
;; It is never a silent no-op.
;;
;; TEXT THAT ARRIVES WHOLE is checked too.  flyspell checks the word a command
;; just left, so a paste, a history recall, a restored draft or a rollback's
;; refill would stay unchecked until point visited each word.  Every
;; insertion longer than one character is queued, and the queue is checked
;; on the next turn of the command loop (a zero-second timer), so a refill
;; that arrives in a process filter is checked at once rather than at the
;; next keystroke.
;;
;; THE CHECK NEVER HOLDS THE COMMAND LOOP.  flyspell's own region check talks
;; to hunspell a word at a time and redisplays after each: measured on the
;; live editor (2026-10-24), 1.2 s for a 362-character prompt and 2.7 s for
;; 905 characters, every keystroke after a rollback's refill waiting behind
;; it.  Instead the queued text goes to a hunspell process of its own
;; (`zettel-workspace--spell-run-hunspell', through `zettel-workspace--async-command'),
;; and its answer is applied when it comes: each word it names is
;; highlighted wherever it still stands in the span, as flyspell highlights
;; one.  A misspelling is a property of the word, not of where it stands, so
;; an edit made while hunspell works moves nothing the answer is applied to.
;; Being a process of its own, it never shares an exchange with flyspell's.
;;
;; A TYPED WORD TAKES THE SAME PATH.  flyspell's own check of a word sends it
;; to its long-lived hunspell and waits for the reply inside the command, so
;; every keystroke that ends a word held the command loop for the exchange.
;; And the wait is Emacs's, not hunspell's: measured on the live editor
;; (2026-12-04) hunspell answers in 10-40 us, yet Emacs saw the reply after
;; 17 ms at the median and 217 ms at worst over 300 exchanges, and in
;; production four waits in a row ran out a 100 ms bound with the host idle
;; (container-sidebar-overhaul, 2026-12-05).  So in a composer `flyspell-word'
;; never talks to hunspell (`zettel-workspace--spell-check-word-later'): flyspell
;; still decides which word, whether it is prose and whether it doubles the
;; one before it, and the word's span joins the queue above, whose answer
;; highlights it, or clears the highlight of a word it judged correct.  With
;; no wait there is nothing to time out.
;; CODE IS NOT PROSE.  A fenced block, an inline `code' span and a token that
;; reads as a path, a URL, an identifier or an address are skipped
;; (`zettel-workspace--spell-prose-at-p').
;;
;; Starting flyspell starts hunspell, and checking a region talks to it, so
;; so does the queued check's own hunspell; each goes through an
;; external-boundary wrapper registered in
;; `zettel-workspace--external-boundary-functions' (core.el), as does the PATH
;; lookup (`zettel-workspace--executable-find').

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function zettel-workspace--async-command "zettel-workspace-core" (label dir command callback &optional input))
(declare-function zettel-workspace--ws-of-composer "zettel-workspace-workspace" (buffer))
(declare-function zettel-workspace--executable-find "zettel-workspace-core" (program))
(declare-function flyspell-mode "flyspell" (&optional arg))
(declare-function flyspell-highlight-incorrect-region "flyspell" (beg end poss))
(declare-function flyspell-get-word "flyspell" (&optional following extra-otherchars))
(declare-function flyspell-overlay-p "flyspell" (overlay))
(declare-function ispell-kill-ispell "ispell" (&optional no-error clear))

(defvar flyspell-mode)
(defvar flyspell-mode-map)
(defvar flyspell-generic-check-word-predicate)
(defvar ispell-program-name)
(defvar ispell-local-dictionary)
(defvar ispell-local-dictionary-alist)
(defvar ispell-filter-continue)
(defvar flyspell-word-cache-start)
(defvar flyspell-word-cache-end)
(defvar flyspell-word-cache-word)
(defvar flyspell-word-cache-result)


(defcustom zettel-workspace-input-spellcheck t
  "Non-nil spellchecks the composer as you type.
Read when a composer is born, so a change applies to composers created
after it."
  :type 'boolean
  :group 'zettel-workspace)

(defconst zettel-workspace--spell-program "hunspell"
  "The spellchecker the composer runs (the manifest's `hunspell' entry).")

(defconst zettel-workspace--spell-requirement-id "spell-dictionary"
  "The id of the manifest entry that installs the composer's dictionary.")

(defconst zettel-workspace--spell-manifest
  (expand-file-name "requirements.json"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The Emacs layer's requirement manifest, which declares the dictionary.")

;;;; ---- The dictionary, as the manifest declares it ----------------------

(defun zettel-workspace--spell-cache-root ()
  "Return the cache dir `bin/requirements.sh' installs into.
The runner's `CACHE_ROOT': `$XDG_CACHE_HOME/zettel', with an unset or
empty `XDG_CACHE_HOME' meaning `~/.cache'."
  (let ((xdg (getenv "XDG_CACHE_HOME")))
    (expand-file-name "zettel"
                      (if (and xdg (not (string-empty-p xdg))) xdg "~/.cache"))))

(defun zettel-workspace--spell-manifest-entry (ws manifest)
  "Return the `spell-dictionary' entry of MANIFEST (a path) as a hash table.
The entry is part of this module, so its absence is a broken checkout and
is signalled, on WS's log."
  (let* ((root (with-temp-buffer
                 (insert-file-contents manifest)
                 (json-parse-buffer)))
         (entry (seq-find (lambda (e) (equal (gethash "id" e)
                                             zettel-workspace--spell-requirement-id))
                          (gethash "requirements" root))))
    (unless entry
      (zettel-workspace--fatal ws "elisp.spell.manifest ws={ws} manifest={manifest} outcome=no-entry id={id}"
                         :ws ws :manifest manifest :id zettel-workspace--spell-requirement-id))
    entry))

(defun zettel-workspace--spell-dictionary (ws &optional manifest)
  "Return the composer's dictionary as (:name NAME :dir DIR :files FILES).
Read from MANIFEST's `spell-dictionary' entry (the Emacs layer's own manifest
when nil): DIR is the cache dir it installs into, FILES the absolute path
of every file it installs, and NAME the hunspell dictionary name, the one
`.aff' file's name without its extension.  An entry that installs no
`.aff', more than one, or no `.dic' of the same name is not a hunspell
dictionary, which is a broken manifest and is signalled, on WS's log."
  (let* ((manifest (or manifest zettel-workspace--spell-manifest))
         (entry (zettel-workspace--spell-manifest-entry ws manifest))
         (dir (expand-file-name (gethash "dest" entry) (zettel-workspace--spell-cache-root)))
         (names (mapcar (lambda (f) (gethash "to" f)) (gethash "files" entry)))
         (affixes (seq-filter (lambda (n) (string-suffix-p ".aff" n)) names)))
    (unless (= (length affixes) 1)
      (zettel-workspace--fatal ws "elisp.spell.manifest ws={ws} manifest={manifest} outcome=not-one-affix id={id} affixes={affixes} files={files}"
                         :ws ws :manifest manifest :id zettel-workspace--spell-requirement-id :affixes (length affixes) :files (prin1-to-string names)))
    (let ((name (file-name-sans-extension (car affixes))))
      (unless (member (concat name ".dic") names)
        (zettel-workspace--fatal ws "elisp.spell.manifest ws={ws} manifest={manifest} outcome=no-dic id={id} name={name} files={files}"
                           :ws ws :manifest manifest :id zettel-workspace--spell-requirement-id :name name :files (prin1-to-string names)))
      (list :name name
            :dir dir
            :files (mapcar (lambda (n) (expand-file-name n dir)) names)))))

(defun zettel-workspace--spell-unmet (program dictionary)
  "Return what spellchecking lacks, as a list of strings; nil when nothing.
PROGRAM is hunspell's path (nil when it is not on PATH) and DICTIONARY the
plist `zettel-workspace--spell-dictionary' answers."
  (append (unless program
            (list (format "%s is not on PATH" zettel-workspace--spell-program)))
          (mapcar (lambda (file) (format "%s is absent" file))
                  (seq-remove #'file-exists-p (plist-get dictionary :files)))))

(defun zettel-workspace--spell-dictionary-entry (name)
  "Return the `ispell-local-dictionary-alist' entry for dictionary NAME.
Letters are what a word is made of, an apostrophe may sit inside one
\(\"don't\", \"it's\"), and the text is UTF-8.  No `-d' argument: ispell.el
adds `-d NAME' itself, and `DICPATH' tells hunspell where NAME lives."
  (list name "[[:alpha:]]" "[^[:alpha:]]" "['’]" t nil nil 'utf-8))

;;;; ---- What is prose ----------------------------------------------------

(defun zettel-workspace--spell-in-fence-p (pos)
  "Return non-nil when POS lies inside a fenced (```) code block.
A fence line itself counts as inside: its info string (```python) is a
language name, not prose."
  (save-excursion
    (goto-char pos)
    (let ((fences 0)
          (limit (line-end-position)))
      (goto-char (point-min))
      (while (and (<= (point) limit)
                  (re-search-forward "^[ \t]*```" limit t))
        (setq fences (1+ fences))
        (forward-line 1))
      (cl-oddp fences))))

(defun zettel-workspace--spell-in-inline-code-p (pos)
  "Return non-nil when POS lies inside an inline `code' span on its line."
  (save-excursion
    (goto-char pos)
    (cl-oddp (cl-count ?` (buffer-substring-no-properties (line-beginning-position) pos)))))

(defun zettel-workspace--spell-token-at (pos)
  "Return the whitespace-delimited token around POS."
  (save-excursion
    (goto-char pos)
    (let ((beg (progn (skip-chars-backward "^ \t\n") (point)))
          (end (progn (skip-chars-forward "^ \t\n") (point))))
      (buffer-substring-no-properties beg end))))

(defun zettel-workspace--spell-code-token-p (token)
  "Return non-nil when TOKEN reads as code rather than a word of prose.
A path, a URL or a slash command (`/'), a Windows path (`\\'), an
identifier (`_', `=', a dot inside it, or a lower-to-upper camelCase
step), or an address (`@')."
  (let ((case-fold-search nil))
    (string-match-p "[/\\\\_=@]\\|[[:alnum:]]\\.[[:alnum:]]\\|[[:lower:]][[:upper:]]" token)))

(defun zettel-workspace--spell-prose-at-p (pos)
  "Return non-nil when the word at POS is prose, which is spellchecked."
  (not (or (zettel-workspace--spell-in-fence-p pos)
           (zettel-workspace--spell-in-inline-code-p pos)
           (zettel-workspace--spell-code-token-p (zettel-workspace--spell-token-at pos)))))

(defun zettel-workspace--spell-check-word-p ()
  "The composer's `flyspell-generic-check-word-predicate'.
Non-nil when the word flyspell is about to check is prose."
  (let ((word (flyspell-get-word)))
    (and word (zettel-workspace--spell-prose-at-p (nth 1 word)))))

;;;; ---- Keys -------------------------------------------------------------

(defconst zettel-workspace--spell-released-keys '("C-M-i" "C-;")
  "flyspell keys the composer leaves to what they already do.
`C-M-i' is the composer's `completion-at-point' (slash commands), and `C-;'
is Doom's `embark-act'.  flyspell's other keys stay: `C-.' and `C-,'
correct and find a misspelling, and evil's `z=', `]s' and `[s' work too.")

(defun zettel-workspace--spell-keymap ()
  "Return flyspell's keymap without `zettel-workspace--spell-released-keys'.
A copy rather than a child: a key removed from a child still falls through
to its parent, while one removed from a copy falls through to the maps
below flyspell, where it was bound before."
  (let ((map (copy-keymap flyspell-mode-map)))
    (dolist (key zettel-workspace--spell-released-keys)
      (keymap-unset map key t))
    map))

;;;; ---- Text that arrives whole --------------------------------------------

(defun zettel-workspace--spell-ws ()
  "The workspace the current composer spellchecks for, named on its log records.
Asked each time, never captured at enable: a captured name goes stale when
the workspace is renamed (`zettel-workspace--ws-of-composer').  Nil, which
routes a
record to the global sink, when no live workspace owns the composer."
  (zettel-workspace--ws-of-composer (current-buffer)))

(defvar-local zettel-workspace--spell-composer nil
  "Non-nil in a composer `zettel-workspace-spell-enable' spellchecks.
flyspell's word checks there go to the queue, never to its own hunspell.")

(defvar-local zettel-workspace--spell-pending nil
  "(BEG . END) markers spanning insertions not yet checked, or nil.")

(defvar zettel-workspace--spell-pending-buffers nil
  "Composers holding queued insertions, checked on the next loop turn.")

(defvar zettel-workspace--spell-check-timer nil
  "The zero-second timer that checks the queue, or nil when none is armed.")

(defun zettel-workspace--spell-on-change (beg end _length)
  "Queue BEG..END for checking when more than one character was inserted.
The composer's `after-change-functions' entry.  A typed character is
flyspell's own to check; anything longer arrived whole.  Intentionally
unlogged: it runs on every keystroke."
  (when (> (- end beg) 1)
    (zettel-workspace--spell-queue beg end)))

(defun zettel-workspace--spell-queue (beg end)
  "Queue BEG..END of the current composer for the next loop turn's check.
The span widens the composer's queued one, so a composer holds one span;
the composer joins the queue's buffers; and the queue's zero-second timer
is armed unless it already is.  Intentionally unlogged: it runs on every
keystroke."
  (if zettel-workspace--spell-pending
      (progn
        (when (< beg (car zettel-workspace--spell-pending))
          (set-marker (car zettel-workspace--spell-pending) beg))
        (when (> end (cdr zettel-workspace--spell-pending))
          (set-marker (cdr zettel-workspace--spell-pending) end)))
    (setq zettel-workspace--spell-pending (cons (copy-marker beg) (copy-marker end t))))
  (cl-pushnew (current-buffer) zettel-workspace--spell-pending-buffers)
  (unless zettel-workspace--spell-check-timer
    (setq zettel-workspace--spell-check-timer
          (run-at-time 0 nil #'zettel-workspace--spell-check-pending-buffers))))

(defun zettel-workspace--spell-check-pending-buffers ()
  "Check every composer's queued insertions, oldest queued first.
The queue's timer; it disarms itself, so the next insertion arms another."
  (let ((buffers (reverse zettel-workspace--spell-pending-buffers)))
    (setq zettel-workspace--spell-pending-buffers nil
          zettel-workspace--spell-check-timer nil)
    (mapc #'zettel-workspace--spell-check-pending buffers)))

(defun zettel-workspace--spell-check-pending (buffer)
  "Send BUFFER's queued insertions to hunspell, then forget the queue.
A BUFFER killed, or no longer spellchecked, before the check ran has
nothing left to check.  The span's markers live on until the answer is
applied (`zettel-workspace--spell-apply')."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let* ((pending zettel-workspace--spell-pending))
        (setq zettel-workspace--spell-pending nil)
        (if (not flyspell-mode)
            (zettel-workspace--spell-release pending)
          (let ((ws (zettel-workspace--spell-ws))
                (text (buffer-substring-no-properties (car pending) (cdr pending))))
            (zettel-workspace--spell-run-hunspell
             (zettel-workspace--spell-hunspell-input text)
             (lambda (ok output)
               (zettel-workspace--spell-answered ws buffer pending text ok output)))))))))

(defun zettel-workspace--spell-release (span)
  "Point SPAN's two markers nowhere."
  (set-marker (car span) nil)
  (set-marker (cdr span) nil))

(defun zettel-workspace--spell-hunspell-input (text)
  "Return hunspell's `-a' input checking TEXT.
`!' asks for terse answers (nothing for a correct word), and every line of
TEXT is sent behind `^', so a line hunspell would read as a command (one
starting `*', `@', `#' and the like) is checked as words."
  (concat "!\n"
          (mapconcat (lambda (line) (concat "^" line "\n"))
                     (split-string text "\n") "")))

(defun zettel-workspace--spell-misspelled-words (output)
  "Return the words hunspell's `-a' OUTPUT names as misspelled, once each.
A word with suggestions answers `& WORD ...', one without `# WORD ...',
and a guess `? WORD ...'; every other line (the version banner, a blank
line closing each input line) names none."
  (let ((words nil))
    (dolist (line (split-string output "\n"))
      (when (string-match "\\`[&#?] \\([^ ]+\\)" line)
        (cl-pushnew (match-string 1 line) words :test #'equal)))
    (nreverse words)))

(defun zettel-workspace--spell-answered (ws buffer span text ok output)
  "Apply hunspell's OUTPUT for BUFFER's SPAN, the check of TEXT queued for WS.
OK nil is a hunspell that failed: recorded at WARN with what it said, and
nothing is highlighted.  A BUFFER killed, or no longer spellchecked, while
hunspell worked takes nothing."
  (unwind-protect
      (cond
       ((not ok)
        (zettel-workspace--warn ws "elisp.spell.check-failed ws={ws} buffer={buffer} span-length={span_length} output={output}"
                          :ws ws :buffer (buffer-name buffer)
                          :span_length (- (or (marker-position (cdr span)) 0) (or (marker-position (car span)) 0))
                          :output (prin1-to-string (string-trim output))))
       ((buffer-live-p buffer)
        (with-current-buffer buffer
          (when flyspell-mode
            (zettel-workspace--spell-apply (car span) (cdr span) text
                                     (zettel-workspace--spell-misspelled-words output))))))
    (zettel-workspace--spell-release span)))

(defun zettel-workspace--spell-apply (beg end text words)
  "Apply to BEG..END the answer to the check of TEXT, naming WORDS.
WORDS are the ones it names misspelled.  First a misspelling's highlight
inside BEG..END is cleared where the word now standing there was checked
in TEXT and is not one of WORDS (`zettel-workspace--spell-unmark-correct').
Then each of WORDS is highlighted wherever it stands as a prose word in
BEG..END.  A match counts only where
flyspell reads the same whole word starting there (`flyspell-get-word'),
so a misspelling inside a longer word is not one, and only where it is
prose (`zettel-workspace--spell-prose-at-p'), so code stays unmarked as the
as-you-type check leaves it.  Both judge a word by its text, never by
when it was checked, so answers applied in any order agree."
  (zettel-workspace--spell-unmark-correct beg end text words)
  (save-excursion
    (let ((case-fold-search nil))
      (dolist (word words)
        (goto-char beg)
        (while (search-forward word end t)
          (let ((wbeg (match-beginning 0))
                (wend (match-end 0)))
            (save-excursion
              (goto-char wbeg)
              (let ((at (flyspell-get-word)))
                (when (and at (equal (car at) word) (= (nth 1 at) wbeg)
                           (zettel-workspace--spell-prose-at-p wbeg))
                  (flyspell-highlight-incorrect-region wbeg wend nil))))))))))

(defun zettel-workspace--spell-marks (overlays face)
  "Return the flyspell marks among OVERLAYS drawn in FACE."
  (seq-filter (lambda (overlay)
                (and (flyspell-overlay-p overlay)
                     (eq (overlay-get overlay 'face) face)))
              overlays))

(defun zettel-workspace--spell-checked-p (word text)
  "Return non-nil when WORD stands in TEXT as a whole word."
  (string-match-p (concat "\\(?:\\`\\|[^[:alpha:]]\\)" (regexp-quote word)
                          "\\(?:\\'\\|[^[:alpha:]]\\)")
                  text))

(defun zettel-workspace--spell-unmark-correct (beg end text words)
  "Clear each misspelling's mark in BEG..END on a word TEXT held correct.
The word is the one flyspell reads at the highlight's start now, so a word
corrected since it was marked loses its mark.  A doubled word's highlight
is flyspell's own (`zettel-workspace--spell-check-word-later'), so it stays."
  (save-excursion
    (dolist (overlay (zettel-workspace--spell-marks (overlays-in beg end) 'flyspell-incorrect))
      (when (and (>= (overlay-start overlay) beg)
                 (<= (overlay-end overlay) end))
        (goto-char (overlay-start overlay))
        (let ((at (flyspell-get-word)))
          (when (and at
                     (not (member (car at) words))
                     (zettel-workspace--spell-checked-p (car at) text))
            (delete-overlay overlay)))))))

;;;; ---- flyspell's exchange with hunspell -----------------------------------

;; FLYSPELL'S WAIT FOR HUNSPELL COULD BE RE-ENTERED, AND THEN IT NEVER ENDED
;; (the main editor froze, 2026-11-10).  `flyspell-word' sends a word and loops
;; on `accept-process-output' with no timeout until the shared `ispell-filter'
;; ends in hunspell's blank line, from `post-command-hook', where C-g does not
;; break it.  That wait runs timers and every other process's output, and one
;; of them turning flyspell on in another buffer (a composer a daemon push
;; creates) runs `ispell-init-process': a different dictionary kills hunspell
;; and starts a new one, and the waiting loop then waits on a process that was
;; never sent the word, forever (reproduced in batch with a timer that turns
;; flyspell on in a buffer with the default dictionary).  With hunspell killed
;; the same loop spun on the dead process instead.
;;
;; SO THE EXCHANGE IS ATOMIC, AND BOUNDED.  Inside `flyspell-word' each wait on
;; `ispell-process' accepts output from that process only and runs no timer
;; (an integer JUST-THIS-ONE), so nothing can re-enter the exchange; and it is
;; bounded by `zettel-workspace--spell-reply-bound'.  A wait that trips, or a spell
;; process that is not running, is a failure: the word and the process are
;; named on the log at ERROR and in the echo area, and the word is left
;; unchecked for the next command to check again.
;;
;; A SLOW REPLY IS NOT A DEAD PROCESS.  Only a spell process that is not
;; running is reset.  Resetting one that is merely slow answered a slow host
;; with a cold process, whose first exchange tripped the same bound a second
;; later (2026-11-25, "shouldnt" on two pids a second apart).  So a tripped
;; wait keeps the process, which still owes the abandoned word's reply, and
;; that reply is drained by a wrapper on the process's own filter
;; (`zettel-workspace--spell-owe-reply'): every byte hunspell writes passes through
;; it, in the order hunspell wrote it, so an owed reply can never reach a
;; later exchange, whenever it arrives.

(defconst zettel-workspace--spell-reply-bound 0.5
  "Seconds one flyspell exchange may wait for hunspell's reply.
Measured 2026-12-04 in the live editor (Emacs 30.2) over 300 exchanges
with its long-lived hunspell: p50 17 ms, p99 25 ms, worst 217 ms, while
hunspell itself answers in 10-40 us, so the time is Emacs's reading of
the reply.  About two and a half times the worst.  The 2026-11-10
measurement (worst 35 ms) missed that tail, and production overran the
100 ms bound it chose.  A composer never waits on hunspell at all
\(`zettel-workspace--spell-check-word-later').")

(defvar zettel-workspace--spell-exchange-word nil
  "The word `flyspell-word' is checking, while its exchange is in flight.")

(defvar zettel-workspace--spell-later-word nil
  "The word a composer's `flyspell-word' queues, while it runs.
It never waits on hunspell (`zettel-workspace--spell-check-word-later'), so a
wait while this is set is a broken invariant.")

(define-error 'zettel-workspace-spell-no-reply "hunspell did not answer flyspell")
(define-error 'zettel-workspace-spell-not-running "the spell process is not running")

(defun zettel-workspace--spell-bounded-accept (accept &optional process seconds millisec just-this-one)
  "Around ACCEPT (`accept-process-output'): bound flyspell's wait on hunspell.
Only a wait on `ispell-process' with no timeout, from inside `flyspell-word',
is changed: it takes output from that process alone, runs no timer, and
gives up after `zettel-workspace--spell-reply-bound', signalling
`zettel-workspace-spell-no-reply' (`zettel-workspace-spell-not-running', without
waiting, when the process is not running).  Every other call passes
through untouched.  Such a wait while a composer's word is being queued
\(`zettel-workspace--spell-later-word') breaks that path's invariant, and is
fatal."
  (when (and zettel-workspace--spell-later-word
             process (eq process (bound-and-true-p ispell-process))
             (null seconds) (null millisec))
    (let ((ws (zettel-workspace--spell-ws)))
      (zettel-workspace--fatal ws "elisp.spell.later-waited ws={ws} buffer={buffer} word={word} outcome=invariant-broken"
                         :ws ws :buffer (buffer-name)
                         :word (prin1-to-string zettel-workspace--spell-later-word))))
  (if (not (and zettel-workspace--spell-exchange-word
                process (eq process (bound-and-true-p ispell-process))
                (null seconds) (null millisec)))
      (funcall accept process seconds millisec just-this-one)
    (unless (process-live-p process)
      (signal 'zettel-workspace-spell-not-running (list "the spell process is not running")))
    (or (funcall accept process zettel-workspace--spell-reply-bound nil 0)
        (signal 'zettel-workspace-spell-no-reply
                (list (format "no reply within %.0f ms" (* 1000 zettel-workspace--spell-reply-bound)))))))

(defun zettel-workspace--spell-word-of-point ()
  "Return the word flyspell is about to check at point, or \='unknown.
`flyspell-get-word' moves point to the word's start, so it runs inside
`save-excursion': this runs before every flyspell check, and a moved point
put each typed space before the word it followed."
  (save-excursion
    (or (car-safe (flyspell-get-word)) 'unknown)))

(defun zettel-workspace--spell-owed-replies (process)
  "Return how many abandoned replies PROCESS still owes; 0 when none."
  (let ((drain (process-get process 'zettel-workspace--spell-drain)))
    (if drain (car drain) 0)))

(defun zettel-workspace--spell-drain-output (process output)
  "Take PROCESS's owed replies out of OUTPUT; return what follows them.
The drain on PROCESS is (OWED AT-LINE-START WS PID): every reply ends with an
empty line, and a reply's first line never is one, so each newline that
starts a line ends one owed reply.  Answers nil while replies are still
owed, else the rest of OUTPUT, the drain then cleared."
  (let* ((drain (process-get process 'zettel-workspace--spell-drain))
         (owed (nth 0 drain))
         (at-line-start (nth 1 drain))
         (pos 0)
         (len (length output)))
    (while (and (> owed 0) (< pos len))
      (let ((newline (eq (aref output pos) ?\n)))
        (when (and newline at-line-start)
          (setq owed (1- owed)))
        (setq at-line-start newline
              pos (1+ pos))))
    (if (> owed 0)
        (progn (setf (nth 0 drain) owed (nth 1 drain) at-line-start) nil)
      (process-put process 'zettel-workspace--spell-drain nil)
      (zettel-workspace--log (nth 2 drain)
                       "elisp.spell.drained ws={ws} process={process} pid={pid} outcome=drained"
                       :ws (nth 2 drain) :process (prin1-to-string (process-name process))
                       :pid (nth 3 drain))
      (substring output pos))))

(defun zettel-workspace--spell-drain-filter (filter process output)
  "Around FILTER (PROCESS's own): hand it only what follows the owed replies."
  (if (null (process-get process 'zettel-workspace--spell-drain))
      (funcall filter process output)
    (let ((rest (zettel-workspace--spell-drain-output process output)))
      (when (and rest (not (string-empty-p rest)))
        (funcall filter process rest)))))

(defun zettel-workspace--spell-owe-reply (process ws at-line-start)
  "Record that PROCESS owes one more abandoned reply, for WS; return the count.
AT-LINE-START says whether the abandoned exchange's output ended a line,
which it did when nothing of the reply had come.  The drain wraps
PROCESS's filter once, and lives and dies with PROCESS."
  (let ((drain (process-get process 'zettel-workspace--spell-drain)))
    (if drain
        (setf (nth 0 drain) (1+ (nth 0 drain)))
      (process-put process 'zettel-workspace--spell-drain
                   (list 1 at-line-start ws (process-id process)))
      (unless (advice-function-member-p #'zettel-workspace--spell-drain-filter
                                        (process-filter process))
        (add-function :around (process-filter process) #'zettel-workspace--spell-drain-filter)))
    (zettel-workspace--spell-owed-replies process)))

(defun zettel-workspace--spell-check-word-later (flyspell-word args)
  "Check the word FLYSPELL-WORD would, with ARGS, through the queue instead.
flyspell's cache is primed with the word and a marker result, so
FLYSPELL-WORD decides everything but the spelling (no word, not prose, a
doubled word, each handled as flyspell does) and answers the marker
rather than asking hunspell.  The word then loses a doubled-word mark it
no longer earns, and its span is queued (`zettel-workspace--spell-queue'), whose
answer marks or clears it.  Answers t for a queued word, else
FLYSPELL-WORD's own answer.  It never waits on hunspell: a wait inside it
is fatal (`zettel-workspace--spell-bounded-accept')."
  (let ((at (save-excursion (flyspell-get-word (car args)))))
    (when at
      (setq flyspell-word-cache-start (nth 1 at)
            flyspell-word-cache-end (nth 2 at)
            flyspell-word-cache-word (car at)
            flyspell-word-cache-result 'zettel-workspace--spell-later))
    (let ((answer (let ((zettel-workspace--spell-later-word (or (car at) 'unknown)))
                    (apply flyspell-word args))))
      (if (not (eq answer 'zettel-workspace--spell-later))
          answer
        (setq flyspell-word-cache-result t)
        (mapc #'delete-overlay
              (zettel-workspace--spell-marks (overlays-at (nth 1 at)) 'flyspell-duplicate))
        (zettel-workspace--spell-queue (nth 1 at) (nth 2 at))
        t))))

(defun zettel-workspace--spell-guarded-word (flyspell-word &rest args)
  "Around FLYSPELL-WORD: queue a composer's check, guard any other.
In a composer (`zettel-workspace--spell-composer') a word to check goes to the
queue (`zettel-workspace--spell-check-word-later'); one flyspell already knows
is
misspelled needs no exchange, so FLYSPELL-WORD marks it itself.  Elsewhere
the exchange runs atomically and survives no reply: a tripped wait is
recorded at ERROR naming the word and the process, said in the echo area,
and the process is kept: it owes the word's reply, which
`zettel-workspace--spell-owe-reply' drains.  A process that is not running is
reset, so the next check starts on a fresh one.  Either way the word itself
is left unchecked."
  (if (and zettel-workspace--spell-composer (not (nth 1 args)))
      (zettel-workspace--spell-check-word-later flyspell-word args)
    (zettel-workspace--spell-exchange flyspell-word args)))

(defun zettel-workspace--spell-exchange (flyspell-word args)
  "Run FLYSPELL-WORD with ARGS, its exchange with hunspell bounded.
See `zettel-workspace--spell-guarded-word'."
  (let ((zettel-workspace--spell-exchange-word (zettel-workspace--spell-word-of-point)))
    (condition-case err
        (apply flyspell-word args)
      (zettel-workspace-spell-no-reply
       (let* ((process (bound-and-true-p ispell-process))
              (word zettel-workspace--spell-exchange-word)
              (ws (zettel-workspace--spell-ws))
              (owed (zettel-workspace--spell-owe-reply
                     process ws (not (bound-and-true-p ispell-filter-continue)))))
         (zettel-workspace--error ws
                            "elisp.spell.no-reply ws={ws} buffer={buffer} word={word} process={process} pid={pid} cause={cause} owed={owed} outcome=kept"
                            :ws ws :buffer (buffer-name) :word (prin1-to-string word)
                            :process (prin1-to-string (process-name process))
                            :pid (process-id process) :cause (cadr err) :owed owed)
         (message "Spellcheck: %s did not answer for %S (%s); the word was left unchecked"
                  (process-name process) word (cadr err))
         nil))
      (zettel-workspace-spell-not-running
       (let ((process (bound-and-true-p ispell-process))
             (word zettel-workspace--spell-exchange-word)
             (ws (zettel-workspace--spell-ws)))
         (zettel-workspace--error ws
                            "elisp.spell.no-reply ws={ws} buffer={buffer} word={word} process={process} pid={pid} cause={cause} outcome=reset"
                            :ws ws :buffer (buffer-name) :word (prin1-to-string word)
                            :process (prin1-to-string (and process (process-name process)))
                            :pid (and process (process-id process)) :cause (cadr err))
         (message "Spellcheck: %s did not answer for %S (%s); the spell process was reset"
                  (or (and process (process-name process)) "hunspell") word (cadr err))
         (ispell-kill-ispell t)
         nil)))))

(advice-add 'accept-process-output :around #'zettel-workspace--spell-bounded-accept)
(with-eval-after-load 'flyspell
  (advice-add 'flyspell-word :around #'zettel-workspace--spell-guarded-word))

;;;; ---- External boundary --------------------------------------------------

(defun zettel-workspace--spell-flyspell-on ()
  "Turn `flyspell-mode' on in the current buffer, which starts hunspell.
Registered in `zettel-workspace--external-boundary-functions' (core.el)."
  (flyspell-mode 1)) ;; ALLOW-EXTERNAL-BOUNDARY

(defun zettel-workspace--spell-run-hunspell (input callback)
  "Run hunspell over INPUT with the composer's dictionary, then CALLBACK.
The current buffer's dictionary, the program `ispell-program-name' names
and the `DICPATH' `zettel-workspace--spell-configure-ispell' set; CALLBACK is
`zettel-workspace--async-command''s.  Registered in
`zettel-workspace--external-boundary-functions' (core.el)."
  (zettel-workspace--async-command
   "spell" temporary-file-directory
   (list ispell-program-name "-a" "-i" "utf-8" "-d" ispell-local-dictionary)
   callback input))

;;;; ---- Turning it on --------------------------------------------------------

(defun zettel-workspace--spell-configure-ispell (ws program name dir)
  "Point Emacs's spellchecker at PROGRAM and dictionary NAME in DIR, for WS.
Global, because ispell.el reads all three from inside temporary buffers
\(see the commentary).  `ispell-program-name' becomes PROGRAM, recorded
when it changes; DIR leads hunspell's `DICPATH'; NAME is registered in
`ispell-local-dictionary-alist'; and `DICTIONARY' names NAME unless you
set your own, so ispell.el's discovery, which asks hunspell for its
default dictionary, finds one.  Idempotent."
  (unless (equal ispell-program-name program)
    (zettel-workspace--info ws "elisp.spell.configure ws={ws} program-from={program_from} program-to={program_to}"
                      :ws ws :program_from ispell-program-name :program_to program)
    (setq ispell-program-name program))
  (let ((paths (split-string (or (getenv "DICPATH") "") ":" t)))
    (unless (equal (car paths) dir)
      (setenv "DICPATH" (string-join (cons dir (delete dir paths)) ":"))))
  (unless (getenv "DICTIONARY")
    (setenv "DICTIONARY" name))
  (unless (assoc name ispell-local-dictionary-alist)
    (push (zettel-workspace--spell-dictionary-entry name) ispell-local-dictionary-alist)))

(defun zettel-workspace-spell-enable (ws)
  "Spellcheck WS's composer, the current buffer, when it can be.
Off when `zettel-workspace-input-spellcheck' is nil.  With hunspell or the
manifest's dictionary missing, the composer is not spellchecked and the
log says what is missing and how to install it, once per Emacs."
  (require 'flyspell)
  (if (not zettel-workspace-input-spellcheck)
      (zettel-workspace--log ws "elisp.spell.enable ws={ws} outcome=off reason=zettel-workspace-input-spellcheck-nil" :ws ws)
    (let* ((dictionary (zettel-workspace--spell-dictionary ws))
           (program (zettel-workspace--executable-find zettel-workspace--spell-program))
           (unmet (zettel-workspace--spell-unmet program dictionary)))
      (if unmet
          (zettel-workspace--warn-once
           ws (format "spell-unmet:%S" unmet)
           "elisp.spell.enable ws={ws} outcome=unavailable unmet={unmet} fix={fix}"
           :ws ws :unmet (prin1-to-string unmet) :fix "run bin/requirements.sh install (or /zettel-install)")
        (let ((name (plist-get dictionary :name))
              (dir (plist-get dictionary :dir)))
          (zettel-workspace--spell-configure-ispell ws program name dir)
          (setq-local ispell-local-dictionary name)
          (setq-local flyspell-generic-check-word-predicate #'zettel-workspace--spell-check-word-p)
          (setq-local zettel-workspace--spell-composer t)
          (setq-local minor-mode-overriding-map-alist
                      (cons (cons 'flyspell-mode (zettel-workspace--spell-keymap))
                            minor-mode-overriding-map-alist))
          (add-hook 'after-change-functions #'zettel-workspace--spell-on-change nil t)
          (zettel-workspace--spell-flyspell-on)
          (zettel-workspace--log ws "elisp.spell.enable ws={ws} outcome=on program={program} dictionary={dictionary} dir={dir}"
                           :ws ws :program program :dictionary name :dir dir))))))

(provide 'zettel-workspace-spell)

;;; spell.el ends here
