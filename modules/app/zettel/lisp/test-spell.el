;;; test-spell.el --- ERT tests for spell.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   bin/background.sh emacs -batch -Q -l ert -l lisp/test-spell.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; Nothing here starts hunspell.  The three boundaries spell.el crosses
;; (`zettel-workspace--executable-find', `zettel-workspace--spell-flyspell-on' and
;; `zettel-workspace--spell-run-hunspell') are stubbed per case, and the
;; dictionary's files live in a temporary cache dir the case names through
;; `XDG_CACHE_HOME'.  The harness turns `zettel-workspace-input-spellcheck' off for
;; every suite, so each case here that turns a composer on binds it back.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(require 'flyspell)

(defvar ispell-current-dictionary)

;;;; ---- Fixtures ----

(defvar zettel-workspace-test-spell--logged nil
  "Records the stubbed logging ladder saw, oldest first, as (LEVEL . ARGS).")

(defun zettel-workspace-test-spell--note (level lead args)
  "Record an emitter's ARGS at LEVEL; answer the record's rendered message.
ARGS is (LEAD-ARGS... SITE VALUES...), LEAD the count of the rung's own
arguments before the site (the workspace, and a fingerprint for warn-once).
The record is (LEAD-ARGS... MESSAGE VALUES...): the site's message rendered
from its values, which follow it as they were passed."
  (let* ((site (nth lead args))
         (values (nthcdr (1+ lead) args))
         (message (zettel-workspace-log-site-render site values)))
    (push (cons level (append (seq-take args lead) (list message) values))
          zettel-workspace-test-spell--logged)
    message))

(defmacro zettel-workspace-test-spell--with-logging (&rest body)
  "Run BODY with the logging ladder recording into
`zettel-workspace-test-spell--logged'.
Each record is `zettel-workspace-test-spell--note''s.  `zettel-workspace--fatal'
records
and then signals, as the real one does."
  (declare (indent 0))
  `(let ((zettel-workspace-test-spell--logged nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                (lambda (&rest args) (zettel-workspace-test-spell--note 'log 1 args)))
               ((symbol-function 'zettel-workspace--emit-warn-once)
                (lambda (&rest args) (zettel-workspace-test-spell--note 'warn-once 2 args) t))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (&rest args) (zettel-workspace-test-spell--note 'error 1 args)))
               ((symbol-function 'zettel-workspace--emit-fatal)
                (lambda (&rest args)
                  (error "fatal: %s" (zettel-workspace-test-spell--note 'fatal 1 args)))))
       ,@body)))

(defun zettel-workspace-test-spell--records (level)
  "Return the recorded calls at LEVEL, oldest first, each as its ARGS."
  (mapcar #'cdr (seq-filter (lambda (r) (eq (car r) level))
                            (reverse zettel-workspace-test-spell--logged))))

(defmacro zettel-workspace-test-spell--with-cache (var &rest body)
  "Run BODY with a fresh `XDG_CACHE_HOME' bound to VAR, removed afterwards."
  (declare (indent 1))
  `(zettel-workspace-test--with-temp-dir ,var "zettel-workspace-test-spell-cache-"
     (let ((process-environment (cons (concat "XDG_CACHE_HOME=" ,var) process-environment)))
       ,@body)))

(defun zettel-workspace-test-spell--manifest (files)
  "Write a manifest whose `spell-dictionary' entry installs FILES; return its path.
FILES is a list of installed names (the entries' `to')."
  (let ((path (make-temp-file "zettel-workspace-test-spell-manifest-" nil ".json")))
    (with-temp-file path
      (insert (json-serialize
               `((requirements
                  . [((id . "other") (kind . "program"))
                     ((id . "spell-dictionary") (kind . "download") (dest . "dicts")
                      (files . ,(vconcat (mapcar (lambda (f) `((from . "x") (to . ,f) (sha256 . "0")))
                                                 files))))])))))
    path))

(defun zettel-workspace-test-spell--install (cache)
  "Create the real manifest's dictionary files under CACHE; return its dir."
  (let ((dir (expand-file-name "zettel/dictionaries" cache)))
    (make-directory dir t)
    (dolist (ext '(".aff" ".dic"))
      (with-temp-file (expand-file-name (concat "en_US-scowl80" ext) dir) (insert "x")))
    dir))

;;;; ---- Tests: the cache root ----

(ert-deftest zettel-workspace-test-spell-cache-root-follows-xdg-cache-home ()
  "A set XDG_CACHE_HOME holds the cache, as the runner's CACHE_ROOT does."
  (let ((process-environment (cons "XDG_CACHE_HOME=/tmp/xdg" process-environment)))
    (should (equal (zettel-workspace--spell-cache-root) "/tmp/xdg/zettel"))))

(ert-deftest zettel-workspace-test-spell-cache-root-defaults-to-dot-cache ()
  "An unset XDG_CACHE_HOME means ~/.cache."
  (let ((process-environment (cons "XDG_CACHE_HOME" process-environment)))
    (should (equal (zettel-workspace--spell-cache-root) (expand-file-name "~/.cache/zettel")))))

(ert-deftest zettel-workspace-test-spell-cache-root-treats-empty-xdg-as-unset ()
  "An empty XDG_CACHE_HOME means ~/.cache, as the runner's ${VAR:-default} does."
  (let ((process-environment (cons "XDG_CACHE_HOME=" process-environment)))
    (should (equal (zettel-workspace--spell-cache-root) (expand-file-name "~/.cache/zettel")))))

;;;; ---- Tests: the dictionary, as the manifest declares it ----

(ert-deftest zettel-workspace-test-spell-dictionary-reads-the-real-manifest ()
  "The Emacs layer's own manifest names the dictionary the runner installs."
  (zettel-workspace-test-spell--with-cache cache
    (let ((dictionary (zettel-workspace--spell-dictionary "ws")))
      (should (equal (plist-get dictionary :name) "en_US-scowl80"))
      (should (equal (plist-get dictionary :dir)
                     (expand-file-name "zettel/dictionaries" cache)))
      (should (equal (sort (mapcar #'file-name-nondirectory (plist-get dictionary :files)) #'string<)
                     '("en_US-scowl80.aff" "en_US-scowl80.dic"))))))

(ert-deftest zettel-workspace-test-spell-dictionary-without-an-entry-is-fatal ()
  "A manifest with no spell-dictionary entry is a broken checkout, signalled and
logged."
  (let ((manifest (make-temp-file "zettel-workspace-test-spell-manifest-" nil ".json"
                                  "{\"requirements\": [{\"id\": \"other\"}]}")))
    (unwind-protect
        (zettel-workspace-test-spell--with-logging
          (should-error (zettel-workspace--spell-dictionary "ws" manifest))
          (let ((fatal (car (zettel-workspace-test-spell--records 'fatal))))
            (should (equal (car fatal) "ws"))
            (should (string-match-p "outcome=no-entry" (nth 1 fatal)))
            (should (member manifest fatal))))
      (delete-file manifest))))

(ert-deftest zettel-workspace-test-spell-dictionary-with-two-affix-files-is-fatal ()
  "An entry installing two .aff files is not one hunspell dictionary."
  (let ((manifest (zettel-workspace-test-spell--manifest '("a.aff" "a.dic" "b.aff"))))
    (unwind-protect
        (zettel-workspace-test-spell--with-logging
          (should-error (zettel-workspace--spell-dictionary "ws" manifest))
          (let ((fatal (car (zettel-workspace-test-spell--records 'fatal))))
            (should (string-match-p "outcome=not-one-affix" (nth 1 fatal)))
            (should (member 2 fatal))))
      (delete-file manifest))))

(ert-deftest zettel-workspace-test-spell-dictionary-without-a-matching-dic-is-fatal ()
  "An entry whose .aff has no .dic of the same name is not a hunspell dictionary."
  (let ((manifest (zettel-workspace-test-spell--manifest '("a.aff" "b.dic"))))
    (unwind-protect
        (zettel-workspace-test-spell--with-logging
          (should-error (zettel-workspace--spell-dictionary "ws" manifest))
          (let ((fatal (car (zettel-workspace-test-spell--records 'fatal))))
            (should (string-match-p "outcome=no-dic" (nth 1 fatal)))
            (should (member "a" fatal))))
      (delete-file manifest))))

(ert-deftest zettel-workspace-test-spell-unmet-names-a-missing-program ()
  "No hunspell on PATH is unmet."
  (should (equal (zettel-workspace--spell-unmet nil '(:files nil))
                 '("hunspell is not on PATH"))))

(ert-deftest zettel-workspace-test-spell-unmet-names-each-absent-file ()
  "Every dictionary file not on disk is unmet, by path."
  (zettel-workspace-test-spell--with-cache cache
    (let ((present (expand-file-name "here.aff" cache))
          (absent (expand-file-name "gone.dic" cache)))
      (with-temp-file present (insert "x"))
      (should (equal (zettel-workspace--spell-unmet "/bin/hunspell" (list :files (list present absent)))
                     (list (format "%s is absent" absent)))))))

(ert-deftest zettel-workspace-test-spell-unmet-is-nil-when-everything-is-there ()
  "With the program and every file present nothing is unmet."
  (zettel-workspace-test-spell--with-cache cache
    (let ((present (expand-file-name "here.aff" cache)))
      (with-temp-file present (insert "x"))
      (should (null (zettel-workspace--spell-unmet "/bin/hunspell" (list :files (list present))))))))

;;;; ---- Tests: what is prose ----

(defun zettel-workspace-test-spell--prose-p (text)
  "Return whether the word marked by | in TEXT is prose."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (zettel-workspace--spell-prose-at-p (point))))

(ert-deftest zettel-workspace-test-spell-prose-a-plain-word ()
  "A word of a sentence is prose."
  (should (zettel-workspace-test-spell--prose-p "please re|cieve this")))

(ert-deftest zettel-workspace-test-spell-prose-a-sentence-final-word ()
  "A word ending its sentence is prose: a trailing dot is punctuation."
  (should (zettel-workspace-test-spell--prose-p "this is the en|d.")))

(ert-deftest zettel-workspace-test-spell-prose-a-contraction ()
  "A word with an apostrophe inside it is prose."
  (should (zettel-workspace-test-spell--prose-p "it does|n't work")))

(ert-deftest zettel-workspace-test-spell-prose-not-inside-a-fence ()
  "A word inside a fenced block is code."
  (should-not (zettel-workspace-test-spell--prose-p "look:\n```\nde|fun foo\n```\n")))

(ert-deftest zettel-workspace-test-spell-prose-not-a-fence-info-string ()
  "A fence's language name is not prose."
  (should-not (zettel-workspace-test-spell--prose-p "```pyth|on\nx = 1\n```\n")))

(ert-deftest zettel-workspace-test-spell-prose-after-a-closed-fence ()
  "Prose resumes once the fence closes."
  (should (zettel-workspace-test-spell--prose-p "```\nx\n```\nthen re|cieve")))

(ert-deftest zettel-workspace-test-spell-prose-not-inside-inline-code ()
  "A word inside an inline code span is code."
  (should-not (zettel-workspace-test-spell--prose-p "run `git sta|tus` now")))

(ert-deftest zettel-workspace-test-spell-prose-after-closed-inline-code ()
  "Prose resumes after an inline code span closes on the same line."
  (should (zettel-workspace-test-spell--prose-p "run `git` and re|cieve")))

(ert-deftest zettel-workspace-test-spell-prose-not-a-path ()
  "A path is code."
  (should-not (zettel-workspace-test-spell--prose-p "open ~/src/foo|bar/baz")))

(ert-deftest zettel-workspace-test-spell-prose-not-a-url ()
  "A URL is code."
  (should-not (zettel-workspace-test-spell--prose-p "see https://exam|ple.com/x")))

(ert-deftest zettel-workspace-test-spell-prose-not-a-slash-command ()
  "A slash command is code."
  (should-not (zettel-workspace-test-spell--prose-p "/merge-que|ue own")))

(ert-deftest zettel-workspace-test-spell-prose-not-a-snake-case-identifier ()
  "A snake_case identifier is code."
  (should-not (zettel-workspace-test-spell--prose-p "call foo_ba|r here")))

(ert-deftest zettel-workspace-test-spell-prose-not-a-camel-case-identifier ()
  "A camelCase identifier is code."
  (should-not (zettel-workspace-test-spell--prose-p "call ingestAnd|Fan here")))

(ert-deftest zettel-workspace-test-spell-prose-not-a-dotted-file-name ()
  "A file name with an extension is code."
  (should-not (zettel-workspace-test-spell--prose-p "edit spe|ll.el now")))

(ert-deftest zettel-workspace-test-spell-prose-not-an-address ()
  "An email address is code."
  (should-not (zettel-workspace-test-spell--prose-p "mail som|eone@example.com")))

(ert-deftest zettel-workspace-test-spell-prose-not-an-assignment ()
  "A KEY=VALUE token is code."
  (should-not (zettel-workspace-test-spell--prose-p "set FO|O=bar first")))

(ert-deftest zettel-workspace-test-spell-check-word-p-asks-about-the-word-start ()
  "The flyspell predicate asks `zettel-workspace--spell-prose-at-p' about the
word's start."
  (with-temp-buffer
    (insert "call foo_bar here")
    (goto-char 9)
    (let ((asked nil)
          (ispell-current-dictionary "en_US-scowl80")
          (ispell-local-dictionary-alist
           (list (zettel-workspace--spell-dictionary-entry "en_US-scowl80"))))
      (cl-letf (((symbol-function 'zettel-workspace--spell-prose-at-p)
                 (lambda (pos) (setq asked pos) nil)))
        (should-not (zettel-workspace--spell-check-word-p))
        (should (equal asked 6))))))

;;;; ---- Tests: keys ----

(ert-deftest zettel-workspace-test-spell-keymap-releases-completion-and-embark ()
  "The composer's flyspell map binds neither C-M-i nor C-;."
  (let ((map (zettel-workspace--spell-keymap)))
    (should-not (keymap-lookup map "C-M-i"))
    (should-not (keymap-lookup map "C-;"))))

(ert-deftest zettel-workspace-test-spell-keymap-keeps-flyspells-other-keys ()
  "flyspell's correct and next-error keys stay."
  (let ((map (zettel-workspace--spell-keymap)))
    (should (eq (keymap-lookup map "C-.") (keymap-lookup flyspell-mode-map "C-.")))
    (should (eq (keymap-lookup map "C-,") (keymap-lookup flyspell-mode-map "C-,")))))

(ert-deftest zettel-workspace-test-spell-keymap-leaves-flyspells-own-map-alone ()
  "Releasing keys for the composer never edits `flyspell-mode-map' itself."
  (let ((before (keymap-lookup flyspell-mode-map "C-;")))
    (zettel-workspace--spell-keymap)
    (should before)
    (should (eq (keymap-lookup flyspell-mode-map "C-;") before))))

;;;; ---- Tests: turning it on ----

(defmacro zettel-workspace-test-spell--enabling (program &rest body)
  "Run BODY with PATH answering PROGRAM for hunspell and flyspell's start recorded.
Binds `started' to the number of flyspell starts.  Spellchecking is on,
which the harness turns off for every other suite, and Emacs's global
ispell state is bound afresh, so a case never leaks it."
  (declare (indent 1))
  `(let ((started 0)
         (zettel-workspace-input-spellcheck t)
         (ispell-program-name "ispell")
         (ispell-local-dictionary-alist nil)
         (process-environment (seq-remove (lambda (v) (string-match-p "\\`\\(DICPATH\\|DICTIONARY\\)=" v))
                                          process-environment)))
     (cl-letf (((symbol-function 'zettel-workspace--executable-find)
                (lambda (name) (and (equal name "hunspell") ,program)))
               ((symbol-function 'zettel-workspace--spell-flyspell-on)
                (lambda () (setq started (1+ started))))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (&rest args) (zettel-workspace-test-spell--note 'info 1 args))))
       ,@body)))

(ert-deftest zettel-workspace-test-spell-enable-off-starts-nothing ()
  "With `zettel-workspace-input-spellcheck' nil the composer is not spellchecked,
and the log says so."
  (zettel-workspace-test-spell--with-logging
    (zettel-workspace-test-spell--enabling "/bin/hunspell"
      (zettel-workspace-test--with-temp-buffer " *test-spell-composer*"
        (let ((zettel-workspace-input-spellcheck nil))
          (zettel-workspace-spell-enable "ws")
          (should (= started 0))
          (should (equal ispell-program-name "ispell"))
          (should-not (local-variable-p 'ispell-local-dictionary))
          (should (string-match-p "outcome=off"
                                  (nth 1 (car (zettel-workspace-test-spell--records 'log))))))))))

(ert-deftest zettel-workspace-test-spell-enable-without-hunspell-warns-with-the-fix ()
  "No hunspell on PATH: no flyspell, no composer settings, one warning naming the
fix."
  (zettel-workspace-test-spell--with-cache cache
    (zettel-workspace-test-spell--install cache)
    (zettel-workspace-test-spell--with-logging
      (zettel-workspace-test-spell--enabling nil
        (zettel-workspace-test--with-temp-buffer " *test-spell-composer*"
          (zettel-workspace-spell-enable "ws")
          (should (= started 0))
          (should (equal ispell-program-name "ispell"))
          (should-not (getenv "DICPATH"))
          (should-not ispell-local-dictionary-alist)
          (should-not (local-variable-p 'ispell-local-dictionary))
          (should-not (memq #'zettel-workspace--spell-on-change after-change-functions))
          (let ((warning (car (zettel-workspace-test-spell--records 'warn-once))))
            (should (equal (car warning) "ws"))
            (should (string-match-p "outcome=unavailable" (nth 2 warning)))
            (should (member '("hunspell is not on PATH") warning))
            (should (seq-find (lambda (a) (and (stringp a) (string-match-p "bin/requirements.sh install" a)))
                              warning))))))))

(ert-deftest zettel-workspace-test-spell-enable-without-the-dictionary-warns-naming-each-file ()
  "A dictionary not installed: no flyspell, and the warning names every absent
file."
  (zettel-workspace-test-spell--with-cache cache
    (zettel-workspace-test-spell--with-logging
      (zettel-workspace-test-spell--enabling "/bin/hunspell"
        (zettel-workspace-test--with-temp-buffer " *test-spell-composer*"
          (zettel-workspace-spell-enable "ws")
          (should (= started 0))
          (should (equal ispell-program-name "ispell"))
          (let ((unmet (nth 4 (car (zettel-workspace-test-spell--records 'warn-once)))))
            (should (= (length unmet) 2))
            (should (seq-every-p (lambda (u) (string-match-p "en_US-scowl80\\.\\(aff\\|dic\\) is absent" u))
                                 unmet))))))))

(ert-deftest zettel-workspace-test-spell-enable-sets-the-composer-up-and-starts-flyspell ()
  "Everything present: Emacs's spellchecker is hunspell, the composer picks the
dictionary, then flyspell starts."
  (zettel-workspace-test-spell--with-cache cache
    (let ((dir (zettel-workspace-test-spell--install cache)))
      (zettel-workspace-test-spell--with-logging
        (zettel-workspace-test-spell--enabling "/opt/bin/hunspell"
          (zettel-workspace-test--with-temp-buffer " *test-spell-composer*"
            (zettel-workspace-spell-enable "ws")
            (should (= started 1))
            (should (equal ispell-program-name "/opt/bin/hunspell"))
            (should (equal (getenv "DICPATH") dir))
            (should (local-variable-p 'ispell-local-dictionary))
            (should (equal ispell-local-dictionary "en_US-scowl80"))
            (should (eq flyspell-generic-check-word-predicate #'zettel-workspace--spell-check-word-p))
            (should (assq 'flyspell-mode minor-mode-overriding-map-alist))
            (should (memq #'zettel-workspace--spell-on-change after-change-functions))
            (should (string-match-p "outcome=on"
                                    (nth 1 (car (zettel-workspace-test-spell--records 'log)))))))))))

(ert-deftest zettel-workspace-test-spell-enable-leaves-other-buffers-dictionary-alone ()
  "The composer's dictionary choice is its own: another buffer's stays as it was."
  (zettel-workspace-test-spell--with-cache cache
    (zettel-workspace-test-spell--install cache)
    (zettel-workspace-test-spell--with-logging
      (zettel-workspace-test-spell--enabling "/opt/bin/hunspell"
        (let ((before (default-value 'ispell-local-dictionary)))
          (zettel-workspace-test--with-temp-buffer " *test-spell-composer*"
            (zettel-workspace-spell-enable "ws"))
          (should (equal (default-value 'ispell-local-dictionary) before)))))))

;;;; ---- Tests: Emacs's spellchecker ----

(ert-deftest zettel-workspace-test-spell-configure-points-ispell-at-hunspell-and-says-so ()
  "A different program becomes hunspell, recorded with both programs."
  (zettel-workspace-test-spell--with-logging
    (zettel-workspace-test-spell--enabling "/opt/bin/hunspell"
      (zettel-workspace--spell-configure-ispell "ws" "/opt/bin/hunspell" "d" "/c/dicts")
      (should (equal ispell-program-name "/opt/bin/hunspell"))
      (let ((info (car (zettel-workspace-test-spell--records 'info))))
        (should (equal (car info) "ws"))
        (should (member "ispell" info))
        (should (member "/opt/bin/hunspell" info))))))

(ert-deftest zettel-workspace-test-spell-configure-again-records-nothing ()
  "Configuring the program it already is records nothing."
  (zettel-workspace-test-spell--with-logging
    (zettel-workspace-test-spell--enabling "/opt/bin/hunspell"
      (setq ispell-program-name "/opt/bin/hunspell")
      (zettel-workspace--spell-configure-ispell "ws" "/opt/bin/hunspell" "d" "/c/dicts")
      (should-not (zettel-workspace-test-spell--records 'info)))))

(ert-deftest zettel-workspace-test-spell-configure-puts-the-dir-first-on-dicpath ()
  "The dictionary's dir leads hunspell's DICPATH, ahead of the user's own dirs."
  (zettel-workspace-test-spell--enabling "/opt/bin/hunspell"
    (setenv "DICPATH" "/mine:/c/dicts")
    (zettel-workspace--spell-configure-ispell "ws" "/opt/bin/hunspell" "d" "/c/dicts")
    (should (equal (getenv "DICPATH") "/c/dicts:/mine"))))

(ert-deftest zettel-workspace-test-spell-configure-twice-keeps-one-dicpath-entry ()
  "Configuring again leaves DICPATH as it was."
  (zettel-workspace-test-spell--enabling "/opt/bin/hunspell"
    (zettel-workspace--spell-configure-ispell "ws" "/opt/bin/hunspell" "d" "/c/dicts")
    (zettel-workspace--spell-configure-ispell "ws" "/opt/bin/hunspell" "d" "/c/dicts")
    (should (equal (getenv "DICPATH") "/c/dicts"))))

(ert-deftest zettel-workspace-test-spell-configure-names-the-default-dictionary ()
  "With no DICTIONARY of the user's, hunspell's default is the composer's
dictionary."
  (zettel-workspace-test-spell--enabling "/opt/bin/hunspell"
    (zettel-workspace--spell-configure-ispell "ws" "/opt/bin/hunspell" "d" "/c/dicts")
    (should (equal (getenv "DICTIONARY") "d"))))

(ert-deftest zettel-workspace-test-spell-configure-keeps-the-users-default-dictionary ()
  "A DICTIONARY the user set is theirs, and stays."
  (zettel-workspace-test-spell--enabling "/opt/bin/hunspell"
    (setenv "DICTIONARY" "en_GB")
    (zettel-workspace--spell-configure-ispell "ws" "/opt/bin/hunspell" "d" "/c/dicts")
    (should (equal (getenv "DICTIONARY") "en_GB"))))

(ert-deftest zettel-workspace-test-spell-configure-registers-the-dictionary-once ()
  "The dictionary is registered in `ispell-local-dictionary-alist' exactly once."
  (zettel-workspace-test-spell--enabling "/opt/bin/hunspell"
    (zettel-workspace--spell-configure-ispell "ws" "/opt/bin/hunspell" "d" "/c/dicts")
    (zettel-workspace--spell-configure-ispell "ws" "/opt/bin/hunspell" "d" "/c/dicts")
    (should (equal ispell-local-dictionary-alist
                   (list (zettel-workspace--spell-dictionary-entry "d"))))))

(ert-deftest zettel-workspace-test-spell-dictionary-entry-is-a-utf-8-letter-dictionary ()
  "The registered dictionary reads letters and inner apostrophes, in UTF-8, with no
extra args."
  (should (equal (zettel-workspace--spell-dictionary-entry "d")
                 '("d" "[[:alpha:]]" "[^[:alpha:]]" "['’]" t nil nil utf-8))))

;;;; ---- Tests: text that arrives whole ----

(defmacro zettel-workspace-test-spell--queueing (&rest body)
  "Run BODY in a composer whose after-change queues checks, with hunspell recorded.
Binds `ran' to the (INPUT . CALLBACK) of each hunspell run, oldest first.
The global queue is bound afresh, and a timer it arms is cancelled after."
  (declare (indent 0))
  `(let ((ran nil)
         (zettel-workspace--spell-pending-buffers nil)
         (zettel-workspace--spell-check-timer nil))
     (cl-letf (((symbol-function 'zettel-workspace--spell-run-hunspell)
                (lambda (input callback) (setq ran (append ran (list (cons input callback)))))))
       (unwind-protect
           (zettel-workspace-test--with-temp-buffer " *test-spell-composer*"
             (add-hook 'after-change-functions #'zettel-workspace--spell-on-change nil t)
             ,@body)
         (when zettel-workspace--spell-check-timer
           (cancel-timer zettel-workspace--spell-check-timer))))))

(defun zettel-workspace-test-spell--sent (input)
  "Return the text hunspell INPUT checks, without the `!' and `^' framing."
  (mapconcat (lambda (line) (substring line 1))
             (cdr (split-string (string-remove-suffix "\n" input) "\n")) "\n"))

(ert-deftest zettel-workspace-test-spell-a-typed-character-is-flyspells-own ()
  "A one-character insertion queues nothing and arms no check."
  (zettel-workspace-test-spell--queueing
    (insert "a")
    (should-not zettel-workspace--spell-pending)
    (should-not zettel-workspace--spell-pending-buffers)
    (should-not zettel-workspace--spell-check-timer)))

(ert-deftest zettel-workspace-test-spell-an-insertion-is-queued-for-the-next-loop-turn ()
  "A longer insertion is queued, and a zero-second timer is armed to check it."
  (zettel-workspace-test-spell--queueing
    (insert "hello world")
    (should (equal (cons (marker-position (car zettel-workspace--spell-pending))
                         (marker-position (cdr zettel-workspace--spell-pending)))
                   '(1 . 12)))
    (should (equal zettel-workspace--spell-pending-buffers (list (current-buffer))))
    (should (timerp zettel-workspace--spell-check-timer))
    (should (equal (timer--function zettel-workspace--spell-check-timer)
                   #'zettel-workspace--spell-check-pending-buffers))))

(ert-deftest zettel-workspace-test-spell-a-second-insertion-widens-the-queue ()
  "Two insertions before the check are one span covering both, under one timer."
  (zettel-workspace-test-spell--queueing
    (insert "hello world")
    (let ((timer zettel-workspace--spell-check-timer))
      (goto-char (point-min))
      (insert "say ")
      (goto-char (point-max))
      (insert " again")
      (should (eq zettel-workspace--spell-check-timer timer)))
    (should (equal (cons (marker-position (car zettel-workspace--spell-pending))
                         (marker-position (cdr zettel-workspace--spell-pending)))
                   (cons 1 (point-max))))
    (should (equal zettel-workspace--spell-pending-buffers (list (current-buffer))))))

;; THE QUEUE ITSELF

(ert-deftest zettel-workspace-test-spell-queue-holds-a-span-and-arms-the-check ()
  (zettel-workspace-test-spell--queueing
    ;; Arrange
    (let ((inhibit-modification-hooks t)) (insert "hello world"))
    ;; Act
    (zettel-workspace--spell-queue 7 12)
    ;; Assert
    (should (equal (cons (marker-position (car zettel-workspace--spell-pending))
                         (marker-position (cdr zettel-workspace--spell-pending)))
                   '(7 . 12)))
    (should (equal zettel-workspace--spell-pending-buffers (list (current-buffer))))
    (should (timerp zettel-workspace--spell-check-timer))))

(ert-deftest zettel-workspace-test-spell-queue-widens-the-span-under-one-timer ()
  (zettel-workspace-test-spell--queueing
    ;; Arrange
    (let ((inhibit-modification-hooks t)) (insert "hello world again"))
    (zettel-workspace--spell-queue 7 12)
    (let ((timer zettel-workspace--spell-check-timer))
      ;; Act
      (zettel-workspace--spell-queue 1 6)
      (zettel-workspace--spell-queue 13 18)
      ;; Assert
      (should (eq zettel-workspace--spell-check-timer timer)))
    (should (equal (cons (marker-position (car zettel-workspace--spell-pending))
                         (marker-position (cdr zettel-workspace--spell-pending)))
                   '(1 . 18)))
    (should (equal zettel-workspace--spell-pending-buffers (list (current-buffer))))))

(ert-deftest zettel-workspace-test-spell-an-insertion-goes-through-the-one-queue ()
  ;; Arrange: every way text joins the queue shares `zettel-workspace--spell-queue'
  (let ((queued nil))
    (cl-letf (((symbol-function 'zettel-workspace--spell-queue)
               (lambda (beg end) (push (cons beg end) queued))))
      (with-temp-buffer
        ;; Act
        (zettel-workspace--spell-on-change 1 6 0)
        ;; Assert
        (should (equal queued '((1 . 6))))))))

(ert-deftest zettel-workspace-test-spell-the-check-sends-the-span-and-forgets ()
  "The timer's run sends the queued span to hunspell once, then disarms."
  (zettel-workspace-test-spell--queueing
    (setq-local flyspell-mode t)
    (insert "hello world")
    (zettel-workspace--spell-check-pending-buffers)
    (should (equal (mapcar (lambda (r) (zettel-workspace-test-spell--sent (car r))) ran)
                   '("hello world")))
    (should-not zettel-workspace--spell-pending)
    (should-not zettel-workspace--spell-pending-buffers)
    (should-not zettel-workspace--spell-check-timer)
    (zettel-workspace--spell-check-pending (current-buffer))
    (should (= (length ran) 1))))

(ert-deftest zettel-workspace-test-spell-the-check-holds-nothing-up ()
  "Sending the span returns before hunspell answers: nothing is highlighted yet."
  (zettel-workspace-test-spell--queueing
    (setq-local flyspell-mode t)
    (insert "wrold")
    (zettel-workspace--spell-check-pending-buffers)
    (should (= (length ran) 1))
    (should-not (seq-filter #'flyspell-overlay-p (overlays-in (point-min) (point-max))))))

(ert-deftest zettel-workspace-test-spell-the-check-covers-every-queued-composer ()
  "Two composers queued before the timer runs are both sent, oldest first."
  (zettel-workspace-test-spell--queueing
    (setq-local flyspell-mode t)
    (insert "hello world")
    (let ((other (generate-new-buffer " *test-spell-other*")))
      (unwind-protect
          (progn
            (with-current-buffer other
              (setq-local flyspell-mode t)
              (add-hook 'after-change-functions #'zettel-workspace--spell-on-change nil t)
              (insert "abc def"))
            (zettel-workspace--spell-check-pending-buffers)
            (should (equal (mapcar (lambda (r) (zettel-workspace-test-spell--sent (car r))) ran)
                           '("hello world" "abc def"))))
        (kill-buffer other)))))

(ert-deftest zettel-workspace-test-spell-the-check-skips-a-composer-without-flyspell ()
  "A composer whose flyspell was turned off sends nothing, and forgets the queue."
  (zettel-workspace-test-spell--queueing
    (setq-local flyspell-mode nil)
    (insert "hello world")
    (let ((span zettel-workspace--spell-pending))
      (zettel-workspace--spell-check-pending-buffers)
      (should-not ran)
      (should-not zettel-workspace--spell-pending)
      (should-not (marker-buffer (car span))))))

(ert-deftest zettel-workspace-test-spell-a-killed-composer-is-not-checked ()
  "A composer killed before the timer ran is dropped from the queue unsent."
  (zettel-workspace-test-spell--queueing
    (let ((buf (generate-new-buffer " *test-spell-killed*")))
      (with-current-buffer buf
        (setq-local flyspell-mode t)
        (add-hook 'after-change-functions #'zettel-workspace--spell-on-change nil t)
        (insert "hello world"))
      (kill-buffer buf)
      (zettel-workspace--spell-check-pending-buffers)
      (should-not ran)
      (should-not zettel-workspace--spell-pending-buffers))))

(ert-deftest zettel-workspace-test-spell-hunspell-input-is-terse-and-escapes-each-line ()
  "The input asks for terse answers and puts `^' before every line."
  (should (equal (zettel-workspace--spell-hunspell-input "one\n*two")
                 "!\n^one\n^*two\n")))

(ert-deftest zettel-workspace-test-spell-hunspell-input-keeps-an-empty-line ()
  "An empty line is still a line, so the answer's lines keep their count."
  (should (equal (zettel-workspace--spell-hunspell-input "a\n\nb") "!\n^a\n^\n^b\n")))

(ert-deftest zettel-workspace-test-spell-misspelled-words-reads-each-answer-kind ()
  "`&', `#' and `?' lines name a misspelling; the banner and blank lines do not."
  (should (equal (zettel-workspace--spell-misspelled-words
                  (concat "@(#) International Ispell Version 3.2.06 (but really Hunspell 1.7.2)\n"
                          "& wrold 2 7: world, wold\n"
                          "# xyzzyq 3\n"
                          "\n"
                          "? teh 0 9: the\n"
                          "\n"))
                 '("wrold" "xyzzyq" "teh"))))

(ert-deftest zettel-workspace-test-spell-misspelled-words-names-a-word-once ()
  "A word misspelled on two lines is named once."
  (should (equal (zettel-workspace--spell-misspelled-words "& wrold 1 0: world\n\n& wrold 1 0: world\n")
                 '("wrold"))))

(ert-deftest zettel-workspace-test-spell-ws-names-the-composers-workspace-after-a-rename ()
  "A renamed workspace's composer spellchecks under the name it has now."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer " *test-spell-composer*"
      (zettel-workspace--ws-put "old" :project-dir "/tmp/old/")
      (zettel-workspace--ws-put "old" :input-buffer (current-buffer))
      (zettel-workspace--ws-rename-state "old" "new" "/tmp/new/")
      (should (equal (zettel-workspace--spell-ws) "new")))))

(ert-deftest zettel-workspace-test-spell-misspelled-words-of-a-clean-answer-is-nil ()
  "An answer with nothing misspelled names nothing."
  (should-not (zettel-workspace--spell-misspelled-words "@(#) banner\n\n\n")))

(defmacro zettel-workspace-test-spell--answering (text &rest body)
  "Run BODY in a spellchecked composer holding TEXT, its whole span queued and
sent.
Binds `answer' to the sent check's callback, `span' to its markers, and
`marks' to a function returning the highlighted words, in buffer order."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
    (zettel-workspace-test-spell--queueing
     (setq-local flyspell-mode t)
     (zettel-workspace--ws-put "ws-a" :input-buffer (current-buffer))
     (setq-local ispell-local-dictionary "en_US-scowl80")
     (let ((ispell-current-dictionary "en_US-scowl80")
           (ispell-local-dictionary-alist
            (list (zettel-workspace--spell-dictionary-entry "en_US-scowl80"))))
       (insert ,text)
       (let ((span zettel-workspace--spell-pending))
         (zettel-workspace--spell-check-pending-buffers)
         (let ((answer (cdr (car ran)))
               (marks (lambda ()
                        (mapcar (lambda (o) (buffer-substring-no-properties
                                             (overlay-start o) (overlay-end o)))
                                (sort (seq-filter #'flyspell-overlay-p
                                                  (overlays-in (point-min) (point-max)))
                                      (lambda (a b) (< (overlay-start a) (overlay-start b))))))))
           ,@body))))))

(ert-deftest zettel-workspace-test-spell-an-answer-highlights-each-misspelled-word ()
  "Every prose occurrence of a word hunspell names is highlighted."
  (zettel-workspace-test-spell--answering "say wrold and wrold again"
    (funcall answer t "@(#) banner\n& wrold 1 4: world\n\n")
    (should (equal (funcall marks) '("wrold" "wrold")))))

(ert-deftest zettel-workspace-test-spell-an-answer-leaves-code-unmarked ()
  "A named word inside inline code or a code token is not highlighted."
  (zettel-workspace-test-spell--answering "wrold `wrold` wrold_x"
    (funcall answer t "& wrold 1 0: world\n\n")
    (should (equal (funcall marks) '("wrold")))))

(ert-deftest zettel-workspace-test-spell-an-answer-marks-only-whole-words ()
  "A named word standing inside a longer word is not highlighted there."
  (zettel-workspace-test-spell--answering "teh tehran"
    (funcall answer t "& teh 1 0: the\n\n")
    (should (equal (funcall marks) '("teh")))))

(ert-deftest zettel-workspace-test-spell-an-answer-follows-an-edit-made-meanwhile ()
  "Text typed before the answer came moves the word, and the mark follows it."
  (zettel-workspace-test-spell--answering "a wrold"
    (goto-char (point-min))
    (insert "x")
    (funcall answer t "& wrold 1 2: world\n\n")
    (should (equal (funcall marks) '("wrold")))
    (should (equal (overlay-start (car (seq-filter #'flyspell-overlay-p
                                                   (overlays-in (point-min) (point-max)))))
                   4))))

(ert-deftest zettel-workspace-test-spell-an-answer-stays-inside-its-span ()
  "A named word outside the checked span is flyspell's own, not the answer's."
  (zettel-workspace-test-spell--answering "a wrold"
    (set-marker (cdr span) 3)
    (funcall answer t "& wrold 1 2: world\n\n")
    (should-not (funcall marks))))

(ert-deftest zettel-workspace-test-spell-an-answer-releases-the-span ()
  "Once applied, the span's markers point nowhere."
  (zettel-workspace-test-spell--answering "a wrold"
    (funcall answer t "\n")
    (should-not (marker-buffer (car span)))
    (should-not (marker-buffer (cdr span)))))

(ert-deftest zettel-workspace-test-spell-an-answer-after-flyspell-stopped-marks-nothing ()
  "A composer whose flyspell was turned off while hunspell worked takes nothing."
  (zettel-workspace-test-spell--answering "a wrold"
    (setq-local flyspell-mode nil)
    (funcall answer t "& wrold 1 2: world\n\n")
    (should-not (funcall marks))
    (should-not (marker-buffer (car span)))))

(ert-deftest zettel-workspace-test-spell-an-answer-for-a-killed-composer-is-dropped ()
  "A composer killed while hunspell worked takes nothing and raises nothing."
  (zettel-workspace-test-spell--queueing
    (let ((buf (generate-new-buffer " *test-spell-killed*"))
          (span nil))
      (with-current-buffer buf
        (setq-local flyspell-mode t)
        (add-hook 'after-change-functions #'zettel-workspace--spell-on-change nil t)
        (insert "a wrold")
        (setq span zettel-workspace--spell-pending))
      (zettel-workspace--spell-check-pending-buffers)
      (kill-buffer buf)
      (funcall (cdr (car ran)) t "& wrold 1 2: world\n\n")
      (should-not (marker-buffer (car span))))))

(ert-deftest zettel-workspace-test-spell-a-failed-check-warns-and-marks-nothing ()
  "A hunspell that failed is recorded at WARN with what it said; nothing is marked."
  (zettel-workspace-test-spell--with-logging
    (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
               (lambda (&rest args) (zettel-workspace-test-spell--note 'warn 1 args))))
      (zettel-workspace-test-spell--answering "a wrold"
        (funcall answer nil "Can't open affix or dictionary files\n")
        (should-not (funcall marks))
        (should-not (marker-buffer (car span)))
        (let ((warned (zettel-workspace-test-spell--records 'warn)))
          (should (= (length warned) 1))
          (should (equal (car warned)
                         (list "ws-a" "elisp.spell.check-failed ws=ws-a buffer= *test-spell-composer* span-length=7 output=\"Can't open affix or dictionary files\""
                               "ws-a" " *test-spell-composer*" 7
                               "Can't open affix or dictionary files"))))))))

(ert-deftest zettel-workspace-test-spell-run-hunspell-runs-through-async-command ()
  "hunspell shares the one async runner, with the composer's dictionary and stdin."
  (let ((real (cdr (assq 'zettel-workspace--spell-run-hunspell
                         zettel-workspace-test--external-original-functions)))
        (ran nil))
    (cl-letf (((symbol-function 'zettel-workspace--async-command)
               (lambda (&rest args) (setq ran args))))
      (with-temp-buffer
        (setq-local ispell-local-dictionary "en_US-scowl80")
        (let ((ispell-program-name "/bin/hunspell"))
          (funcall real "!\n^hi\n" #'ignore))))
    (should (equal ran (list "spell" temporary-file-directory
                             '("/bin/hunspell" "-a" "-i" "utf-8" "-d" "en_US-scowl80")
                             #'ignore "!\n^hi\n")))))

;;;; ---- Tests: the boundary ----

(ert-deftest zettel-workspace-test-spell-boundaries-are-registered ()
  "Starting flyspell and running hunspell are registered boundaries the harness
guards."
  (should (memq 'zettel-workspace--spell-flyspell-on zettel-workspace--external-boundary-functions))
  (should (memq 'zettel-workspace--spell-run-hunspell zettel-workspace--external-boundary-functions)))

(ert-deftest zettel-workspace-test-spell-the-harness-starts-composers-unspellchecked ()
  "Every other suite's composers are born unspellchecked, so none reaches hunspell."
  (should-not (default-value 'zettel-workspace-input-spellcheck)))

;;;; ---- flyspell's exchange with hunspell ----

(defvar ispell-process)

(defun zettel-workspace-test-spell--fake-process ()
  "Return a live process that is never sent anything: a `cat' over a pipe."
  (make-process :name "zettel-workspace-test-spell-fake" :command '("cat")
                :connection-type 'pipe :noquery t))

(defmacro zettel-workspace-test-spell--with-accept (calls answer &rest body)
  "Run BODY with `accept-process-output''s primitive recording into CALLS.
The advice wraps the stub as it wraps the real primitive; ANSWER is what the
stub returns."
  (declare (indent 2))
  `(let ((,calls nil))
     (cl-letf (((symbol-function 'zettel-workspace-test-spell--accept)
                (lambda (&rest args) (push args ,calls) ,answer)))
       ,@body)))

(defun zettel-workspace-test-spell--bounded (process &optional seconds)
  "Call the bounded wait on PROCESS (and SECONDS) over the recording stub."
  (zettel-workspace--spell-bounded-accept #'zettel-workspace-test-spell--accept process seconds))

(ert-deftest zettel-workspace-test-spell-the-reply-bound-covers-the-measured-tail ()
  ;; Assert: two to three times the worst live reply measured, 217 ms (2026-12-04)
  (should (<= (* 2 0.217) zettel-workspace--spell-reply-bound (* 3 0.217))))

(ert-deftest zettel-workspace-test-spell-a-wait-outside-flyspell-passes-through ()
  ;; Arrange
  (let* ((proc (zettel-workspace-test-spell--fake-process))
         (ispell-process proc)
         (zettel-workspace--spell-exchange-word nil))
    (unwind-protect
        (zettel-workspace-test-spell--with-accept calls t
          ;; Act
          (zettel-workspace-test-spell--bounded proc)
          ;; Assert
          (should (equal calls (list (list proc nil nil nil)))))
      (delete-process proc))))

(ert-deftest zettel-workspace-test-spell-flyspells-wait-takes-only-hunspell-and-runs-no-timer ()
  ;; Arrange
  (let* ((proc (zettel-workspace-test-spell--fake-process))
         (ispell-process proc)
         (zettel-workspace--spell-exchange-word "wrold"))
    (unwind-protect
        (zettel-workspace-test-spell--with-accept calls t
          ;; Act
          (zettel-workspace-test-spell--bounded proc)
          ;; Assert: bounded, and JUST-THIS-ONE an integer (no timers, no other output)
          (should (equal calls (list (list proc zettel-workspace--spell-reply-bound nil 0)))))
      (delete-process proc))))

(ert-deftest zettel-workspace-test-spell-a-wait-naming-its-own-timeout-passes-through ()
  ;; Arrange
  (let* ((proc (zettel-workspace-test-spell--fake-process))
         (ispell-process proc)
         (zettel-workspace--spell-exchange-word "wrold"))
    (unwind-protect
        (zettel-workspace-test-spell--with-accept calls t
          ;; Act
          (zettel-workspace-test-spell--bounded proc 5)
          ;; Assert
          (should (equal calls (list (list proc 5 nil nil)))))
      (delete-process proc))))

(ert-deftest zettel-workspace-test-spell-a-wait-with-no-reply-signals ()
  ;; Arrange
  (let* ((proc (zettel-workspace-test-spell--fake-process))
         (ispell-process proc)
         (zettel-workspace--spell-exchange-word "wrold"))
    (unwind-protect
        (zettel-workspace-test-spell--with-accept _calls nil
          ;; Act / Assert
          (should-error (zettel-workspace-test-spell--bounded proc) :type 'zettel-workspace-spell-no-reply))
      (delete-process proc))))

(ert-deftest zettel-workspace-test-spell-a-dead-spell-process-signals-without-waiting ()
  ;; Arrange
  (let* ((proc (zettel-workspace-test-spell--fake-process))
         (ispell-process proc)
         (zettel-workspace--spell-exchange-word "wrold"))
    (delete-process proc)
    (zettel-workspace-test-spell--with-accept calls t
      ;; Act
      (should-error (zettel-workspace-test-spell--bounded proc) :type 'zettel-workspace-spell-not-running)
      ;; Assert: the dead process is never waited on
      (should-not calls))))

;; THE GUARD ON `flyspell-word'

(defmacro zettel-workspace-test-spell--with-word-guard (result-form &rest body)
  "Run BODY at the word \"wrold\" with `flyspell-word' stubbed by RESULT-FORM.
`ispell-process' is a live fake bound as `proc', `flyspell-get-word' answers
\"wrold\" (the real one needs a loaded dictionary), `ispell-kill-ispell' is
stubbed to record into `killed', and the logging ladder records as the other
cases' do."
  (declare (indent 1))
  `(zettel-workspace-test-spell--with-logging
     (let* ((killed 0)
            (proc (zettel-workspace-test-spell--fake-process))
            (ispell-process proc)
            (ispell-filter-continue nil))
       (unwind-protect
           (cl-letf (((symbol-function 'zettel-workspace-test-spell--flyspell-word)
                      (lambda (&rest _) ,result-form))
                     ((symbol-function 'flyspell-get-word)
                      (lambda (&rest _) (list "wrold" 1 6)))
                     ((symbol-function 'ispell-kill-ispell)
                      (lambda (&rest _) (setq killed (1+ killed)))))
             (with-temp-buffer
               ,@body))
         (delete-process proc)))))

(ert-deftest zettel-workspace-test-spell-a-word-flyspell-checks-returns-its-answer ()
  (zettel-workspace-test-spell--with-word-guard 'checked
    ;; Act
    (let ((answer (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word)))
      ;; Assert
      (should (eq answer 'checked))
      (should (= killed 0))
      (should (= (zettel-workspace--spell-owed-replies proc) 0)))))

(ert-deftest zettel-workspace-test-spell-an-unanswered-word-keeps-the-spell-process ()
  (zettel-workspace-test-spell--with-word-guard (signal 'zettel-workspace-spell-no-reply '("no reply within 100 ms"))
    ;; Act
    (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word)
    ;; Assert: a slow reply is not a dead process
    (should (= killed 0))
    (should (process-live-p proc))))

(ert-deftest zettel-workspace-test-spell-an-unanswered-word-is-owed-by-the-spell-process ()
  (zettel-workspace-test-spell--with-word-guard (signal 'zettel-workspace-spell-no-reply '("no reply within 100 ms"))
    ;; Act
    (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word)
    ;; Assert
    (should (= (zettel-workspace--spell-owed-replies proc) 1))))

(ert-deftest zettel-workspace-test-spell-an-unanswered-word-is-recorded-at-error-naming-the-word ()
  (zettel-workspace-test-spell--with-word-guard (signal 'zettel-workspace-spell-no-reply '("no reply within 100 ms"))
    ;; Act
    (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word)
    ;; Assert
    (let ((record (car (zettel-workspace-test-spell--records 'error))))
      (should (string-prefix-p "elisp.spell.no-reply" (nth 1 record)))
      (should (string-match-p "outcome=kept" (nth 1 record)))
      (should (member "wrold" record))
      (should (member (process-id proc) record))
      (should (member "no reply within 100 ms" record)))))

(ert-deftest zettel-workspace-test-spell-an-unanswered-word-leaves-it-unchecked ()
  (zettel-workspace-test-spell--with-word-guard (signal 'zettel-workspace-spell-no-reply '("no reply within 100 ms"))
    ;; Act / Assert
    (should-not (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word))))

(ert-deftest zettel-workspace-test-spell-a-stopped-spell-process-is-reset ()
  (zettel-workspace-test-spell--with-word-guard (signal 'zettel-workspace-spell-not-running '("the spell process is not running"))
    ;; Act
    (let ((answer (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word)))
      ;; Assert
      (should-not answer)
      (should (= killed 1))
      (should (= (zettel-workspace--spell-owed-replies proc) 0)))))

(ert-deftest zettel-workspace-test-spell-a-stopped-spell-process-is-recorded-at-error-as-reset ()
  (zettel-workspace-test-spell--with-word-guard (signal 'zettel-workspace-spell-not-running '("the spell process is not running"))
    ;; Act
    (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word)
    ;; Assert
    (let ((record (car (zettel-workspace-test-spell--records 'error))))
      (should (string-match-p "outcome=reset" (nth 1 record)))
      (should (member "the spell process is not running" record)))))

;; THE OWED REPLY'S DRAIN

(defmacro zettel-workspace-test-spell--with-drain (received &rest body)
  "Run BODY over a fake spell process `proc' whose filter records into RECEIVED.
Logging records as the other cases' do."
  (declare (indent 1))
  `(zettel-workspace-test-spell--with-logging
     (let* ((,received nil)
            (proc (zettel-workspace-test-spell--fake-process)))
       (set-process-filter proc (lambda (_p output) (push output ,received)))
       (unwind-protect
           (progn ,@body)
         (delete-process proc)))))

(defun zettel-workspace-test-spell--deliver (proc &rest chunks)
  "Hand each of CHUNKS to PROC's filter, as Emacs would when hunspell writes it."
  (dolist (chunk chunks)
    (funcall (process-filter proc) proc chunk)))

(ert-deftest zettel-workspace-test-spell-a-drain-swallows-the-owed-reply-and-passes-the-next ()
  (zettel-workspace-test-spell--with-drain received
    ;; Arrange
    (zettel-workspace--spell-owe-reply proc "ws" t)
    ;; Act
    (zettel-workspace-test-spell--deliver proc "& shouldnt 1 0: shouldn't\n\n*\n\n")
    ;; Assert
    (should (equal received '("*\n\n")))))

(ert-deftest zettel-workspace-test-spell-a-drain-holds-a-reply-split-across-chunks ()
  (zettel-workspace-test-spell--with-drain received
    ;; Arrange
    (zettel-workspace--spell-owe-reply proc "ws" t)
    ;; Act
    (zettel-workspace-test-spell--deliver proc "& shouldnt 1 0: sho" "uldn't\n" "\n*\n\n")
    ;; Assert
    (should (equal received '("*\n\n")))))

(ert-deftest zettel-workspace-test-spell-a-drain-ends-on-the-blank-line-after-a-line-already-read ()
  (zettel-workspace-test-spell--with-drain received
    ;; Arrange: the abandoned exchange read the reply's whole first line
    (zettel-workspace--spell-owe-reply proc "ws" t)
    ;; Act
    (zettel-workspace-test-spell--deliver proc "\n*\n\n")
    ;; Assert
    (should (equal received '("*\n\n")))))

(ert-deftest zettel-workspace-test-spell-a-drain-finishes-a-line-the-exchange-read-half-of ()
  (zettel-workspace-test-spell--with-drain received
    ;; Arrange: the abandoned exchange read part of the reply's first line
    (zettel-workspace--spell-owe-reply proc "ws" nil)
    ;; Act
    (zettel-workspace-test-spell--deliver proc "\n\n*\n\n")
    ;; Assert
    (should (equal received '("*\n\n")))))

(ert-deftest zettel-workspace-test-spell-a-drain-swallows-every-owed-reply ()
  (zettel-workspace-test-spell--with-drain received
    ;; Arrange
    (zettel-workspace--spell-owe-reply proc "ws" t)
    (zettel-workspace--spell-owe-reply proc "ws" t)
    ;; Act
    (zettel-workspace-test-spell--deliver proc "& a 1 0: b\n\n" "*\n\n" "# c 0\n\n")
    ;; Assert
    (should (equal received '("# c 0\n\n")))))

(ert-deftest zettel-workspace-test-spell-a-drain-passes-nothing-while-a-reply-is-owed ()
  (zettel-workspace-test-spell--with-drain received
    ;; Arrange
    (zettel-workspace--spell-owe-reply proc "ws" t)
    ;; Act
    (zettel-workspace-test-spell--deliver proc "& shouldnt 1 0: shouldn't\n")
    ;; Assert
    (should-not received)
    (should (= (zettel-workspace--spell-owed-replies proc) 1))))

(ert-deftest zettel-workspace-test-spell-a-drained-process-passes-output-untouched ()
  (zettel-workspace-test-spell--with-drain received
    ;; Arrange
    (zettel-workspace--spell-owe-reply proc "ws" t)
    (zettel-workspace-test-spell--deliver proc "*\n\n")
    ;; Act
    (zettel-workspace-test-spell--deliver proc "*\n" "\n")
    ;; Assert
    (should (equal (reverse received) '("*\n" "\n")))
    (should (= (zettel-workspace--spell-owed-replies proc) 0))))

(ert-deftest zettel-workspace-test-spell-a-drained-reply-is-recorded-naming-the-process ()
  (zettel-workspace-test-spell--with-drain _received
    ;; Arrange
    (zettel-workspace--spell-owe-reply proc "ws" t)
    ;; Act
    (zettel-workspace-test-spell--deliver proc "*\n\n")
    ;; Assert
    (let ((record (car (zettel-workspace-test-spell--records 'log))))
      (should (string-prefix-p "elisp.spell.drained" (nth 1 record)))
      (should (member (process-id proc) record)))))

(ert-deftest zettel-workspace-test-spell-a-second-owed-reply-wraps-the-filter-once ()
  (zettel-workspace-test-spell--with-drain received
    ;; Arrange: owed, drained, then owed again
    (zettel-workspace--spell-owe-reply proc "ws" t)
    (zettel-workspace-test-spell--deliver proc "*\n\n")
    (zettel-workspace--spell-owe-reply proc "ws" t)
    ;; Act
    (zettel-workspace-test-spell--deliver proc "*\n\n" "# c 0\n\n")
    ;; Assert: one wrapper, so the new reply reaches the filter once
    (should (equal received '("# c 0\n\n")))))

(ert-deftest zettel-workspace-test-spell-the-guard-binds-the-word-for-the-exchange ()
  (zettel-workspace-test-spell--with-word-guard zettel-workspace--spell-exchange-word
    ;; Act / Assert
    (should (equal (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word) "wrold"))))

(ert-deftest zettel-workspace-test-spell-no-word-at-point-is-named-unknown ()
  ;; Arrange
  (cl-letf (((symbol-function 'flyspell-get-word) (lambda (&rest _) nil)))
    ;; Act / Assert
    (should (eq (zettel-workspace--spell-word-of-point) 'unknown))))

(ert-deftest zettel-workspace-test-spell-naming-the-word-leaves-point-where-it-was ()
  ;; Arrange: the real `flyspell-get-word' leaves point at the word's start
  (cl-letf (((symbol-function 'flyspell-get-word)
             (lambda (&rest _) (goto-char 1) (list "hello" 1 6))))
    (with-temp-buffer
      (insert "hello ")
      ;; Act
      (zettel-workspace--spell-word-of-point)
      ;; Assert
      (should (= (point) 7)))))

(ert-deftest zettel-workspace-test-spell-flyspell-word-and-the-wait-are-both-guarded ()
  ;; Assert: the guards are installed on the two functions the exchange runs through
  (should (advice-member-p #'zettel-workspace--spell-bounded-accept 'accept-process-output))
  (should (advice-member-p #'zettel-workspace--spell-guarded-word 'flyspell-word)))

;; A COMPOSER'S WORD GOES TO THE QUEUE

(defmacro zettel-workspace-test-spell--checking-later (text flyspell-answer &rest body)
  "Run BODY in a composer holding TEXT, point after its first word, \"wrold\".
`flyspell-word' is the stub `zettel-workspace-test-spell--flyspell-word', which
answers FLYSPELL-ANSWER (a form, run with the cache already primed); every
span queued is recorded into `queued', oldest first."
  (declare (indent 2))
  `(let ((queued nil))
     (cl-letf (((symbol-function 'zettel-workspace-test-spell--flyspell-word)
                (lambda (&rest _) ,flyspell-answer))
               ((symbol-function 'flyspell-get-word)
                (lambda (&rest _) (list "wrold" 1 6)))
               ((symbol-function 'zettel-workspace--spell-queue)
                (lambda (beg end) (setq queued (append queued (list (cons beg end)))))))
       (zettel-workspace-test--with-temp-buffer " *test-spell-composer*"
         (insert ,text)
         (goto-char 6)
         (setq-local zettel-workspace--spell-composer t)
         ,@body))))

(defun zettel-workspace-test-spell--mark (beg end face)
  "Mark BEG..END with a flyspell overlay of FACE, as flyspell's highlight does.
A plain overlay: `make-flyspell-overlay' refuses a second overlay over one
span in batch Emacs (a cyclic keymap)."
  (let ((overlay (make-overlay beg end nil t nil)))
    (overlay-put overlay 'face face)
    (overlay-put overlay 'flyspell-overlay t)
    overlay))

(defun zettel-workspace-test-spell--overlay-faces ()
  "Return the face of each flyspell overlay in the buffer, in buffer order."
  (mapcar (lambda (o) (overlay-get o 'face))
          (sort (seq-filter #'flyspell-overlay-p (overlays-in (point-min) (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(ert-deftest zettel-workspace-test-spell-a-composers-word-is-queued-not-exchanged ()
  (zettel-workspace-test-spell--checking-later "wrold here" flyspell-word-cache-result
    ;; Act
    (let ((answer (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word)))
      ;; Assert
      (should (eq answer t))
      (should (equal queued '((1 . 6)))))))

(ert-deftest zettel-workspace-test-spell-a-composers-word-primes-flyspells-cache ()
  (zettel-workspace-test-spell--checking-later "wrold here"
      (list flyspell-word-cache-start flyspell-word-cache-end
            flyspell-word-cache-word flyspell-word-cache-result)
    ;; Act
    (let ((seen (zettel-workspace--spell-check-word-later #'zettel-workspace-test-spell--flyspell-word nil)))
      ;; Assert: flyspell saw its cache hold the word, so it asks no hunspell
      (should (equal seen '(1 6 "wrold" zettel-workspace--spell-later)))
      (should-not queued))))

(ert-deftest zettel-workspace-test-spell-a-queued-word-leaves-a-true-cache-result ()
  (zettel-workspace-test-spell--checking-later "wrold here" flyspell-word-cache-result
    ;; Act
    (zettel-workspace--spell-check-word-later #'zettel-workspace-test-spell--flyspell-word nil)
    ;; Assert
    (should (eq flyspell-word-cache-result t))))

(ert-deftest zettel-workspace-test-spell-a-doubled-word-is-flyspells-and-not-queued ()
  (zettel-workspace-test-spell--checking-later "wrold here" nil
    ;; Act / Assert: flyspell marked the doubled word and answered nil
    (should-not (zettel-workspace--spell-check-word-later #'zettel-workspace-test-spell--flyspell-word nil))
    (should-not queued)))

(ert-deftest zettel-workspace-test-spell-a-word-flyspell-skips-is-not-queued ()
  (zettel-workspace-test-spell--checking-later "wrold here" t
    ;; Act / Assert: not prose, so flyspell answered t before its cache
    (should (eq (zettel-workspace--spell-check-word-later #'zettel-workspace-test-spell--flyspell-word nil) t))
    (should-not queued)))

(ert-deftest zettel-workspace-test-spell-a-queued-word-loses-its-doubled-mark-only ()
  (zettel-workspace-test-spell--checking-later "wrold here" flyspell-word-cache-result
    ;; Arrange
    (zettel-workspace-test-spell--mark 1 6 'flyspell-duplicate)
    (zettel-workspace-test-spell--mark 1 6 'flyspell-incorrect)
    ;; Act
    (zettel-workspace--spell-check-word-later #'zettel-workspace-test-spell--flyspell-word nil)
    ;; Assert: the misspelling's mark is the answer's to clear
    (should (equal (zettel-workspace-test-spell--overlay-faces) '(flyspell-incorrect)))))

(ert-deftest zettel-workspace-test-spell-a-known-misspelling-is-flyspells-own ()
  (zettel-workspace-test-spell--checking-later "wrold here" 'marked
    ;; Act / Assert: KNOWN-MISSPELLING needs no exchange, so flyspell marks it
    (should (eq (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word nil t)
                'marked))
    (should-not queued)))

(ert-deftest zettel-workspace-test-spell-a-word-outside-a-composer-is-exchanged ()
  (zettel-workspace-test-spell--checking-later "wrold here" zettel-workspace--spell-exchange-word
    ;; Arrange
    (setq-local zettel-workspace--spell-composer nil)
    ;; Act / Assert: the bounded exchange ran, naming the word
    (should (equal (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word) "wrold"))
    (should-not queued)))

(ert-deftest zettel-workspace-test-spell-a-wait-while-queueing-a-word-is-fatal ()
  (zettel-workspace-test-spell--with-logging
    (let* ((proc (zettel-workspace-test-spell--fake-process))
           (ispell-process proc))
      (unwind-protect
          (zettel-workspace-test-spell--with-accept calls t
            (zettel-workspace-test-spell--checking-later "wrold here"
                (zettel-workspace-test-spell--bounded proc)
              ;; Act / Assert
              (should-error (zettel-workspace--spell-check-word-later
                             #'zettel-workspace-test-spell--flyspell-word nil))
              (should-not calls)
              (should-not queued)
              (let ((record (car (zettel-workspace-test-spell--records 'fatal))))
                (should (string-match-p "elisp.spell.later-waited .*word=\"wrold\" outcome=invariant-broken"
                                        (nth 1 record))))))
        (delete-process proc)))))

(ert-deftest zettel-workspace-test-spell-a-composers-word-goes-through-the-one-queue ()
  ;; Arrange: the typed word and the insertion share `zettel-workspace--spell-queue'
  (zettel-workspace-test-spell--checking-later "wrold here" flyspell-word-cache-result
    ;; Act
    (zettel-workspace--spell-guarded-word #'zettel-workspace-test-spell--flyspell-word)
    ;; Assert
    (should (= (length queued) 1))))

;; AN ANSWER CLEARS WHAT IT JUDGED CORRECT

(ert-deftest zettel-workspace-test-spell-marks-keeps-flyspell-overlays-of-the-face ()
  (with-temp-buffer
    ;; Arrange
    (insert "wrold here")
    (let ((incorrect (zettel-workspace-test-spell--mark 1 6 'flyspell-incorrect))
          (duplicate (zettel-workspace-test-spell--mark 1 6 'flyspell-duplicate))
          (other (make-overlay 1 6)))
      (overlay-put other 'face 'flyspell-incorrect)
      ;; Act / Assert: another overlay in the same face is not flyspell's
      (should (equal (zettel-workspace--spell-marks (list incorrect duplicate other) 'flyspell-incorrect)
                     (list incorrect)))
      (should (equal (zettel-workspace--spell-marks (list incorrect duplicate other) 'flyspell-duplicate)
                     (list duplicate))))))

(ert-deftest zettel-workspace-test-spell-both-mark-clearings-share-the-one-filter ()
  ;; Arrange: the word check and the answer both pick marks through the helper
  (let ((asked nil))
    (cl-letf (((symbol-function 'zettel-workspace--spell-marks)
               (lambda (_overlays face) (push face asked) nil)))
      (zettel-workspace-test-spell--checking-later "wrold here" flyspell-word-cache-result
        ;; Act
        (zettel-workspace--spell-check-word-later #'zettel-workspace-test-spell--flyspell-word nil)
        (zettel-workspace--spell-unmark-correct 1 11 "wrold here" nil)
        ;; Assert
        (should (equal (reverse asked) '(flyspell-duplicate flyspell-incorrect)))))))

(ert-deftest zettel-workspace-test-spell-checked-p-finds-a-whole-word ()
  (should (zettel-workspace--spell-checked-p "the" "say the word")))

(ert-deftest zettel-workspace-test-spell-checked-p-finds-a-word-at-either-end ()
  (should (zettel-workspace--spell-checked-p "the" "the"))
  (should (zettel-workspace--spell-checked-p "word" "the word")))

(ert-deftest zettel-workspace-test-spell-checked-p-ignores-a-word-inside-another ()
  (should-not (zettel-workspace--spell-checked-p "the" "other theme")))

(ert-deftest zettel-workspace-test-spell-checked-p-quotes-the-word ()
  (should-not (zettel-workspace--spell-checked-p "a.c" "abc")))

(ert-deftest zettel-workspace-test-spell-an-answer-clears-a-corrected-words-mark ()
  (zettel-workspace-test-spell--answering "say the word"
    ;; Arrange: the mark a misspelling left before it was corrected
    (zettel-workspace-test-spell--mark 5 8 'flyspell-incorrect)
    ;; Act
    (funcall answer t "\n")
    ;; Assert
    (should-not (funcall marks))))

(ert-deftest zettel-workspace-test-spell-an-answer-clears-a-mark-narrower-than-its-word ()
  (zettel-workspace-test-spell--answering "say the word"
    ;; Arrange: a mark that kept to \"th\" while the word was edited
    (zettel-workspace-test-spell--mark 5 7 'flyspell-incorrect)
    ;; Act
    (funcall answer t "\n")
    ;; Assert
    (should-not (funcall marks))))

(ert-deftest zettel-workspace-test-spell-an-answer-keeps-a-mark-on-a-word-it-did-not-check ()
  (zettel-workspace-test-spell--answering "say the word"
    ;; Arrange: the word became \"teh\" after the answered check was sent
    (goto-char 5) (delete-char 3) (insert "teh")
    (zettel-workspace-test-spell--mark 5 8 'flyspell-incorrect)
    ;; Act
    (funcall answer t "\n")
    ;; Assert
    (should (equal (funcall marks) '("teh")))))

(ert-deftest zettel-workspace-test-spell-an-answer-keeps-a-doubled-words-mark ()
  (zettel-workspace-test-spell--answering "the the word"
    ;; Arrange
    (zettel-workspace-test-spell--mark 5 8 'flyspell-duplicate)
    ;; Act
    (funcall answer t "\n")
    ;; Assert
    (should (equal (funcall marks) '("the")))))

(ert-deftest zettel-workspace-test-spell-an-answer-keeps-a-mark-outside-its-span ()
  (zettel-workspace-test-spell--answering "say the word"
    ;; Arrange
    (set-marker (cdr span) 4)
    (zettel-workspace-test-spell--mark 5 8 'flyspell-incorrect)
    ;; Act
    (funcall answer t "\n")
    ;; Assert
    (should (equal (funcall marks) '("the")))))

(ert-deftest zettel-workspace-test-spell-answers-in-either-order-agree ()
  (zettel-workspace-test-spell--answering "say teh"
    ;; Arrange: an older check saw \"teh\"; a newer one saw it corrected
    (let ((older answer))
      (goto-char 5) (delete-char 3) (insert "the")
      (zettel-workspace--spell-queue 5 8)
      (zettel-workspace--spell-check-pending-buffers)
      (let ((newer (cdr (nth 1 ran))))
        ;; Act: the newer answer lands first
        (funcall newer t "\n")
        (funcall older t "& teh 1 4: the\n\n")
        ;; Assert: \"teh\" no longer stands, so nothing is marked
        (should-not (funcall marks))))))

(ert-deftest zettel-workspace-test-spell-enable-routes-flyspells-words-to-the-queue ()
  (zettel-workspace-test-spell--with-cache cache
    (zettel-workspace-test-spell--install cache)
    (zettel-workspace-test-spell--with-logging
      (zettel-workspace-test-spell--enabling "/opt/bin/hunspell"
        (zettel-workspace-test--with-temp-buffer " *test-spell-composer*"
          ;; Act
          (zettel-workspace-spell-enable "ws")
          ;; Assert
          (should zettel-workspace--spell-composer))))))

(provide 'test-spell)

;;; test-spell.el ends here
