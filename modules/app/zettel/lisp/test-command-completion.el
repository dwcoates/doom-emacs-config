;;; test-command-completion.el --- ERT tests for command-completion.el -*- lexical-binding: t; -*-

;;; Commentary:

;; WHAT THIS GUARDS: that a word starting with `/' in the composer completes
;; against exactly the commands the workspace's runtime listed, names and
;; aliases alike; that the composer asks the daemon again each time a slash
;; is typed, so a skill added mid-session is offered; and that a refusal or
;; a daemon that never answers is logged and leaves the catalog in hand as
;; it stood.  `ListSlashCommands' is stubbed and answers synchronously, so
;; every arm is exercised with no daemon anywhere.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)
(require 'json)

;;;; ---- Fixtures ----

(defvar zettel-workspace-test-command-completion--requests nil
  "`ListSlashCommands' requests made, newest first.")

(defconst zettel-workspace-test-command-completion--catalog
  '((:name "merge-queue" :description "Land work on master" :argument-hint "<own|branch>" :aliases nil)
    (:name "usage" :description "Show plan usage" :argument-hint nil :aliases ("cost" "stats"))
    (:name "clear" :description nil :argument-hint nil :aliases nil))
  "A decoded catalog: one command with both facts, one with aliases, one bare.")

(defun zettel-workspace-test-command-completion--stated (commands)
  "A `ListSlashCommands' success answer stating COMMANDS."
  (list :arm :success
        :value (list :arm :stated :value (list :catalog (list :commands commands)))))

(defmacro zettel-workspace-test-command-completion--with (answer &rest body)
  "Run BODY in a composer owned by \"ws-1\" whose `ListSlashCommands' answers ANSWER.
ANSWER is `(:response PLIST)', `(:failure DETAIL)', or nil to answer nothing.
Nothing is taken yet, and a taken command reaches the fake composer
selections daemon (`zettel-workspace-test--with-composer-selections')."
  (declare (indent 1))
  `(with-temp-buffer
     (setq-local zettel-workspace--owning-workspace "ws-1")
     (let ((zettel-workspace-test-command-completion--requests nil)
           (answer ,answer))
       (cl-letf (((symbol-function 'zettel-workspace-host-ref)
                  (lambda (_ws) '(:id "id-1" :dir "/ws")))
                 ((symbol-function 'zettel-workspace-host-conn-or-primary)
                  (lambda (_ws) 'conn))
                 ((symbol-function 'zettel-workspace-rpc-list-slash-commands)
                  (lambda (_conn request &rest keys)
                    (push request zettel-workspace-test-command-completion--requests)
                    (pcase (car answer)
                      (:response (funcall (plist-get keys :on-response) (cadr answer)))
                      (:failure (funcall (plist-get keys :on-failure) (cadr answer)))))))
         (zettel-workspace-test--with-composer-selections nil
           ,@body)))))

(defun zettel-workspace-test-command-completion--type (text)
  "Insert TEXT at point as typed input."
  (insert text))

;;;; ---- The slash word at point ----

(ert-deftest zettel-workspace-test-command-completion-bounds-at-line-start ()
  "A slash word at the start of the line is found."
  (with-temp-buffer
    (insert "/merge")
    (should (equal (zettel-workspace--command-completion-bounds) '(1 . 7)))))

(ert-deftest zettel-workspace-test-command-completion-bounds-after-whitespace ()
  "A slash word after prose is found."
  (with-temp-buffer
    (insert "please run /mer")
    (should (equal (zettel-workspace--command-completion-bounds) '(12 . 16)))))

(ert-deftest zettel-workspace-test-command-completion-bounds-with-point-inside ()
  "Point inside a slash word finds the whole word."
  (with-temp-buffer
    (insert "/merge-queue now")
    (goto-char 4)
    (should (equal (zettel-workspace--command-completion-bounds) '(1 . 13)))))

(ert-deftest zettel-workspace-test-command-completion-bounds-ignore-a-mid-word-slash ()
  "A slash inside a word (a path) is not a slash word."
  (with-temp-buffer
    (insert "see lisp/input")
    (should-not (zettel-workspace--command-completion-bounds))))

(ert-deftest zettel-workspace-test-command-completion-bounds-ignore-plain-words ()
  "A word with no slash is not a slash word."
  (with-temp-buffer
    (insert "merge")
    (should-not (zettel-workspace--command-completion-bounds))))

(ert-deftest zettel-workspace-test-command-completion-bounds-ignore-whitespace ()
  "Point on whitespace is in no word."
  (with-temp-buffer
    (insert "/merge ")
    (should-not (zettel-workspace--command-completion-bounds))))

(ert-deftest zettel-workspace-test-command-completion-bounds-after-an-opening-paren ()
  "A slash word right after an opening paren starts at its slash."
  (with-temp-buffer
    (insert "see (/mer")
    (should (equal (zettel-workspace--command-completion-bounds) '(6 . 10)))))

(ert-deftest zettel-workspace-test-command-completion-bounds-after-opening-quotes ()
  "A slash word after several opening quotes and brackets starts at its slash."
  (with-temp-buffer
    (insert "[\"/mer")
    (should (equal (zettel-workspace--command-completion-bounds) '(3 . 7)))))

(ert-deftest zettel-workspace-test-command-completion-bounds-drop-trailing-punctuation ()
  "Trailing closing brackets and sentence punctuation are outside the word."
  (with-temp-buffer
    (insert "(/merge-queue).")
    (goto-char 5)
    (should (equal (zettel-workspace--command-completion-bounds) '(2 . 14)))))

(ert-deftest zettel-workspace-test-command-completion-bounds-keep-a-bare-slash-in-parens ()
  "A bare slash before a closing paren is a one-character slash word."
  (with-temp-buffer
    (insert "(/)")
    (goto-char 3)
    (should (equal (zettel-workspace--command-completion-bounds) '(2 . 3)))))

(ert-deftest zettel-workspace-test-command-completion-bounds-ignore-point-past-trailing-punctuation ()
  "Point after a slash word's trailing punctuation is not in the word."
  (with-temp-buffer
    (insert "(/mer)")
    (should-not (zettel-workspace--command-completion-bounds))))

(ert-deftest zettel-workspace-test-command-completion-bounds-ignore-point-on-opening-punctuation ()
  "Point before a slash word's opening punctuation is not in the word."
  (with-temp-buffer
    (insert "(/mer")
    (goto-char 1)
    (should-not (zettel-workspace--command-completion-bounds))))

(ert-deftest zettel-workspace-test-command-completion-bounds-ignore-a-slash-after-other-punctuation ()
  "A slash after punctuation that opens nothing (a relative path) is not a slash
word."
  (with-temp-buffer
    (insert "../mer")
    (should-not (zettel-workspace--command-completion-bounds))))

;;;; ---- Candidates ----

(ert-deftest zettel-workspace-test-command-completion-candidates-name-and-alias ()
  "Every command and every alias is offered, slashed, in the runtime's order."
  (should (equal (zettel-workspace--command-completion-candidates
                  zettel-workspace-test-command-completion--catalog)
                 '("/merge-queue" "/usage" "/cost" "/stats" "/clear"))))

(ert-deftest zettel-workspace-test-command-completion-candidates-empty-catalog ()
  "No catalog offers nothing."
  (should-not (zettel-workspace--command-completion-candidates nil)))

;;;; ---- The completion table's own category ----

(defun zettel-workspace-test-command-completion--answer (query table)
  "Return TABLE's `completion-all-completions' answer for QUERY, under the
table's own category and styles, as (BASE-SIZE . COMPLETIONS).
COMPLETIONS are unpropertized strings, relative to BASE-SIZE as the table
answered them."
  (let* ((metadata (completion-metadata query table nil))
         (all (completion-all-completions query table nil (length query) metadata))
         (last (last all))
         (base-size (or (cdr last) 0)))
    ;; `completion-all-completions' tacks the base-size onto the last cons,
    ;; making ALL an improper list; read it there, then drop it.
    (when last (setcdr last nil))
    (cons base-size (mapcar #'substring-no-properties all))))

(defun zettel-workspace-test-command-completion--words (query table)
  "Return the whole words a completion UI would leave for QUERY over TABLE.
A UI keeps QUERY's first BASE-SIZE characters and replaces the rest with
a completion, as company and `completion-at-point' both do."
  (let ((answer (zettel-workspace-test-command-completion--answer query table)))
    (mapcar (lambda (completion) (concat (substring query 0 (car answer)) completion))
            (cdr answer))))

(defun zettel-workspace-test-command-completion--all (query candidates)
  "Return the whole words QUERY completes to against CANDIDATES' table."
  (zettel-workspace-test-command-completion--words
   query (zettel-workspace--command-completion-table candidates)))

(ert-deftest zettel-workspace-test-command-completion-table-states-its-category ()
  "The table answers `metadata' with this capf's own category."
  (let ((table (zettel-workspace--command-completion-table '("/merge-queue"))))
    (should (equal (funcall table "" nil 'metadata)
                   `(metadata (category . ,zettel-workspace--command-completion-category))))))

(ert-deftest zettel-workspace-test-command-completion-category-default-is-substring-then-flex ()
  "The table's category is registered in `completion-category-defaults', not
in `completion-category-overrides', with the `substring' then `flex' styles."
  (should (equal (cdr (assq zettel-workspace--command-completion-category
                            completion-category-defaults))
                 '((styles substring flex basic))))
  (should-not (assq zettel-workspace--command-completion-category
                     completion-category-overrides)))

(ert-deftest zettel-workspace-test-command-completion-table-completes-a-substring ()
  "`/profile' completes to a candidate it names only as a substring."
  (should (equal (zettel-workspace-test-command-completion--all
                  "/profile" '("/zettel-profile"))
                 '("/zettel-profile"))))

(ert-deftest zettel-workspace-test-command-completion-table-completes-a-short-substring ()
  "`/prof' -- a shorter substring -- also completes to the same candidate."
  (should (equal (zettel-workspace-test-command-completion--all
                  "/prof" '("/zettel-profile"))
                 '("/zettel-profile"))))

(ert-deftest zettel-workspace-test-command-completion-table-still-completes-a-prefix ()
  "A plain prefix -- `/zettel-workspace-p' -- still completes under the substring
style."
  (should (equal (zettel-workspace-test-command-completion--all
                  "/zettel-workspace-p" '("/zettel-profile"))
                 '("/zettel-profile"))))

(ert-deftest zettel-workspace-test-command-completion-table-completes-an-alias-by-substring ()
  "An alias is offered by substring exactly as a name is."
  (should (equal (zettel-workspace-test-command-completion--all
                  "/sta" '("/usage" "/cost" "/stats"))
                 '("/stats"))))

(ert-deftest zettel-workspace-test-command-completion-table-completes-fuzzily ()
  "`/arinst' -- characters in order, not contiguous -- completes by the flex style."
  (should (equal (zettel-workspace-test-command-completion--all
                  "/arinst" '("/zettel-install" "/clear"))
                 '("/zettel-install"))))

(ert-deftest zettel-workspace-test-command-completion-table-substring-outranks-flex ()
  "A contiguous substring is answered by the substring style alone, without flex's
looser matches."
  (should (equal (zettel-workspace-test-command-completion--all
                  "/install" '("/zettel-install" "/i-n-s-t-a-l-l"))
                 '("/zettel-install"))))

;; A completion UI keeps the field's typed `/' -- outside the boundary --
;; and replaces only what follows it, so the table answers bare names.

(ert-deftest zettel-workspace-test-command-completion-table-answers-names-past-the-slash ()
  "All-completions of a slashed word answer bare names, past a one-character base."
  (should (equal (zettel-workspace-test-command-completion--answer
                  "/prof" (zettel-workspace--command-completion-table '("/zettel-profile")))
                 '(1 "zettel-profile"))))

(ert-deftest zettel-workspace-test-command-completion-table-answers-every-name-for-a-bare-slash ()
  "A bare `/' answers every name, bare, past a one-character base."
  (should (equal (zettel-workspace-test-command-completion--answer
                  "/" (zettel-workspace--command-completion-table '("/merge-queue" "/clear")))
                 '(1 "merge-queue" "clear"))))

(ert-deftest zettel-workspace-test-command-completion-table-tries-the-whole-slashed-word ()
  "Try-completion of a unique prefix answers the whole slashed word."
  (should (equal (try-completion
                  "/merge-q" (zettel-workspace--command-completion-table '("/merge-queue" "/clear")))
                 "/merge-queue")))

(ert-deftest zettel-workspace-test-command-completion-table-tests-the-whole-slashed-word ()
  "Test-completion accepts a whole slashed command."
  (should (test-completion
           "/clear" (zettel-workspace--command-completion-table '("/merge-queue" "/clear")))))

(ert-deftest zettel-workspace-test-command-completion-table-boundary-follows-the-slash ()
  "A slashed word's field starts after its `/'."
  (should (equal (completion-boundaries
                  "/me" (zettel-workspace--command-completion-table '("/merge-queue")) nil "")
                 '(1 . 0))))

(ert-deftest zettel-workspace-test-command-completion-table-no-match-is-empty ()
  "A string naming no candidate, by substring or prefix, completes to nothing."
  (should-not (zettel-workspace-test-command-completion--all
               "/zzz" '("/zettel-profile"))))

(ert-deftest zettel-workspace-test-command-completion-name-of-a-slashed-candidate ()
  "A slashed candidate names the command without its slash."
  (should (equal (zettel-workspace--command-completion-name "/merge-queue") "merge-queue")))

(ert-deftest zettel-workspace-test-command-completion-name-of-a-bare-candidate ()
  "A bare candidate, as a UI hands back past the slash, is its own name."
  (should (equal (zettel-workspace--command-completion-name "merge-queue") "merge-queue")))

(ert-deftest zettel-workspace-test-command-completion-entry-takes-either-form ()
  "The catalog entry is found by the slashed word and the bare name alike."
  (should (eq (zettel-workspace--command-completion-entry
               zettel-workspace-test-command-completion--catalog "/cost")
              (zettel-workspace--command-completion-entry
               zettel-workspace-test-command-completion--catalog "cost"))))

(ert-deftest zettel-workspace-test-command-completion-annotation-hint-and-description ()
  "The annotation is the argument hint, then the description."
  ;; Arrange: wide enough that the cut (tested below) plays no part.
  (let ((zettel-workspace-command-completion-annotation-width 100))
    ;; Act / Assert
    (should (equal (zettel-workspace--command-completion-annotation
                    zettel-workspace-test-command-completion--catalog "/merge-queue")
                   " <own|branch>  Land work on master"))))

(ert-deftest zettel-workspace-test-command-completion-annotation-of-an-alias ()
  "An alias is annotated with the command it names."
  (should (equal (zettel-workspace--command-completion-annotation
                  zettel-workspace-test-command-completion--catalog "/cost")
                 " Show plan usage")))

(ert-deftest zettel-workspace-test-command-completion-annotation-when-nothing-stated ()
  "A command stating neither fact is annotated with nothing."
  (should (equal (zettel-workspace--command-completion-annotation
                  zettel-workspace-test-command-completion--catalog "/clear")
                 "")))

(ert-deftest zettel-workspace-test-command-completion-description ()
  "The doc signature is the runtime's description."
  (should (equal (zettel-workspace--command-completion-description
                  zettel-workspace-test-command-completion--catalog "/usage")
                 "Show plan usage")))

(ert-deftest zettel-workspace-test-command-completion-description-absent ()
  "A command stating no description has no doc signature."
  (should-not (zettel-workspace--command-completion-description
               zettel-workspace-test-command-completion--catalog "/clear")))

;;;; ---- The annotation's width ----

(ert-deftest zettel-workspace-test-command-completion-annotation-is-cut-to-the-width ()
  "An annotation longer than the width is cut there, ending in an ellipsis."
  ;; Arrange
  (let ((zettel-workspace-command-completion-annotation-width 10)
        (catalog '((:name "x" :description "abcdefghijklmnop" :argument-hint nil :aliases nil))))
    ;; Act / Assert
    (should (equal (zettel-workspace--command-completion-annotation catalog "/x")
                   " abcdefghi…"))))

(ert-deftest zettel-workspace-test-command-completion-annotation-at-the-width-is-whole ()
  "An annotation exactly the width long is not cut."
  ;; Arrange
  (let ((zettel-workspace-command-completion-annotation-width 10)
        (catalog '((:name "x" :description "abcdefghij" :argument-hint nil :aliases nil))))
    ;; Act / Assert
    (should (equal (zettel-workspace--command-completion-annotation catalog "/x")
                   " abcdefghij"))))

(ert-deftest zettel-workspace-test-command-completion-annotation-width-defaults-to-25 ()
  "The default width is 25 columns."
  (should (= (default-value 'zettel-workspace-command-completion-annotation-width) 25)))

;;;; ---- Marking known commands ----

(defun zettel-workspace-test-command-completion--marked ()
  "Return the strings the current buffer marks as known commands, in order."
  (zettel-workspace-test--composer-marked 'zettel-workspace-command-completion-known))

(defmacro zettel-workspace-test-command-completion--marking (&rest body)
  "Run BODY in a buffer holding the fixture catalog and marking on change."
  (declare (indent 0))
  `(with-temp-buffer
     (setq zettel-workspace--command-completion-catalog zettel-workspace-test-command-completion--catalog)
     (add-hook 'after-change-functions #'zettel-workspace--command-completion-on-change nil t)
     ,@body))

(ert-deftest zettel-workspace-test-command-completion-mark-a-typed-known-command ()
  "A typed slash word naming a known command is marked with the known face."
  (zettel-workspace-test-command-completion--marking
    ;; Act
    (insert "please /merge-queue now")
    ;; Assert
    (should (equal (zettel-workspace-test-command-completion--marked) '("/merge-queue")))
    (should (eq (get-char-property 9 'face) 'zettel-workspace-composer-known))))

(ert-deftest zettel-workspace-test-command-completion-mark-an-alias ()
  "A slash word naming an alias is marked."
  (zettel-workspace-test-command-completion--marking
    ;; Act
    (insert "/cost")
    ;; Assert
    (should (equal (zettel-workspace-test-command-completion--marked) '("/cost")))))

(ert-deftest zettel-workspace-test-command-completion-mark-skips-an-unknown-word ()
  "A slash word naming no command is not marked."
  (zettel-workspace-test-command-completion--marking
    ;; Act
    (insert "/usr/local /nope")
    ;; Assert
    (should-not (zettel-workspace-test-command-completion--marked))))

(ert-deftest zettel-workspace-test-command-completion-mark-skips-a-mid-word-slash ()
  "A slash inside a word is not a slash word, even naming a command."
  (zettel-workspace-test-command-completion--marking
    ;; Act
    (insert "see a/usage")
    ;; Assert
    (should-not (zettel-workspace-test-command-completion--marked))))

(ert-deftest zettel-workspace-test-command-completion-mark-adjacent-words ()
  "Two known slash words separated by one space are both marked."
  (zettel-workspace-test-command-completion--marking
    ;; Act
    (insert "/usage /clear")
    ;; Assert
    (should (equal (zettel-workspace-test-command-completion--marked) '("/usage" "/clear")))))

(ert-deftest zettel-workspace-test-command-completion-mark-at-a-line-start ()
  "A known slash word starting a later line is marked."
  (zettel-workspace-test-command-completion--marking
    ;; Act
    (insert "first line\n/clear")
    ;; Assert
    (should (equal (zettel-workspace-test-command-completion--marked) '("/clear")))))

(ert-deftest zettel-workspace-test-command-completion-mark-inside-parens ()
  "A known slash word wrapped in parens is marked without the parens."
  (zettel-workspace-test-command-completion--marking
    ;; Act
    (insert "hello (/merge-queue) here")
    ;; Assert
    (should (equal (zettel-workspace-test-command-completion--marked) '("/merge-queue")))))

(ert-deftest zettel-workspace-test-command-completion-mark-before-a-period ()
  "A known slash word ending a sentence is marked without the period."
  (zettel-workspace-test-command-completion--marking
    ;; Act
    (insert "hello /merge-queue.")
    ;; Assert
    (should (equal (zettel-workspace-test-command-completion--marked) '("/merge-queue")))))

(ert-deftest zettel-workspace-test-command-completion-mark-inside-quotes ()
  "A known slash word in quotes followed by a comma is marked without them."
  (zettel-workspace-test-command-completion--marking
    ;; Act
    (insert "run \"/clear\", then")
    ;; Assert
    (should (equal (zettel-workspace-test-command-completion--marked) '("/clear")))))

(ert-deftest zettel-workspace-test-command-completion-mark-when-closing-punctuation-is-typed ()
  "Typing a closing paren after a known slash word keeps it marked."
  (zettel-workspace-test-command-completion--marking
    ;; Arrange
    (insert "(/usage")
    ;; Act
    (insert ")")
    ;; Assert
    (should (equal (zettel-workspace-test-command-completion--marked) '("/usage")))))

(ert-deftest zettel-workspace-test-command-completion-mark-skips-mid-word-closing-punctuation ()
  "A closing paren inside the run, not trailing it, keeps the word unknown."
  (zettel-workspace-test-command-completion--marking
    ;; Act
    (insert "/clear)x")
    ;; Assert
    (should-not (zettel-workspace-test-command-completion--marked))))

(ert-deftest zettel-workspace-test-command-completion-mark-is-removed-when-the-word-changes ()
  "Typing on past a known command unmarks the slash word."
  (zettel-workspace-test-command-completion--marking
    ;; Arrange
    (insert "/usage")
    ;; Act
    (insert "x")
    ;; Assert
    (should-not (zettel-workspace-test-command-completion--marked))))

(ert-deftest zettel-workspace-test-command-completion-mark-is-not-duplicated ()
  "Editing elsewhere on a marked line leaves exactly one mark."
  (zettel-workspace-test-command-completion--marking
    ;; Arrange
    (insert "/usage ")
    ;; Act
    (insert "more")
    ;; Assert
    (should (equal (zettel-workspace-test-command-completion--marked) '("/usage")))))

(ert-deftest zettel-workspace-test-command-completion-mark-without-a-catalog ()
  "With no catalog in hand nothing is marked."
  (with-temp-buffer
    (add-hook 'after-change-functions #'zettel-workspace--command-completion-on-change nil t)
    ;; Act
    (insert "/usage")
    ;; Assert
    (should-not (zettel-workspace-test-command-completion--marked))))

(ert-deftest zettel-workspace-test-command-completion-stated-catalog-marks-the-composer ()
  "Installing a stated catalog marks the known words already in the composer."
  (zettel-workspace-test-command-completion--with
      (list :response (zettel-workspace-test-command-completion--stated
                       zettel-workspace-test-command-completion--catalog))
    ;; Arrange
    (insert "run /merge-queue")
    ;; Act
    (zettel-workspace-command-completion-refresh "ws-1")
    ;; Assert
    (should (equal (zettel-workspace-test-command-completion--marked) '("/merge-queue")))))

(ert-deftest zettel-workspace-test-command-completion-unstated-unmarks-the-composer ()
  "An unstated answer removes every mark from the composer."
  (zettel-workspace-test-command-completion--with
      '(:response (:arm :success :value (:arm :unstated :value nil)))
    ;; Arrange
    (insert "run /merge-queue")
    (zettel-workspace--command-completion-install
     (current-buffer) zettel-workspace-test-command-completion--catalog)
    ;; Act
    (zettel-workspace-command-completion-refresh "ws-1")
    ;; Assert
    (should-not (zettel-workspace-test-command-completion--marked))))

;;;; ---- completion-at-point ----

(ert-deftest zettel-workspace-test-command-completion-capf-completes-from-the-catalog ()
  "A slash word completes over the stated catalog, deciding its own fall-through."
  (zettel-workspace-test-command-completion--with
      (list :response (zettel-workspace-test-command-completion--stated
                       zettel-workspace-test-command-completion--catalog))
    ;; Arrange
    (zettel-workspace-test-command-completion--type "/")
    (zettel-workspace-command-completion-at-point)
    (zettel-workspace-test-command-completion--type "me")
    ;; Act
    (let ((capf (zettel-workspace-command-completion-at-point)))
      ;; Assert
      (should (equal (list (nth 0 capf) (nth 1 capf)) '(1 4)))
      (should (equal (zettel-workspace-test-command-completion--words "/me" (nth 2 capf))
                     '("/merge-queue")))
      (should-not (plist-member (nthcdr 3 capf) :exclusive)))))

(ert-deftest zettel-workspace-test-command-completion-capf-offers-a-substring-past-the-wrapper ()
  "`/workspaces' offers `/zettel-workspaces' through Emacs's capf wrapper."
  (zettel-workspace-test-command-completion--with nil
    ;; Arrange
    (setq zettel-workspace--command-completion-catalog
          '((:name "zettel-workspaces" :description nil :argument-hint nil :aliases nil)))
    (setq zettel-workspace--command-completion-asked-at '(1 . 0))
    (zettel-workspace-test-command-completion--type "/workspaces")
    ;; Act
    (let ((capf (cdr (completion--capf-wrapper #'zettel-workspace-command-completion-at-point 'all))))
      ;; Assert
      (should (equal (zettel-workspace-test-command-completion--words "/workspaces" (nth 2 capf))
                     '("/zettel-workspaces"))))))

(ert-deftest zettel-workspace-test-command-completion-capf-is-nil-for-a-word-naming-nothing ()
  "A slash word the catalog matches nothing for falls through, as `/usr/local'
does."
  (zettel-workspace-test-command-completion--with nil
    ;; Arrange
    (setq zettel-workspace--command-completion-catalog zettel-workspace-test-command-completion--catalog)
    (setq zettel-workspace--command-completion-asked-at '(1 . 0))
    (zettel-workspace-test-command-completion--type "/usr/local")
    ;; Act / Assert
    (should-not (zettel-workspace-command-completion-at-point))))

(ert-deftest zettel-workspace-test-command-completion-capf-is-nil-without-a-catalog ()
  "A slash word in a composer with no catalog in hand falls through."
  (zettel-workspace-test-command-completion--with nil
    ;; Arrange
    (zettel-workspace-test-command-completion--type "/")
    ;; Act / Assert
    (should-not (zettel-workspace-command-completion-at-point))))

(ert-deftest zettel-workspace-test-command-completion-capf-completes-inside-parens ()
  "A slash word inside parens completes over its slash and name only."
  (zettel-workspace-test-command-completion--with
      (list :response (zettel-workspace-test-command-completion--stated
                       zettel-workspace-test-command-completion--catalog))
    ;; Arrange
    (zettel-workspace-test-command-completion--type "(/")
    (zettel-workspace-command-completion-at-point)
    (zettel-workspace-test-command-completion--type "me)")
    (backward-char)
    ;; Act
    (let ((capf (zettel-workspace-command-completion-at-point)))
      ;; Assert
      (should (equal (list (nth 0 capf) (nth 1 capf)) '(2 5)))
      (should (equal (zettel-workspace-test-command-completion--words "/me" (nth 2 capf))
                     '("/merge-queue"))))))

(ert-deftest zettel-workspace-test-command-completion-capf-inserts-one-slash ()
  "Completing a typed slash word, as a UI inserts past the base, leaves one `/'."
  (zettel-workspace-test-command-completion--with
      (list :response (zettel-workspace-test-command-completion--stated
                       zettel-workspace-test-command-completion--catalog))
    ;; Arrange
    (zettel-workspace-test-command-completion--type "/")
    (zettel-workspace-command-completion-at-point)
    (zettel-workspace-test-command-completion--type "erge")
    (let* ((capf (zettel-workspace-command-completion-at-point))
           (answer (zettel-workspace-test-command-completion--answer
                    (buffer-substring-no-properties (nth 0 capf) (nth 1 capf)) (nth 2 capf))))
      ;; Act
      (delete-region (+ (nth 0 capf) (car answer)) (nth 1 capf))
      (goto-char (+ (nth 0 capf) (car answer)))
      (insert (cadr answer))
      ;; Assert
      (should (equal (buffer-string) "/merge-queue")))))

(ert-deftest zettel-workspace-test-command-completion-at-point-inserts-one-slash ()
  "`completion-at-point' on a unique slash word completes it with one `/'."
  (zettel-workspace-test-command-completion--with
      (list :response (zettel-workspace-test-command-completion--stated
                       zettel-workspace-test-command-completion--catalog))
    ;; Arrange
    (setq-local completion-at-point-functions '(zettel-workspace-command-completion-at-point))
    (zettel-workspace-test-command-completion--type "/")
    (zettel-workspace-command-completion-at-point)
    (zettel-workspace-test-command-completion--type "merge-q")
    ;; Act
    (completion-at-point)
    ;; Assert
    (should (equal (buffer-string) "/merge-queue"))))

(ert-deftest zettel-workspace-test-command-completion-capf-is-nil-outside-a-slash-word ()
  "Outside a slash word the capf declines and asks nothing."
  (zettel-workspace-test-command-completion--with nil
    ;; Arrange
    (zettel-workspace-test-command-completion--type "hello")
    ;; Act / Assert
    (should-not (zettel-workspace-command-completion-at-point))
    (should-not zettel-workspace-test-command-completion--requests)))

(ert-deftest zettel-workspace-test-command-completion-capf-asks-on-a-typed-slash ()
  "Typing a slash asks the daemon, with the workspace's ref."
  (zettel-workspace-test-command-completion--with nil
    ;; Act
    (zettel-workspace-test-command-completion--type "/")
    (zettel-workspace-command-completion-at-point)
    ;; Assert
    (should (equal zettel-workspace-test-command-completion--requests
                   '((:workspace (:id "id-1" :dir "/ws")))))))

(ert-deftest zettel-workspace-test-command-completion-capf-asks-once-per-typed-slash ()
  "Repeated completion at the same typed slash asks once."
  (zettel-workspace-test-command-completion--with nil
    ;; Act
    (zettel-workspace-test-command-completion--type "/")
    (zettel-workspace-command-completion-at-point)
    (zettel-workspace-command-completion-at-point)
    ;; Assert
    (should (= (length zettel-workspace-test-command-completion--requests) 1))))

(ert-deftest zettel-workspace-test-command-completion-capf-does-not-ask-while-the-word-grows ()
  "Typing on past the slash asks nothing more."
  (zettel-workspace-test-command-completion--with nil
    ;; Act
    (zettel-workspace-test-command-completion--type "/")
    (zettel-workspace-command-completion-at-point)
    (zettel-workspace-test-command-completion--type "merge")
    (zettel-workspace-command-completion-at-point)
    ;; Assert
    (should (= (length zettel-workspace-test-command-completion--requests) 1))))

(ert-deftest zettel-workspace-test-command-completion-capf-asks-again-for-a-retyped-slash ()
  "A slash typed again at the same position, as after a send, asks again."
  (zettel-workspace-test-command-completion--with nil
    ;; Arrange
    (zettel-workspace-test-command-completion--type "/")
    (zettel-workspace-command-completion-at-point)
    (erase-buffer)
    ;; Act
    (zettel-workspace-test-command-completion--type "/")
    (zettel-workspace-command-completion-at-point)
    ;; Assert
    (should (= (length zettel-workspace-test-command-completion--requests) 2))))

(ert-deftest zettel-workspace-test-command-completion-capf-asks-for-a-pasted-word-when-never-asked ()
  "A composer that never asked asks for a slash word pasted whole."
  (zettel-workspace-test-command-completion--with nil
    ;; Arrange
    (zettel-workspace-test-command-completion--type "/merge")
    ;; Act
    (zettel-workspace-command-completion-at-point)
    ;; Assert
    (should (= (length zettel-workspace-test-command-completion--requests) 1))))

;;;; ---- Asking the daemon ----

(ert-deftest zettel-workspace-test-command-completion-stated-catalog-is-installed ()
  "A stated catalog becomes the composer's catalog."
  (zettel-workspace-test-command-completion--with
      (list :response (zettel-workspace-test-command-completion--stated
                       zettel-workspace-test-command-completion--catalog))
    ;; Act
    (zettel-workspace-command-completion-refresh "ws-1")
    ;; Assert
    (should (equal zettel-workspace--command-completion-catalog
                   zettel-workspace-test-command-completion--catalog))))

(ert-deftest zettel-workspace-test-command-completion-unstated-clears-the-catalog ()
  "An unstated answer leaves the composer offering nothing."
  (zettel-workspace-test-command-completion--with
      '(:response (:arm :success :value (:arm :unstated :value nil)))
    ;; Arrange
    (setq zettel-workspace--command-completion-catalog zettel-workspace-test-command-completion--catalog)
    ;; Act
    (zettel-workspace-command-completion-refresh "ws-1")
    ;; Assert
    (should-not zettel-workspace--command-completion-catalog)))

(ert-deftest zettel-workspace-test-command-completion-refusal-keeps-the-catalog ()
  "A refusal keeps the catalog in hand."
  (zettel-workspace-test-command-completion--with
      '(:response (:arm :error :value (:cause (:arm :unknown-workspace :value nil))))
    ;; Arrange
    (setq zettel-workspace--command-completion-catalog zettel-workspace-test-command-completion--catalog)
    (cl-letf (((symbol-function 'zettel-workspace-host-route-handover) (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--emit-warn) #'ignore))
      ;; Act
      (zettel-workspace-command-completion-refresh "ws-1"))
    ;; Assert
    (should (equal zettel-workspace--command-completion-catalog
                   zettel-workspace-test-command-completion--catalog))))

(ert-deftest zettel-workspace-test-command-completion-refusal-is-logged ()
  "A refusal that is not a handover is logged at WARN with its cause."
  (zettel-workspace-test-command-completion--with
      '(:response (:arm :error :value (:cause (:arm :unknown-workspace :value nil))))
    ;; Arrange
    (let ((warned nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-route-handover) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        ;; Act
        (zettel-workspace-command-completion-refresh "ws-1"))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "command-completion.refused.*unknown-workspace" m))
                       warned)))))

(ert-deftest zettel-workspace-test-command-completion-handover-refusal-is-routed ()
  "A handover arm is handed to host.el and not logged as a refusal."
  (zettel-workspace-test-command-completion--with
      '(:response (:arm :error :value (:cause (:arm :transferring-away :value (:address "a")))))
    ;; Arrange
    (let ((routed nil) (warned nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-route-handover)
                 (lambda (ws cause slug) (push (list ws cause slug) routed) t))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        ;; Act
        (zettel-workspace-command-completion-refresh "ws-1"))
      ;; Assert
      (should (equal routed '(("ws-1" (:arm :transferring-away :value (:address "a"))
                               "elisp.command-completion.handover-refusal"))))
      (should-not warned))))

(ert-deftest zettel-workspace-test-command-completion-transport-failure-is-logged ()
  "A daemon that never answered is logged at WARN and the catalog stands."
  (zettel-workspace-test-command-completion--with '(:failure (:kind :transport :message "down"))
    ;; Arrange
    (setq zettel-workspace--command-completion-catalog zettel-workspace-test-command-completion--catalog)
    (let ((warned nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        ;; Act
        (zettel-workspace-command-completion-refresh "ws-1"))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "command-completion.transport-failure.*down" m))
                       warned))
      (should (equal zettel-workspace--command-completion-catalog
                     zettel-workspace-test-command-completion--catalog)))))

(ert-deftest zettel-workspace-test-command-completion-unknown-catalog-arm-is-an-error ()
  "A success arm this file does not know is logged at ERROR and installs nothing."
  (zettel-workspace-test-command-completion--with
      '(:response (:arm :success :value (:arm :mystery :value nil)))
    ;; Arrange
    (setq zettel-workspace--command-completion-catalog zettel-workspace-test-command-completion--catalog)
    (let ((errors nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace-command-completion-refresh "ws-1"))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "unknown-catalog-arm.*:mystery" m)) errors))
      (should (equal zettel-workspace--command-completion-catalog
                     zettel-workspace-test-command-completion--catalog)))))

(ert-deftest zettel-workspace-test-command-completion-unknown-response-arm-is-an-error ()
  "A response arm this file does not know is logged at ERROR."
  (zettel-workspace-test-command-completion--with '(:response (:arm :accepted :value nil))
    ;; Arrange
    (let ((errors nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace-command-completion-refresh "ws-1"))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "unknown-response-arm.*:accepted" m)) errors)))))

(ert-deftest zettel-workspace-test-command-completion-answer-for-a-dead-composer-is-dropped ()
  "An answer arriving after the composer died touches no other buffer."
  (let ((dead (generate-new-buffer " *dead-composer*")))
    (kill-buffer dead)
    ;; Act / Assert: nothing signals, and nothing is installed here.
    (with-temp-buffer
      (zettel-workspace--command-completion-answered
       "ws-1" dead (zettel-workspace-test-command-completion--stated
                    zettel-workspace-test-command-completion--catalog))
      (should-not zettel-workspace--command-completion-catalog))))

(ert-deftest zettel-workspace-test-command-completion-no-ref-asks-nothing ()
  "A workspace the daemon has not registered asks nothing and logs why."
  (zettel-workspace-test-command-completion--with nil
    ;; Arrange
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace-command-completion-refresh "ws-1"))
      ;; Assert
      (should-not zettel-workspace-test-command-completion--requests)
      (should (cl-some (lambda (m) (string-match-p "refresh-skipped.*reason=no-ref" m)) logged)))))

(ert-deftest zettel-workspace-test-command-completion-no-connection-asks-nothing ()
  "No daemon connection asks nothing and logs why."
  (zettel-workspace-test-command-completion--with nil
    ;; Arrange
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-conn-or-primary) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace-command-completion-refresh "ws-1"))
      ;; Assert
      (should-not zettel-workspace-test-command-completion--requests)
      (should (cl-some (lambda (m) (string-match-p "refresh-skipped.*reason=no-connection" m))
                       logged)))))

;;;; ---- The cross-language slash word ----

;; The webapp marks the known commands of a drawn user prompt by the same rule
;; (webapp/src/feed/rows/known-commands.ts), read from
;; proto/vocab/slash-word.json.  This is the composer's corner of that
;; contract: its punctuation sets are the file's, and it marks every case of
;; the file as the file says.

(defconst zettel-workspace-test-command-completion--slash-word
  (let ((path (expand-file-name "../proto/vocab/slash-word.json"
                                (file-name-directory (or load-file-name buffer-file-name)))))
    (with-temp-buffer
      (insert-file-contents path)
      (let ((json-object-type 'alist)
            (json-array-type 'list)
            (json-key-type 'string))
        (json-read))))
  "The checked-in cross-language slash-word contract, decoded.")

(defun zettel-workspace-test-command-completion--slash-word (key)
  "Return the slash-word contract's KEY value."
  (cdr (assoc key zettel-workspace-test-command-completion--slash-word)))

(ert-deftest zettel-workspace-test-command-completion-opening-chars-are-the-contracts ()
  "The opening punctuation is the contract's."
  (should (equal zettel-workspace-sigil-word-opening-chars
                 (zettel-workspace-test-command-completion--slash-word "opening"))))

(ert-deftest zettel-workspace-test-command-completion-closing-chars-are-the-contracts ()
  "The closing punctuation is the contract's."
  (should (equal zettel-workspace-sigil-word-closing-chars
                 (zettel-workspace-test-command-completion--slash-word "closing"))))

(ert-deftest zettel-workspace-test-command-completion-marks-every-contract-case ()
  "Every case of the contract marks the words it names, in order."
  (dolist (case (zettel-workspace-test-command-completion--slash-word "cases"))
    (let ((text (cdr (assoc "text" case)))
          (known (cdr (assoc "known" case)))
          (marked (cdr (assoc "marked" case))))
      (with-temp-buffer
        ;; Arrange
        (setq zettel-workspace--command-completion-catalog
              (mapcar (lambda (name) (list :name name)) known))
        (insert text)
        ;; Act
        (zettel-workspace--command-completion-mark (point-min) (point-max))
        ;; Assert
        (should (equal (cons text (zettel-workspace-test-command-completion--marked))
                       (cons text marked)))))))


(ert-deftest zettel-workspace-test-command-completion-known-face-is-the-shared-purple ()
  "The known-command face wears the shared dark purple of render-colors.json."
  (should (equal (face-attribute 'zettel-workspace-command-completion-known :foreground nil 'default)
                 "#7d4bcf")))

;;;; ---- The order candidates are offered in ----

(defun zettel-workspace-test-command-completion--ordered (capf)
  "Every name CAPF offers for a bare slash, in its table's display order."
  (let* ((table (nth 2 capf))
         (sort (completion-metadata-get (completion-metadata "/" table nil)
                                        'display-sort-function)))
    (funcall sort (all-completions "/" table))))

(defmacro zettel-workspace-test-command-completion--ordering (mentioned &rest body)
  "Run BODY at a bare slash in a composer whose workspace MENTIONED those commands.
No candidate is taken before BODY runs."
  (declare (indent 1))
  `(zettel-workspace-test-command-completion--with nil
     (zettel-workspace-test--with-composer-selections nil
       (cl-letf (((symbol-function 'zettel-workspace-host-mentions)
                  (lambda (ws kind)
                    (should (equal ws "ws-1"))
                    (should (eq kind 'command))
                    ,mentioned)))
         (setq zettel-workspace--command-completion-catalog zettel-workspace-test-command-completion--catalog)
         (setq zettel-workspace--command-completion-asked-at '(1 . 0))
         (zettel-workspace-test-command-completion--type "/")
         ,@body))))

(ert-deftest zettel-workspace-test-command-completion-capf-keeps-the-runtimes-order ()
  "With nothing taken or mentioned, the runtime's order stands."
  (zettel-workspace-test-command-completion--ordering nil
    ;; Act / Assert
    (should (equal (zettel-workspace-test-command-completion--ordered
                    (zettel-workspace-command-completion-at-point))
                   '("merge-queue" "usage" "cost" "stats" "clear")))))

(ert-deftest zettel-workspace-test-command-completion-capf-offers-the-workspaces-mentions-first ()
  "A command the composer's workspace mentioned is offered first."
  (zettel-workspace-test-command-completion--ordering '("clear" "cost")
    ;; Act / Assert
    (should (equal (zettel-workspace-test-command-completion--ordered
                    (zettel-workspace-command-completion-at-point))
                   '("clear" "cost" "merge-queue" "usage" "stats")))))

(ert-deftest zettel-workspace-test-command-completion-capf-offers-a-taken-command-first ()
  "A command taken through the capf's exit function is then offered first."
  (zettel-workspace-test-command-completion--ordering '("clear")
    ;; Arrange
    (funcall (plist-get (nthcdr 3 (zettel-workspace-command-completion-at-point)) :exit-function)
             "usage" 'finished)
    ;; Act / Assert
    (should (equal (zettel-workspace-test-command-completion--ordered
                    (zettel-workspace-command-completion-at-point))
                   '("usage" "clear" "merge-queue" "cost" "stats")))))

(ert-deftest zettel-workspace-test-command-completion-capf-takes-a-slashed-candidate-by-name ()
  "A completion UI handing back the whole slashed word takes the command by name."
  (zettel-workspace-test-command-completion--ordering nil
    ;; Act
    (funcall (plist-get (nthcdr 3 (zettel-workspace-command-completion-at-point)) :exit-function)
             "/clear" 'sole)
    ;; Assert
    (should (equal zettel-workspace-test--composer-selection-reports
                   '((:selection (:arm :command :value (:name "clear"))))))))

(ert-deftest zettel-workspace-test-command-completion-capf-offers-the-latest-taken-match-first ()
  "After `/compact' is taken, `/co' offers `/compact' before `/autocompact'."
  (zettel-workspace-test-command-completion--with nil
    (zettel-workspace-test--with-composer-selections nil
      (cl-letf (((symbol-function 'zettel-workspace-host-mentions) (lambda (_ws _kind) nil)))
        ;; Arrange
        (setq zettel-workspace--command-completion-catalog
              '((:name "autocompact" :description nil :argument-hint nil :aliases nil)
                (:name "compact" :description nil :argument-hint nil :aliases nil)))
        (setq zettel-workspace--command-completion-asked-at '(1 . 0))
        (zettel-workspace-test-command-completion--type "/co")
        (funcall (plist-get (nthcdr 3 (zettel-workspace-command-completion-at-point)) :exit-function)
                 "compact" 'finished)
        ;; Act
        (let* ((table (nth 2 (zettel-workspace-command-completion-at-point)))
               (sort (completion-metadata-get (completion-metadata "/co" table nil)
                                              'display-sort-function))
               (matches (seq-filter (lambda (name) (string-match-p "co" name))
                                    (all-completions "/" table))))
          ;; Assert
          (should (equal (funcall sort matches)
                         '("compact" "autocompact"))))))))

(provide 'test-command-completion)
;;; test-command-completion.el ends here
