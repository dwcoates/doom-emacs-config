;;; test-workspace-completion.el --- ERT tests for workspace-completion.el -*- lexical-binding: t; -*-

;;; Commentary:

;; WHAT THIS GUARDS: that a word in the composer that begins a part of a
;; mention target's name completes to it, and only to the composer's own
;; workspace's mention targets; that a slash word is left to the command
;; completion; and that a word beginning no name falls through to the next
;; completion function.  The host's mention targets are stubbed, so no daemon
;; or host push is needed.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)

(defun zettel-workspace-test-workspace-completion--targets (workspaces)
  "Return WORKSPACES as `zettel-workspace-host-mention-targets' answers them.
Each of WORKSPACES is a name, in no stated repository, or (NAME REPOSITORY)."
  (mapcar (lambda (ws)
            (let ((name (if (consp ws) (car ws) ws)))
              (list :name name
                    :workspace (list :id (concat "id-" name) :dir (concat "/w/" name))
                    :repository (and (consp ws) (cadr ws)))))
          workspaces))

(defmacro zettel-workspace-test-workspace-completion--serving (workspaces &rest body)
  "Run BODY while \"ws-1\"'s mention targets are WORKSPACES, and no other's.
WORKSPACES is evaluated on every read, so BODY may change it."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace-host-mention-targets)
              (lambda (ws)
                (and (equal ws "ws-1")
                     (zettel-workspace-test-workspace-completion--targets ,workspaces)))))
     ,@body))

(defmacro zettel-workspace-test-workspace-completion--with (text workspaces &rest body)
  "Run BODY in a composer owned by \"ws-1\" holding TEXT, point at its end.
WORKSPACES are its mention targets, as
`zettel-workspace-test-workspace-completion--targets'
takes them."
  (declare (indent 2))
  `(with-temp-buffer
     (setq-local zettel-workspace--owning-workspace "ws-1")
     (insert ,text)
     (zettel-workspace-test-workspace-completion--serving ,workspaces
       ,@body)))

(defun zettel-workspace-test-workspace-completion--annotations (capf)
  "Every name CAPF's table holds, paired with its annotation, in its order."
  (let ((annotate (plist-get (nthcdr 3 capf) :annotation-function)))
    (mapcar (lambda (name) (cons name (funcall annotate name)))
            (zettel-workspace-test-workspace-completion--offered capf))))

(defun zettel-workspace-test-workspace-completion--offered (capf)
  "Every name CAPF's table holds, in its order."
  (all-completions "" (nth 2 capf)))

(ert-deftest zettel-workspace-test-workspace-completion-offers-the-names-a-word-begins ()
  "A word that begins an open workspace's name is completed over the names it
begins."
  (zettel-workspace-test-workspace-completion--with "please ask zettel-workspace-ski"
      '("zettel-workspace-skill-migration" "zettel-workspace-skins" "parser-fix")
    (let ((capf (zettel-workspace-workspace-completion-at-point)))
      (should (equal (buffer-substring (nth 0 capf) (nth 1 capf)) "zettel-workspace-ski"))
      (should (equal (sort (zettel-workspace-test-workspace-completion--offered capf) #'string<)
                     '("zettel-workspace-skill-migration" "zettel-workspace-skins"))))))

(ert-deftest zettel-workspace-test-workspace-completion-decides-its-own-fall-through ()
  "The completion carries no `:exclusive': its nil is the fall-through."
  (zettel-workspace-test-workspace-completion--with "zettel" '("zettel-workspace-skill-migration")
    (should-not (plist-member (nthcdr 3 (zettel-workspace-workspace-completion-at-point)) :exclusive))))

(ert-deftest zettel-workspace-test-workspace-completion-offers-a-name-a-later-part-begins ()
  "A word beginning a part past the name's first is completed to the name."
  (zettel-workspace-test-workspace-completion--with "skill" '("zettel-workspace-skill-migration" "parser-fix")
    (should (equal (zettel-workspace-test-workspace-completion--offered (zettel-workspace-workspace-completion-at-point))
                   '("zettel-workspace-skill-migration")))))

(ert-deftest zettel-workspace-test-workspace-completion-offers-a-word-spanning-parts ()
  "A word running across a separator, from a part's start, is completed."
  (zettel-workspace-test-workspace-completion--with "workspace-ski" '("zettel-workspace-skill-migration")
    (should (equal (zettel-workspace-test-workspace-completion--offered (zettel-workspace-workspace-completion-at-point))
                   '("zettel-workspace-skill-migration")))))

(ert-deftest zettel-workspace-test-workspace-completion-splits-at-underscore-and-dot ()
  "`_' and `.' split a name into parts as `-' does."
  (zettel-workspace-test-workspace-completion--with "two" '("one_two" "one.two" "onetwo")
    (should (equal (zettel-workspace-test-workspace-completion--offered (zettel-workspace-workspace-completion-at-point)) '("one_two" "one.two")))))

(ert-deftest zettel-workspace-test-workspace-completion-ignores-a-word-inside-a-part ()
  "A word inside a part, not at its start, offers nothing."
  (zettel-workspace-test-workspace-completion--with "on" '("zettel-workspace-skill-migration")
    (should-not (zettel-workspace-workspace-completion-at-point))))

(ert-deftest zettel-workspace-test-workspace-completion-offers-a-later-part-past-the-wrapper ()
  "A later part's match survives Emacs's capf wrapper, as company runs it."
  (zettel-workspace-test-workspace-completion--with "skill" '("zettel-workspace-skill-migration")
    (let ((capf (cdr (completion--capf-wrapper #'zettel-workspace-workspace-completion-at-point 'all))))
      (should (equal (all-completions "skill" (nth 2 capf)) nil))
      (should (equal (car (completion-all-completions
                           "skill" (nth 2 capf) nil 5
                           (completion-metadata "skill" (nth 2 capf) nil)))
                     "zettel-workspace-skill-migration")))))

(ert-deftest zettel-workspace-test-workspace-completion-table-states-its-category ()
  "The table names its own category, given the substring style."
  (let ((table (zettel-workspace--workspace-completion-table '("a"))))
    (should (eq (completion-metadata-get (completion-metadata "" table nil) 'category)
                'zettel-workspace-workspace-name))
    (should (equal (alist-get 'zettel-workspace-workspace-name completion-category-defaults)
                   '((styles substring basic))))))

(ert-deftest zettel-workspace-test-workspace-completion-offers-nothing-with-no-workspace-open ()
  "With no open workspace there is nothing to complete."
  (zettel-workspace-test-workspace-completion--with "zettel" nil
    (should-not (zettel-workspace-workspace-completion-at-point))))

(ert-deftest zettel-workspace-test-workspace-completion-leaves-a-slash-word-alone ()
  "A word that is part of a slash word is the command completion's."
  (zettel-workspace-test-workspace-completion--with "/zettel" '("zettel-workspace-skill-migration")
    (should-not (zettel-workspace-workspace-completion-at-point))))

(ert-deftest zettel-workspace-test-workspace-completion-leaves-a-hash-word-alone ()
  "A word that is part of a hash word is the Slack channels' completion's."
  (zettel-workspace-test-workspace-completion--with "#zettel" '("zettel-workspace-skill-migration")
    (should-not (zettel-workspace-workspace-completion-at-point))))

(ert-deftest zettel-workspace-test-workspace-completion-offers-nothing-outside-a-word ()
  "Point after whitespace is in no name word."
  (zettel-workspace-test-workspace-completion--with "agent " '("zettel-workspace-skill-migration")
    (should-not (zettel-workspace-workspace-completion-at-point))))

(ert-deftest zettel-workspace-test-workspace-completion-bounds-stop-at-punctuation ()
  "A name word ends at punctuation names are not made of."
  (zettel-workspace-test-workspace-completion--with "(zettel" '("zettel-workspace-skill-migration")
    (let ((capf (zettel-workspace-workspace-completion-at-point)))
      (should (equal (buffer-substring (nth 0 capf) (nth 1 capf)) "zettel")))))

(ert-deftest zettel-workspace-test-workspace-completion-annotates-each-name-with-its-repository ()
  "Each offered name's annotation is its repository, in a column past the longest
name."
  (zettel-workspace-test-workspace-completion--with "fix"
      '(("fix-a" "doom") ("fix-longer" "learn"))
    (should (equal (mapcar (lambda (pair) (cons (car pair) (substring-no-properties (cdr pair))))
                           (zettel-workspace-test-workspace-completion--annotations
                            (zettel-workspace-workspace-completion-at-point)))
                   '(("fix-a" . "       doom") ("fix-longer" . "  learn"))))))

(ert-deftest zettel-workspace-test-workspace-completion-aligns-past-the-offered-names-only ()
  "The column is measured over the names offered, not every open workspace."
  (zettel-workspace-test-workspace-completion--with "fix"
      '(("fix" "doom") ("a-much-longer-unoffered-name" "learn"))
    (should (equal (substring-no-properties
                    (cdar (zettel-workspace-test-workspace-completion--annotations
                           (zettel-workspace-workspace-completion-at-point))))
                   "  doom"))))

(ert-deftest zettel-workspace-test-workspace-completion-draws-the-repository-dimmer ()
  "The repository is drawn in its own face, which inherits `shadow'."
  (zettel-workspace-test-workspace-completion--with "fix" '(("fix" "doom"))
    (let ((annotation (cdar (zettel-workspace-test-workspace-completion--annotations
                             (zettel-workspace-workspace-completion-at-point)))))
      (should (eq (get-text-property (string-search "doom" annotation) 'face annotation)
                  'zettel-workspace-workspace-completion-repository))
      (should (eq (face-attribute 'zettel-workspace-workspace-completion-repository :inherit)
                  'shadow)))))

(ert-deftest zettel-workspace-test-workspace-completion-annotates-nothing-for-an-unstated-repository ()
  "A name whose repository the daemon did not state is annotated with nothing."
  (zettel-workspace-test-workspace-completion--with "fix" '("fix")
    (should (equal (zettel-workspace-test-workspace-completion--annotations
                    (zettel-workspace-workspace-completion-at-point))
                   '(("fix" . ""))))))

(ert-deftest zettel-workspace-test-workspace-completion-is-a-composer-completion ()
  "The composer installs the completion beside the slash-command one."
  (with-temp-buffer
    (zettel-workspace-input-mode)
    (should (memq #'zettel-workspace-workspace-completion-at-point completion-at-point-functions))
    (should (memq #'zettel-workspace-command-completion-at-point completion-at-point-functions))))

;;;; ---- Marking open workspaces' names ----

(defun zettel-workspace-test-workspace-completion--marked ()
  "Return the strings the current buffer marks as open workspaces' names, in order."
  (zettel-workspace-test--composer-marked 'zettel-workspace-workspace-completion-known))

(defmacro zettel-workspace-test-workspace-completion--marking (names &rest body)
  "Run BODY in \"ws-1\"'s composer marking on change, NAMES its mention targets."
  (declare (indent 1))
  `(with-temp-buffer
     (setq-local zettel-workspace--owning-workspace "ws-1")
     (zettel-workspace-test-workspace-completion--serving ,names
       (add-hook 'after-change-functions #'zettel-workspace--workspace-completion-on-change nil t)
       ,@body)))

(ert-deftest zettel-workspace-test-workspace-completion-mark-a-typed-open-name ()
  "A typed word naming an open workspace is marked."
  (zettel-workspace-test-workspace-completion--marking '("parser-fix" "other")
    ;; Act
    (insert "ask parser-fix now")
    ;; Assert
    (should (equal (zettel-workspace-test-workspace-completion--marked) '("parser-fix")))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-wears-the-known-commands-face ()
  "A marked workspace name wears the very face a known slash command wears."
  (zettel-workspace-test-workspace-completion--marking '("parser-fix")
    ;; Arrange
    (setq zettel-workspace--command-completion-catalog
          '((:name "merge-queue" :aliases nil :description nil :argument-hint nil)))
    (add-hook 'after-change-functions #'zettel-workspace--command-completion-on-change nil t)
    ;; Act
    (insert "/merge-queue parser-fix")
    ;; Assert
    (should (eq (get-char-property 2 'face) 'zettel-workspace-composer-known))
    (should (eq (get-char-property 15 'face) (get-char-property 2 'face)))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-skips-a-part-of-a-name ()
  "A word that only begins an open workspace's name is not marked."
  (zettel-workspace-test-workspace-completion--marking '("parser-fix")
    ;; Act
    (insert "ask parser now")
    ;; Assert
    (should-not (zettel-workspace-test-workspace-completion--marked))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-skips-a-longer-word ()
  "A word an open workspace's name is only part of is not marked."
  (zettel-workspace-test-workspace-completion--marking '("parser-fix")
    ;; Act
    (insert "ask parser-fix-two now")
    ;; Assert
    (should-not (zettel-workspace-test-workspace-completion--marked))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-skips-a-closed-name ()
  "A word naming no open workspace is not marked."
  (zettel-workspace-test-workspace-completion--marking '()
    ;; Act
    (insert "ask parser-fix now")
    ;; Assert
    (should-not (zettel-workspace-test-workspace-completion--marked))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-skips-a-slash-word ()
  "A name inside a slash word is the command completion's, never marked here."
  (zettel-workspace-test-workspace-completion--marking '("parser-fix")
    ;; Act
    (insert "run /parser-fix now")
    ;; Assert
    (should-not (zettel-workspace-test-workspace-completion--marked))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-skips-a-hash-word ()
  "A name inside a hash word is the Slack channels' completion's, never marked
here."
  (zettel-workspace-test-workspace-completion--marking '("parser-fix")
    ;; Act
    (insert "ask in #parser-fix now")
    ;; Assert
    (should-not (zettel-workspace-test-workspace-completion--marked))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-before-a-period ()
  "A name ending a sentence is marked without the period."
  (zettel-workspace-test-workspace-completion--marking '("parser-fix")
    ;; Act
    (insert "ask parser-fix.")
    ;; Assert
    (should (equal (zettel-workspace-test-workspace-completion--marked) '("parser-fix")))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-a-name-ending-in-a-period ()
  "A name that itself ends in a period is marked whole."
  (zettel-workspace-test-workspace-completion--marking '("v1." "v1")
    ;; Act
    (insert "ask v1.")
    ;; Assert
    (should (equal (zettel-workspace-test-workspace-completion--marked) '("v1.")))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-skips-bare-periods ()
  "A run of periods alone names nothing, even past the trailing-period trim."
  (zettel-workspace-test-workspace-completion--marking '("parser-fix")
    ;; Act
    (insert "wait...")
    ;; Assert
    (should-not (zettel-workspace-test-workspace-completion--marked))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-inside-parens ()
  "A name wrapped in parens is marked without them."
  (zettel-workspace-test-workspace-completion--marking '("parser-fix")
    ;; Act
    (insert "(parser-fix)")
    ;; Assert
    (should (equal (zettel-workspace-test-workspace-completion--marked) '("parser-fix")))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-is-removed-when-the-word-changes ()
  "Typing on past an open workspace's name unmarks it."
  (zettel-workspace-test-workspace-completion--marking '("parser-fix")
    ;; Arrange
    (insert "parser-fix")
    ;; Act
    (insert "es")
    ;; Assert
    (should-not (zettel-workspace-test-workspace-completion--marked))))

(defmacro zettel-workspace-test-workspace-completion--composer (text names &rest body)
  "Run BODY in \"ws-1\"'s one composer, holding TEXT, NAMES (a place) its targets."
  (declare (indent 2))
  `(with-temp-buffer
     (setq-local zettel-workspace--owning-workspace "ws-1")
     (insert ,text)
     (let ((composer (current-buffer)))
       (zettel-workspace-test-workspace-completion--serving ,names
         (cl-letf (((symbol-function 'zettel-workspace--input-composers) (lambda () (list composer))))
           ,@body)))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-composers-marks-a-new-target ()
  "A mention targets push that adds a name marks it in the workspace's composer."
  (zettel-workspace-test-workspace-completion--composer "ask parser-fix" '("parser-fix")
    ;; Act
    (zettel-workspace--workspace-completion-mark-composers "ws-1")
    ;; Assert
    (should (equal (zettel-workspace-test-workspace-completion--marked) '("parser-fix")))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-composers-unmarks-a-dropped-target ()
  "A mention targets push that drops a name unmarks it in the workspace's composer."
  (let ((names '("parser-fix")))
    (zettel-workspace-test-workspace-completion--composer "ask parser-fix" names
      ;; Arrange
      (zettel-workspace--workspace-completion-mark-composers "ws-1")
      (setq names '())
      ;; Act
      (zettel-workspace--workspace-completion-mark-composers "ws-1")
      ;; Assert
      (should-not (zettel-workspace-test-workspace-completion--marked)))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-composers-leaves-another-workspaces-composer ()
  "Another workspace's mention targets push leaves this composer's marks alone."
  (let ((names '("parser-fix")))
    (zettel-workspace-test-workspace-completion--composer "ask parser-fix" names
      ;; Arrange
      (zettel-workspace--workspace-completion-mark-composers "ws-1")
      (setq names '())
      ;; Act
      (zettel-workspace--workspace-completion-mark-composers "ws-2")
      ;; Assert
      (should (equal (zettel-workspace-test-workspace-completion--marked) '("parser-fix"))))))

(ert-deftest zettel-workspace-test-workspace-completion-mark-composers-is-on-the-mention-targets-hook ()
  "The re-mark runs on every mention targets push."
  (should (memq #'zettel-workspace--workspace-completion-mark-composers
                (default-value 'zettel-workspace-host-mention-targets-functions))))

(ert-deftest zettel-workspace-test-workspace-completion-marks-nothing-outside-a-composer ()
  "A buffer no workspace owns marks no name, whatever any workspace's targets are."
  (with-temp-buffer
    (zettel-workspace-test-workspace-completion--serving '("parser-fix")
      (add-hook 'after-change-functions #'zettel-workspace--workspace-completion-on-change nil t)
      ;; Act
      (insert "ask parser-fix")
      ;; Assert
      (should-not (zettel-workspace-test-workspace-completion--marked)))))

;;;; ---- The order names are offered in ----

(defun zettel-workspace-test-workspace-completion--ordered (capf)
  "Every name CAPF's table holds, in its display order."
  (let* ((table (nth 2 capf))
         (sort (completion-metadata-get (completion-metadata "" table nil)
                                        'display-sort-function)))
    (funcall sort (all-completions "" table))))

(defmacro zettel-workspace-test-workspace-completion--ordering (mentioned &rest body)
  "Run BODY completing `agent-' among open workspaces, MENTIONED by the composer's.
No name is taken before BODY runs."
  (declare (indent 1))
  `(zettel-workspace-test-workspace-completion--with "agent-"
       '("agent-a" "agent-b" "agent-c")
     (zettel-workspace-test--with-composer-selections nil
       (cl-letf (((symbol-function 'zettel-workspace-host-mentions)
                  (lambda (ws kind)
                    (should (equal ws "ws-1"))
                    (should (eq kind 'workspace))
                    ,mentioned)))
         ,@body))))

(ert-deftest zettel-workspace-test-workspace-completion-offers-nothing-outside-a-composer ()
  "A buffer no workspace owns is no composer, so it completes no name."
  (with-temp-buffer
    (insert "agent-")
    (cl-letf (((symbol-function 'zettel-workspace-host-mention-targets)
               (lambda (_ws) (zettel-workspace-test-workspace-completion--targets '("agent-a")))))
      ;; Act / Assert
      (should-not (zettel-workspace-workspace-completion-at-point)))))

(ert-deftest zettel-workspace-test-workspace-completion-offers-the-workspaces-mentions-first ()
  "A name the composer's workspace mentioned is offered first, newest first."
  (zettel-workspace-test-workspace-completion--ordering '("agent-c" "agent-b")
    ;; Act
    (let ((offered (zettel-workspace-test-workspace-completion--ordered
                    (zettel-workspace-workspace-completion-at-point))))
      ;; Assert
      (should (equal (seq-take offered 2) '("agent-c" "agent-b"))))))

(ert-deftest zettel-workspace-test-workspace-completion-offers-a-taken-name-first ()
  "A name taken through the capf's exit function is then offered first."
  (zettel-workspace-test-workspace-completion--ordering '("agent-c")
    ;; Arrange
    (funcall (plist-get (nthcdr 3 (zettel-workspace-workspace-completion-at-point)) :exit-function)
             "agent-a" 'finished)
    ;; Act
    (let ((offered (zettel-workspace-test-workspace-completion--ordered
                    (zettel-workspace-workspace-completion-at-point))))
      ;; Assert
      (should (equal (seq-take offered 2) '("agent-a" "agent-c"))))))

(provide 'test-workspace-completion)
;;; test-workspace-completion.el ends here
