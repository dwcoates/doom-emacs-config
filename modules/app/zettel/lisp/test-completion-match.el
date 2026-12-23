;;; test-completion-match.el --- ERT tests for completion-match.el -*- lexical-binding: t; -*-

;;; Commentary:

;; WHAT THIS GUARDS: that a composer completion answers exactly when its own
;; table's styles match the text typed, and nil otherwise, so a match past a
;; name's prefix survives Emacs's capf wrapper; and that both composer
;; completions answer through that one decision.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)

(defconst zettel-workspace-test-completion-match--category 'zettel-workspace-test-completion-match
  "A category of the tests' own, given the `substring' style below.")

(add-to-list 'completion-category-defaults
             (list zettel-workspace-test-completion-match--category '(styles substring)))

(defun zettel-workspace-test-completion-match--table (names)
  "A completion table over NAMES in the tests' substring category."
  (zettel-workspace-completion-match-table zettel-workspace-test-completion-match--category names))

(ert-deftest zettel-workspace-test-completion-match-table-names-its-category ()
  "The table answers `metadata' with the category it was made with."
  ;; Act / Assert
  (should (eq (completion-metadata-get
               (completion-metadata "" (zettel-workspace-test-completion-match--table '("a")) nil)
               'category)
              zettel-workspace-test-completion-match--category)))

(ert-deftest zettel-workspace-test-completion-match-table-completes-a-list ()
  "Over a list, every other action completes the list."
  ;; Arrange
  (let ((table (zettel-workspace-test-completion-match--table '("alpha" "beta"))))
    ;; Act / Assert
    (should (equal (all-completions "al" table) '("alpha")))
    (should (equal (try-completion "be" table) "beta"))))

(ert-deftest zettel-workspace-test-completion-match-table-delegates-to-a-function ()
  "Over a completion function, every other action is the function's."
  ;; Arrange
  (let* ((seen nil)
         (table (zettel-workspace-completion-match-table
                 'any (lambda (string _predicate action) (push (list string action) seen) '("x")))))
    ;; Act
    (let ((answer (all-completions "s" table)))
      ;; Assert
      (should (equal answer '("x")))
      (should (equal seen '(("s" t)))))))

(ert-deftest zettel-workspace-test-completion-match-both-composer-tables-are-made-by-it ()
  "The slash-command and workspace-name tables are both made by the helper."
  ;; Arrange
  (let ((categories nil))
    (cl-letf (((symbol-function 'zettel-workspace-completion-match-table)
               (lambda (category _collection &optional _sort) (push category categories) 'table)))
      ;; Act
      (zettel-workspace--command-completion-table '("/a"))
      (zettel-workspace--workspace-completion-table '("a"))
      ;; Assert
      (should (equal categories '(zettel-workspace-workspace-name zettel-workspace-slash-command))))))

(ert-deftest zettel-workspace-test-completion-match-both-composer-tables-carry-their-sort ()
  "Both composer tables hand the helper the order they were given, unchanged."
  ;; Arrange
  (let ((sorts nil))
    (cl-letf (((symbol-function 'zettel-workspace-completion-match-table)
               (lambda (_category _collection &optional sort) (push sort sorts) 'table)))
      ;; Act
      (zettel-workspace--command-completion-table '("/a") 'command-sort)
      (zettel-workspace--workspace-completion-table '("a") 'workspace-sort)
      ;; Assert
      (should (equal sorts '(workspace-sort command-sort))))))

(ert-deftest zettel-workspace-test-completion-match-table-carries-its-sort ()
  "A table made with a sort answers it as both its display and cycle sort."
  ;; Arrange
  (let* ((sort (lambda (candidates) (reverse candidates)))
         (metadata (completion-metadata
                    "" (zettel-workspace-completion-match-table
                        zettel-workspace-test-completion-match--category '("a" "b") sort)
                    nil)))
    ;; Act / Assert
    (should (eq (completion-metadata-get metadata 'display-sort-function) sort))
    (should (eq (completion-metadata-get metadata 'cycle-sort-function) sort))))

(ert-deftest zettel-workspace-test-completion-match-table-without-a-sort-states-none ()
  "A table made with no sort leaves the completion UI's own order."
  ;; Arrange
  (let ((metadata (completion-metadata "" (zettel-workspace-test-completion-match--table '("a")) nil)))
    ;; Act / Assert
    (should-not (completion-metadata-get metadata 'display-sort-function))
    (should-not (completion-metadata-get metadata 'cycle-sort-function))))

(ert-deftest zettel-workspace-test-completion-match-p-follows-the-tables-styles ()
  "A substring the table's own style matches is a match."
  ;; Arrange
  (let ((table (zettel-workspace-test-completion-match--table '("zettel-workspaces"))))
    ;; Act / Assert
    (should (zettel-workspace-completion-match-p "workspaces" table))))

(ert-deftest zettel-workspace-test-completion-match-p-is-nil-for-no-match ()
  "Text no candidate holds is no match."
  ;; Arrange
  (let ((table (zettel-workspace-test-completion-match--table '("zettel-workspaces"))))
    ;; Act / Assert
    (should-not (zettel-workspace-completion-match-p "zzz" table))))

(ert-deftest zettel-workspace-test-completion-match-p-is-nil-for-no-candidates ()
  "A table with no candidates matches nothing, not even empty text."
  ;; Act / Assert
  (should-not (zettel-workspace-completion-match-p "" (zettel-workspace-test-completion-match--table nil))))

(ert-deftest zettel-workspace-test-completion-match-capf-answers-a-match ()
  "A match answers BEG END TABLE and the props, with no `:exclusive'."
  (with-temp-buffer
    ;; Arrange
    (insert "ask workspaces")
    (let ((table (zettel-workspace-test-completion-match--table '("zettel-workspaces"))))
      ;; Act
      (let ((capf (zettel-workspace-completion-match-capf 5 15 table :annotation-function #'ignore)))
        ;; Assert
        (should (equal capf (list 5 15 table :annotation-function #'ignore)))))))

(ert-deftest zettel-workspace-test-completion-match-capf-reads-the-text-up-to-point ()
  "The text matched runs from BEG to point, not to END."
  (with-temp-buffer
    ;; Arrange
    (insert "workzzz")
    (goto-char 5)
    ;; Act / Assert
    (should (zettel-workspace-completion-match-capf
             1 8 (zettel-workspace-test-completion-match--table '("zettel-workspaces"))))))

(ert-deftest zettel-workspace-test-completion-match-capf-is-nil-for-no-match ()
  "No match answers nil, the fall-through to the next completion function."
  (with-temp-buffer
    ;; Arrange
    (insert "zzz")
    ;; Act / Assert
    (should-not (zettel-workspace-completion-match-capf
                 1 4 (zettel-workspace-test-completion-match--table '("zettel-workspaces"))))))

(ert-deftest zettel-workspace-test-completion-match-capf-refuses-exclusive ()
  "A caller passing `:exclusive' fails hard: the helper owns the fall-through."
  (with-temp-buffer
    ;; Arrange
    (insert "work")
    ;; Act / Assert
    (should-error (zettel-workspace-completion-match-capf
                   1 5 (zettel-workspace-test-completion-match--table '("workspaces"))
                   :exclusive 'no))))

(ert-deftest zettel-workspace-test-completion-match-capf-survives-the-capf-wrapper ()
  "A substring match is kept by Emacs's capf wrapper, as company runs it."
  (with-temp-buffer
    ;; Arrange
    (insert "workspaces")
    (let ((fun (lambda ()
                 (zettel-workspace-completion-match-capf
                  1 11 (zettel-workspace-test-completion-match--table '("zettel-workspaces"))))))
      ;; Act / Assert
      (should (completion--capf-wrapper fun 'all)))))

(ert-deftest zettel-workspace-test-completion-match-both-composer-completions-answer-through-it ()
  "The slash-command and workspace-name capfs both answer through the helper."
  (with-temp-buffer
    ;; Arrange
    (setq-local zettel-workspace--owning-workspace "ws-1")
    (setq-local zettel-workspace--command-completion-asked-at '(1 . 0))
    (let ((callers nil))
      (cl-letf (((symbol-function 'zettel-workspace-completion-match-capf)
                 (lambda (&rest _) (push 'called callers) 'answer))
                ((symbol-function 'zettel-workspace-host-mention-targets)
                 (lambda (_ws) '((:name "zettel-workspaces" :workspace (:id "w" :dir "/w")
                                  :repository "doom")))))
        ;; Act
        (insert "/work")
        (let ((command (zettel-workspace-command-completion-at-point)))
          (erase-buffer)
          (insert "work")
          (let ((workspace (zettel-workspace-workspace-completion-at-point)))
            ;; Assert
            (should (eq command 'answer))
            (should (eq workspace 'answer))
            (should (= (length callers) 2))))))))

;;;; ---- Part-start matching ----

(ert-deftest zettel-workspace-test-completion-match-part-starts-match-a-names-start ()
  "A word matches a name it begins."
  (should (equal (zettel-workspace-completion-match-part-starts "par" '("parser-migration" "x") "-_.")
                 '("parser-migration"))))

(ert-deftest zettel-workspace-test-completion-match-part-starts-match-after-a-separator ()
  "A word matches a name one of whose parts it begins, in the names' order."
  (should (equal (zettel-workspace-completion-match-part-starts
                  "mig" '("db.migrate" "parser-migration" "team_mig") "-_.")
                 '("db.migrate" "parser-migration" "team_mig"))))

(ert-deftest zettel-workspace-test-completion-match-part-starts-skip-a-mid-part-match ()
  "A word inside a part, at no part's start, matches nothing."
  (should-not (zettel-workspace-completion-match-part-starts "on" '("parser-migration") "-_.")))

(ert-deftest zettel-workspace-test-completion-match-part-starts-quote-the-word ()
  "A word's regexp characters match only themselves."
  (should-not (zettel-workspace-completion-match-part-starts "a." '("ab") "-")))

(ert-deftest zettel-workspace-test-completion-match-every-part-start-completion-matches-through-it ()
  "Every completion matching at a name part's start narrows through the helper."
  ;; Arrange
  (let ((calls nil))
    (cl-letf (((symbol-function 'zettel-workspace-completion-match-part-starts)
               (lambda (word _names separators) (push (cons word separators) calls) nil)))
      ;; Act
      (zettel-workspace--workspace-completion-matches "w" '("w"))
      (zettel-workspace--slack-channel-completion-candidates "c" '((:name "c")))
      ;; Assert
      (should (equal calls `(("c" . ,zettel-workspace--slack-channel-completion-separators)
                             ("w" . ,zettel-workspace--workspace-completion-separators)))))))

(provide 'test-completion-match)
;;; test-completion-match.el ends here
