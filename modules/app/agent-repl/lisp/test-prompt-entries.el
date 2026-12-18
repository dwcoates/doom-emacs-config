;;; test-prompt-entries.el --- ERT tests for prompt-entries.el -*- lexical-binding: t; -*-

;;; Commentary:

;; WHAT THIS GUARDS: that the prompt grammar is built once however many
;; composers wait for it, and only when its sources changed since the last
;; build; that a failed build is logged at ERROR with the compiler's words
;; and calls nothing waiting; and that the composer marks exactly the
;; headings the daemon reads as entries (a heading with a marker is a
;; pasted tree's root, never an entry).  The compiler's spawn
;; (`agent-repl--async-command') and `treesit' are stubbed, so no grammar is
;; built and none is loaded.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)

;;;; ---- Fixtures ----

(defmacro agent-repl-test-prompt-entries--with-grammar (&rest body)
  "Run BODY with a throwaway grammar checkout and library dir.
`agent-repl--frontend-root' holds the grammar's two sources, the library
dir is empty, and no build is in flight or waited on."
  (declare (indent 0))
  `(let* ((root (make-temp-file "agent-repl-prompt-entries-" t))
          (agent-repl--frontend-root root)
          (agent-repl-prompt-entries--library-dir (expand-file-name "lib" root))
          (agent-repl-prompt-entries--building nil)
          (agent-repl-prompt-entries--waiting nil)
          (treesit-extra-load-path nil))
     (make-directory (agent-repl-prompt-entries--grammar-dir) t)
     (dolist (name agent-repl-prompt-entries--sources)
       (with-temp-file (expand-file-name name (agent-repl-prompt-entries--grammar-dir))
         (insert "/* " name " */\n")))
     (unwind-protect (progn ,@body)
       (delete-directory root t))))

(defun agent-repl-test-prompt-entries--built ()
  "Leave a library built from the sources as they stand, as a build would."
  (make-directory agent-repl-prompt-entries--library-dir t)
  (with-temp-file (agent-repl-prompt-entries--library) (insert "lib"))
  (with-temp-file (agent-repl-prompt-entries--stamp)
    (insert (agent-repl-prompt-entries--source-hash) "\n")))

(defmacro agent-repl-test-prompt-entries--capturing (&rest body)
  "Run BODY recording builds started and log records.
Binds `builds' to each spawn's (:label :dir :command :callback), newest
first, `errors' and `infos' to the formatted records."
  (declare (indent 0))
  `(let ((builds nil) (errors nil) (infos nil))
     (cl-letf (((symbol-function 'agent-repl--async-command)
                (lambda (label dir command callback)
                  (push (list :label label :dir dir :command command :callback callback) builds)))
               ((symbol-function 'agent-repl--emit-error)
                (agent-repl-test--record-into errors))
               ((symbol-function 'agent-repl--emit-info)
                (agent-repl-test--record-into infos)))
       ,@body)))

;;;; ---- Freshness ----

(ert-deftest agent-repl-test-prompt-entries-fresh-without-a-library ()
  "No library built is stale."
  (agent-repl-test-prompt-entries--with-grammar
    (should-not (agent-repl-prompt-entries--fresh-p))))

(ert-deftest agent-repl-test-prompt-entries-fresh-from-todays-sources ()
  "A library stamped with today's sources is fresh."
  (agent-repl-test-prompt-entries--with-grammar
    ;; Arrange
    (agent-repl-test-prompt-entries--built)
    ;; Act + Assert
    (should (agent-repl-prompt-entries--fresh-p))))

(ert-deftest agent-repl-test-prompt-entries-stale-after-a-source-changes ()
  "A source edited since the build makes the library stale."
  (agent-repl-test-prompt-entries--with-grammar
    ;; Arrange
    (agent-repl-test-prompt-entries--built)
    (with-temp-file (expand-file-name "scanner.c" (agent-repl-prompt-entries--grammar-dir))
      (insert "/* changed */\n"))
    ;; Act + Assert
    (should-not (agent-repl-prompt-entries--fresh-p))))

(ert-deftest agent-repl-test-prompt-entries-stale-without-a-stamp ()
  "A library with no stamp beside it is stale: what it was built from is unknown."
  (agent-repl-test-prompt-entries--with-grammar
    ;; Arrange
    (agent-repl-test-prompt-entries--built)
    (delete-file (agent-repl-prompt-entries--stamp))
    ;; Act + Assert
    (should-not (agent-repl-prompt-entries--fresh-p))))

;;;; ---- Ensuring the grammar ----

(ert-deftest agent-repl-test-prompt-entries-ensure-fresh-answers-at-once ()
  "A fresh library is put on the load path and answered with no build."
  (agent-repl-test-prompt-entries--with-grammar
    (agent-repl-test-prompt-entries--capturing
      ;; Arrange
      (agent-repl-test-prompt-entries--built)
      (let ((ready 0))
        ;; Act
        (agent-repl-prompt-entries-ensure (lambda () (cl-incf ready)))
        ;; Assert
        (should (equal (list ready builds treesit-extra-load-path)
                       (list 1 nil (list agent-repl-prompt-entries--library-dir))))))))

(ert-deftest agent-repl-test-prompt-entries-ensure-stale-starts-one-build-for-every-waiter ()
  "Two composers waiting on a stale grammar start one build, and neither is answered yet."
  (agent-repl-test-prompt-entries--with-grammar
    (agent-repl-test-prompt-entries--capturing
      (let ((ready 0))
        ;; Act
        (agent-repl-prompt-entries-ensure (lambda () (cl-incf ready)))
        (agent-repl-prompt-entries-ensure (lambda () (cl-incf ready)))
        ;; Assert
        (should (equal (list ready (length builds) (length agent-repl-prompt-entries--waiting))
                       '(0 1 2)))))))

(ert-deftest agent-repl-test-prompt-entries-build-compiles-both-sources-into-the-library ()
  "The build compiles the parser and scanner into agent-repl's own library."
  (agent-repl-test-prompt-entries--with-grammar
    (agent-repl-test-prompt-entries--capturing
      ;; Act
      (agent-repl-prompt-entries-ensure #'ignore)
      ;; Assert
      (let* ((command (plist-get (car builds) :command))
             (dir (agent-repl-prompt-entries--grammar-dir)))
        (should (equal (list (car command)
                             (cadr (member "-o" command))
                             (last command 2))
                       (list "cc"
                             (agent-repl-prompt-entries--library)
                             (list (expand-file-name "parser.c" dir)
                                   (expand-file-name "scanner.c" dir)))))
        (should (equal (plist-get (car builds) :dir) dir))
        (should (file-directory-p agent-repl-prompt-entries--library-dir))))))

;;;; ---- A build ending ----

(ert-deftest agent-repl-test-prompt-entries-build-success-stamps-and-answers-in-order ()
  "A build that succeeds stamps its sources and answers every waiter, first first."
  (agent-repl-test-prompt-entries--with-grammar
    (agent-repl-test-prompt-entries--capturing
      ;; Arrange
      (let ((answered nil))
        (agent-repl-prompt-entries-ensure (lambda () (push 'first answered)))
        (agent-repl-prompt-entries-ensure (lambda () (push 'second answered)))
        (with-temp-file (agent-repl-prompt-entries--library) (insert "lib"))
        ;; Act
        (funcall (plist-get (car builds) :callback) t "")
        ;; Assert
        (should (equal (list (reverse answered)
                             (agent-repl-prompt-entries--fresh-p)
                             agent-repl-prompt-entries--building
                             agent-repl-prompt-entries--waiting)
                       '((first second) t nil nil)))
        (should (cl-some (lambda (m) (string-match-p "elisp.prompt-entries.built .*waiting=2" m)) infos))))))

(ert-deftest agent-repl-test-prompt-entries-build-failure-is-an-error-and-answers-nothing ()
  "A build that fails records the compiler's words at ERROR, stamps nothing, answers nothing."
  (agent-repl-test-prompt-entries--with-grammar
    (agent-repl-test-prompt-entries--capturing
      ;; Arrange
      (let ((answered 0))
        (agent-repl-prompt-entries-ensure (lambda () (cl-incf answered)))
        ;; Act
        (funcall (plist-get (car builds) :callback) nil "parser.c:1: error: boom\n")
        ;; Assert
        (should (equal (list answered
                             (file-exists-p (agent-repl-prompt-entries--stamp))
                             agent-repl-prompt-entries--building
                             agent-repl-prompt-entries--waiting
                             treesit-extra-load-path)
                       '(0 nil nil nil nil)))
        (should (cl-some (lambda (m)
                           (string-match-p "elisp.prompt-entries.build-failed .*output=\"parser.c:1: error: boom\"" m))
                         errors))))))

(ert-deftest agent-repl-test-prompt-entries-a-failed-build-is-retried-by-the-next-composer ()
  "After a failure the next composer starts a new build rather than waiting forever."
  (agent-repl-test-prompt-entries--with-grammar
    (agent-repl-test-prompt-entries--capturing
      ;; Arrange
      (agent-repl-prompt-entries-ensure #'ignore)
      (funcall (plist-get (car builds) :callback) nil "boom")
      ;; Act
      (agent-repl-prompt-entries-ensure #'ignore)
      ;; Assert
      (should (= (length builds) 2)))))

;;;; ---- Marking the composer ----

;; A fake syntax tree: a node is (TYPE START END CHILDREN...).

(defun agent-repl-test-prompt-entries--search (node pred)
  "The first descendant of fake NODE, NODE included, satisfying PRED."
  (if (funcall pred node)
      node
    (cl-some (lambda (child) (agent-repl-test-prompt-entries--search child pred))
             (nthcdr 3 node))))

(defmacro agent-repl-test-prompt-entries--with-tree (headings &rest body)
  "Run BODY in a buffer whose parse reads as HEADINGS, fake heading nodes."
  (declare (indent 1))
  `(with-temp-buffer
     (insert "1.1 - yes\n1 🔧 Fixed\n2.1 - no\n")
     (setq agent-repl-prompt-entries--parser 'fake-parser)
     (cl-letf (((symbol-function 'treesit-query-capture)
                (lambda (_parser _query) (mapcar (lambda (h) (cons 'heading h)) ,headings)))
               ((symbol-function 'treesit-search-subtree)
                (lambda (node pred &rest _) (agent-repl-test-prompt-entries--search node pred)))
               ((symbol-function 'treesit-node-type) #'car)
               ((symbol-function 'treesit-node-start) #'cadr)
               ((symbol-function 'treesit-node-end) #'caddr))
       ,@body)))

(defconst agent-repl-test-prompt-entries--headings
  '(("heading" 1 10 ("label" 1 4) ("separator" 4 7))
    ("heading" 11 22 ("label" 11 12) ("marker" 13 14))
    ("heading" 21 30 ("label" 21 24)))
  "An entry with a separator, a pasted root with a marker, an entry without a separator.
They stand over the fake tree's text: `1.1 - yes', `1 🔧 Fixed', `2.1 - no'.")

(ert-deftest agent-repl-test-prompt-entries-entries-are-the-headings-without-a-marker ()
  "Each entry is its label and the span of its label and separator; a root with a marker is none."
  (agent-repl-test-prompt-entries--with-tree agent-repl-test-prompt-entries--headings
    (should (equal (agent-repl-prompt-entries--entries) '(("1.1" 1 7) ("2.1" 21 24))))))

(ert-deftest agent-repl-test-prompt-entries-entry-at-point-is-the-entry-on-points-line ()
  "Point anywhere on an entry's line names that entry; elsewhere none."
  (agent-repl-test-prompt-entries--with-tree agent-repl-test-prompt-entries--headings
    (let ((entries (agent-repl-prompt-entries--entries)))
      (should (equal (list (progn (goto-char 8) (agent-repl-prompt-entries--entry-at-point entries))
                           (progn (goto-char 15) (agent-repl-prompt-entries--entry-at-point entries))
                           (progn (goto-char 28) (agent-repl-prompt-entries--entry-at-point entries)))
                     '("1.1" nil "2.1"))))))

(ert-deftest agent-repl-test-prompt-entries-mark-draws-each-span-in-the-label-face ()
  "Marking lays one overlay in the label face over each entry's span."
  (agent-repl-test-prompt-entries--with-tree agent-repl-test-prompt-entries--headings
    ;; Act
    (agent-repl-prompt-entries-mark)
    ;; Assert
    (should (equal (sort (mapcar (lambda (ov) (list (overlay-start ov) (overlay-end ov)
                                                    (overlay-get ov 'face)))
                                 (cl-remove-if-not (lambda (ov) (overlay-get ov 'agent-repl-prompt-entry))
                                                   (overlays-in (point-min) (point-max))))
                         (lambda (a b) (< (car a) (car b))))
                   '((1 7 agent-repl-prompt-entry-label) (21 24 agent-repl-prompt-entry-label))))))

(ert-deftest agent-repl-test-prompt-entries-mark-restates-rather-than-piles-up ()
  "Marking again replaces the overlays: an entry that stopped being one loses its mark."
  (let ((headings agent-repl-test-prompt-entries--headings))
    (agent-repl-test-prompt-entries--with-tree headings
      ;; Arrange
      (agent-repl-prompt-entries-mark)
      (setq headings (list (car headings)))
      ;; Act
      (agent-repl-prompt-entries-mark)
      ;; Assert
      (should (equal (mapcar #'overlay-start
                             (cl-remove-if-not (lambda (ov) (overlay-get ov 'agent-repl-prompt-entry))
                                               (overlays-in (point-min) (point-max))))
                     '(1))))))

(ert-deftest agent-repl-test-prompt-entries-mark-draws-a-label-answering-nothing-as-a-warning ()
  "A label the daemon says answers nothing wears the unanswered face."
  (agent-repl-test-prompt-entries--with-tree agent-repl-test-prompt-entries--headings
    (cl-letf (((symbol-function 'agent-repl--ws-of-composer) (lambda (_buffer) "ws-1"))
              ((symbol-function 'agent-repl-host-unanswered-entries) (lambda (ws) (and (equal ws "ws-1") '("2.1")))))
      ;; Act
      (agent-repl-prompt-entries-mark))
    ;; Assert
    (should (equal (mapcar (lambda (ov) (overlay-get ov 'face))
                           (sort (cl-remove-if-not (lambda (ov) (overlay-get ov 'agent-repl-prompt-entry))
                                                   (overlays-in (point-min) (point-max)))
                                 (lambda (a b) (< (overlay-start a) (overlay-start b)))))
                   '(agent-repl-prompt-entry-label agent-repl-prompt-entry-unanswered)))))

(ert-deftest agent-repl-test-prompt-entries-a-host-push-re-marks-the-workspaces-composer ()
  "A host push re-marks the composer of its workspace."
  (let ((marked nil))
    (with-temp-buffer
      (let ((buf (current-buffer)))
        (cl-letf (((symbol-function 'agent-repl--input-buffer) (lambda (ws) (and (equal ws "ws-1") buf)))
                  ((symbol-function 'agent-repl-prompt-entries-mark) (lambda () (push (current-buffer) marked))))
          ;; Act
          (agent-repl-prompt-entries--host-updated "ws-1" nil))
        ;; Assert
        (should (equal marked (list buf)))))))

(ert-deftest agent-repl-test-prompt-entries-a-host-push-for-a-workspace-with-no-composer-marks-nothing ()
  "A host push for a workspace with no composer touches nothing."
  (let ((marked 0))
    (cl-letf (((symbol-function 'agent-repl--input-buffer) (lambda (_ws) nil))
              ((symbol-function 'agent-repl-prompt-entries-mark) (lambda () (cl-incf marked))))
      ;; Act
      (agent-repl-prompt-entries--host-updated "ws-1" nil))
    ;; Assert
    (should (= marked 0))))

(ert-deftest agent-repl-test-prompt-entries-mark-before-the-grammar-loads-draws-nothing ()
  "A composer whose parser is not made yet is not marked."
  (with-temp-buffer
    (insert "1.1 - yes\n")
    (setq agent-repl-prompt-entries--parser nil)
    (agent-repl-prompt-entries-mark)
    (should-not (overlays-in (point-min) (point-max)))))

;;;; ---- Enabling a composer ----

(ert-deftest agent-repl-test-prompt-entries-enable-off-marks-nothing-and-says-so ()
  "With entry marking off, no grammar is ensured and the log says why."
  (agent-repl-test-prompt-entries--capturing
    (let ((agent-repl-input-entry-marking nil)
          (ensured nil))
      (cl-letf (((symbol-function 'agent-repl-prompt-entries-ensure)
                 (lambda (_f) (setq ensured t))))
        ;; Act
        (with-temp-buffer (agent-repl-prompt-entries-enable "ws-1")))
      ;; Assert
      (should-not ensured)
      (should (cl-some (lambda (m) (string-match-p "outcome=off reason=agent-repl-input-entry-marking-nil" m)) infos)))))

(ert-deftest agent-repl-test-prompt-entries-enable-marks-once-the-grammar-loads ()
  "An enabled composer gets its parser, marks on change, and is marked at once."
  (agent-repl-test-prompt-entries--capturing
    (let ((agent-repl-input-entry-marking t)
          (marked 0))
      (cl-letf (((symbol-function 'agent-repl-prompt-entries-ensure) #'funcall)
                ((symbol-function 'treesit-parser-create)
                 (lambda (language) (list 'parser language)))
                ((symbol-function 'agent-repl-prompt-entries-mark)
                 (lambda () (cl-incf marked))))
        (with-temp-buffer
          ;; Act
          (agent-repl-prompt-entries-enable "ws-1")
          ;; Assert
          (should (equal (list agent-repl-prompt-entries--parser
                               (car (memq #'agent-repl-prompt-entries--on-change after-change-functions))
                               (car (memq #'agent-repl-prompt-entries--report post-command-hook))
                               marked)
                         (list '(parser tldr_prompt) #'agent-repl-prompt-entries--on-change
                               #'agent-repl-prompt-entries--report 1)))
          (insert "x")
          (should (= marked 2)))))))

(ert-deftest agent-repl-test-prompt-entries-enable-for-a-composer-that-died-touches-nothing ()
  "A grammar loading after its composer was killed creates no parser anywhere."
  (agent-repl-test-prompt-entries--capturing
    (let ((agent-repl-input-entry-marking t)
          (ready nil)
          (created nil))
      (cl-letf (((symbol-function 'agent-repl-prompt-entries-ensure)
                 (lambda (f) (setq ready f)))
                ((symbol-function 'treesit-parser-create)
                 (lambda (_l) (setq created t))))
        (with-temp-buffer (agent-repl-prompt-entries-enable "ws-1"))
        ;; Act
        (funcall ready))
      ;; Assert
      (should-not created))))

;;;; ---- Reporting the composer's entries ----

(defmacro agent-repl-test-prompt-entries--reporting (&rest body)
  "Run BODY in a reporting composer of \"ws-1\" over the fake tree.
Binds `sent' to the report requests made, newest first, `answer' and
`fail' to the last report's callbacks, and `logs' to the formatted records
of every rung."
  (declare (indent 0))
  `(let ((sent nil) (answer nil) (fail nil) (logs nil))
     (agent-repl-test-prompt-entries--with-tree agent-repl-test-prompt-entries--headings
       (setq agent-repl-prompt-entries--serial (agent-repl-serial-create))
       (cl-letf (((symbol-function 'agent-repl--ws-of-composer) (lambda (_buffer) "ws-1"))
                 ((symbol-function 'agent-repl-host-ref) (lambda (_ws) '(:id "ws-1" :dir "/w")))
                 ((symbol-function 'agent-repl-host-conn-or-primary) (lambda (_ws) 'conn))
                 ((symbol-function 'agent-repl-rpc-report-composer-entries)
                  (lambda (_conn request &rest keys)
                    (push request sent)
                    (setq answer (plist-get keys :on-response) fail (plist-get keys :on-failure))))
                 ((symbol-function 'agent-repl--emit-log) (agent-repl-test--record-into logs))
                 ((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logs))
                 ((symbol-function 'agent-repl--emit-warn) (agent-repl-test--record-into logs))
                 ((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into logs)))
         ,@body))))

(ert-deftest agent-repl-test-prompt-entries-report-names-the-labels-and-the-entry-at-point ()
  "A report carries every entry's label in order and the one point is on."
  (agent-repl-test-prompt-entries--reporting
    ;; Arrange
    (goto-char 25)
    ;; Act
    (agent-repl-prompt-entries--report)
    ;; Assert
    (should (equal (car sent) '(:workspace (:id "ws-1" :dir "/w") :labels ("1.1" "2.1")
                               :at-point (:arm :entry :value (:label "2.1")) :edits 0)))))

(ert-deftest agent-repl-test-prompt-entries-an-edit-is-reported-though-no-entry-moved ()
  "Typing that moves neither the labels nor point's entry still sends a report, carrying the edit count."
  (agent-repl-test-prompt-entries--reporting
    ;; Arrange
    (goto-char 2)
    (agent-repl-prompt-entries--report)
    (funcall answer '(:arm :success :value nil))
    ;; Act
    (cl-letf (((symbol-function 'agent-repl-prompt-entries-mark) #'ignore))
      (agent-repl-prompt-entries--on-change 2 3 0)
      (agent-repl-prompt-entries--on-change 3 4 0))
    (agent-repl-prompt-entries--report)
    ;; Assert
    (should (equal (mapcar (lambda (r) (plist-get r :edits)) sent) '(2 0)))))

(ert-deftest agent-repl-test-prompt-entries-report-now-reports-outside-a-command ()
  "Report-now sends the entries a restore inserted, with no command run."
  (agent-repl-test-prompt-entries--reporting
    ;; Arrange
    (goto-char 25)
    ;; Act
    (agent-repl-prompt-entries-report-now)
    ;; Assert
    (should (equal (plist-get (car sent) :at-point) '(:arm :entry :value (:label "2.1"))))))

(ert-deftest agent-repl-test-prompt-entries-report-with-point-on-no-entry-says-none ()
  "Point off every entry line is reported as no entry."
  (agent-repl-test-prompt-entries--reporting
    (goto-char 15)
    (agent-repl-prompt-entries--report)
    (should (equal (plist-get (car sent) :at-point) '(:arm :none)))))

(ert-deftest agent-repl-test-prompt-entries-report-sends-nothing-when-nothing-moved ()
  "A command that moved neither the entries nor point's entry sends nothing."
  (agent-repl-test-prompt-entries--reporting
    ;; Arrange
    (goto-char 2)
    (agent-repl-prompt-entries--report)
    (funcall answer '(:arm :success :value nil))
    ;; Act: point moves within the same entry line.
    (goto-char 5)
    (agent-repl-prompt-entries--report)
    ;; Assert
    (should (= (length sent) 1))))

(ert-deftest agent-repl-test-prompt-entries-report-waits-for-the-one-in-flight-then-sends-the-latest ()
  "A move while a report is in flight is owed, and sent once that report is answered."
  (agent-repl-test-prompt-entries--reporting
    ;; Arrange
    (goto-char 2)
    (agent-repl-prompt-entries--report)
    (goto-char 15)
    (agent-repl-prompt-entries--report)
    (goto-char 25)
    (agent-repl-prompt-entries--report)
    (should (= (length sent) 1))
    ;; Act
    (funcall answer '(:arm :success :value nil))
    ;; Assert: one more report, of where point stands now.
    (should (equal (mapcar (lambda (r) (plist-get r :at-point)) sent)
                   '((:arm :entry :value (:label "2.1")) (:arm :entry :value (:label "1.1")))))))

(ert-deftest agent-repl-test-prompt-entries-a-failed-report-is-warned-and-sent-again ()
  "A report the daemon never answered is logged at WARN and sent again on the next command."
  (agent-repl-test-prompt-entries--reporting
    ;; Arrange
    (goto-char 2)
    (agent-repl-prompt-entries--report)
    ;; Act
    (funcall fail '(:kind :timeout))
    (agent-repl-prompt-entries--report)
    ;; Assert
    (should (= (length sent) 2))
    (should (cl-some (lambda (m) (string-match-p "elisp.prompt-entries.report-failure ws=ws-1" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-a-refused-report-is-recorded-at-info ()
  "A report the daemon refused is recorded with its cause."
  (agent-repl-test-prompt-entries--reporting
    (agent-repl-prompt-entries--report)
    (funcall answer '(:arm :error :value (:cause (:arm :not-yet-adopted :value nil))))
    (should (cl-some (lambda (m) (string-match-p "report-refused ws=ws-1 .*not-yet-adopted" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-a-report-answered-by-an-unknown-arm-is-an-error ()
  "An answer arm the composer does not know is recorded at ERROR."
  (agent-repl-test-prompt-entries--reporting
    (agent-repl-prompt-entries--report)
    (funcall answer '(:arm :mystery))
    (should (cl-some (lambda (m) (string-match-p "report-unknown-arm ws=ws-1 arm=:mystery" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-report-with-no-ref-sends-nothing-and-tries-again ()
  "With no daemon-minted ref nothing is sent, and the next command tries again."
  (agent-repl-test-prompt-entries--reporting
    ;; Arrange
    (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (_ws) nil)))
      (agent-repl-prompt-entries--report))
    ;; Act
    (agent-repl-prompt-entries--report)
    ;; Assert
    (should (= (length sent) 1))
    (should (cl-some (lambda (m) (string-match-p "report-skipped ws=ws-1 ref=nil" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-a-renamed-workspaces-composer-reports-under-its-new-name ()
  "After a rename the composer reports with the ref the new name holds."
  (agent-repl-test--with-clean-state
    (let ((owner (symbol-function 'agent-repl--ws-of-composer)))
      (agent-repl-test-prompt-entries--reporting
        ;; Arrange: the composer's workspace is renamed after the composer was enabled.
        (agent-repl--ws-put "old" :project-dir "/tmp/old/")
        (agent-repl--ws-put "old" :input-buffer (current-buffer))
        (agent-repl--ws-rename-state "old" "new" "/tmp/new/")
        (goto-char 2)
        ;; Act: the real owner lookup, and a host that knows only the new name.
        (cl-letf (((symbol-function 'agent-repl--ws-of-composer) owner)
                  ((symbol-function 'agent-repl-host-ref)
                   (lambda (ws) (and (equal ws "new") '(:id "id-new" :dir "/tmp/new")))))
          (agent-repl-prompt-entries--report))
        ;; Assert
        (should (equal (plist-get (car sent) :workspace) '(:id "id-new" :dir "/tmp/new")))))))

(ert-deftest agent-repl-test-prompt-entries-a-composer-no-workspace-owns-reports-nothing ()
  "A composer no live workspace owns sends no report."
  (agent-repl-test--with-clean-state
    (agent-repl-test-prompt-entries--reporting
      (cl-letf (((symbol-function 'agent-repl--ws-of-composer) (lambda (_buffer) nil)))
        (agent-repl-prompt-entries--report))
      (should-not sent))))

;;;; ---- Opening a line beside an entry ----

(defmacro agent-repl-test-prompt-entries--opening (answer &rest body)
  "Run BODY in a composer of \"ws-1\" over the fake tree, the neighbor call answering ANSWER.
ANSWER is a response plist, or (:signal ERR) to signal it.  Binds
`asked' to the neighbor requests made, `logs' to every record and
`inserting' to whether insert mode was entered."
  (declare (indent 1))
  `(let ((asked nil) (logs nil) (inserting nil))
     (agent-repl-test-prompt-entries--with-tree agent-repl-test-prompt-entries--headings
       (cl-letf (((symbol-function 'agent-repl--ws-of-composer) (lambda (_buffer) "ws-1"))
                 ((symbol-function 'agent-repl-host-ref) (lambda (_ws) '(:id "ws-1" :dir "/w")))
                 ((symbol-function 'agent-repl-host-conn-or-primary) (lambda (_ws) 'conn))
                 ((symbol-function 'agent-repl-rpc-find-entry-neighbor-sync)
                  (lambda (_conn request &optional _timeout)
                    (push request asked)
                    (let ((a ,answer))
                      (if (eq (car a) :signal) (signal (cadr a) (cddr a)) a))))
                 ((symbol-function 'evil-open-below) (lambda (_n) (end-of-line) (insert "\n")))
                 ((symbol-function 'evil-open-above) (lambda (_n) (beginning-of-line) (insert "\n") (forward-line -1)))
                 ((symbol-function 'evil-insert-state) (lambda (&optional _arg) (setq inserting t)))
                 ((symbol-function 'agent-repl--emit-log) (agent-repl-test--record-into logs))
                 ((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logs))
                 ((symbol-function 'agent-repl--emit-warn) (agent-repl-test--record-into logs))
                 ((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into logs)))
         ,@body))))

(defun agent-repl-test-prompt-entries--line ()
  "The text of point's line."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(ert-deftest agent-repl-test-prompt-entries-opening-is-the-label-and-its-dash ()
  "A blank entry opens on the label, a space, a dash and a space."
  (should (equal (agent-repl-prompt-entries-opening "3.1.2") "3.1.2 - ")))

(ert-deftest agent-repl-test-prompt-entries-a-refused-neighbor-leaves-the-entry ()
  "A refusal leaves the entry as it was and is recorded at info."
  (agent-repl-test-prompt-entries--opening '(:arm :error :value (:cause (:arm :not-yet-adopted :value nil)))
    (goto-char 3)
    (agent-repl-prompt-entries-step-on)
    (should (equal (agent-repl-test-prompt-entries--line) "1.1 - yes"))
    (should (cl-some (lambda (m) (string-match-p "neighbor-refused ws=ws-1 label=1.1" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-an-unanswered-neighbor-is-warned ()
  "A daemon that never answers leaves the entry as it was and is logged at WARN."
  (agent-repl-test-prompt-entries--opening '(:signal agent-repl-connect-error "timed out")
    (goto-char 3)
    (agent-repl-prompt-entries-step-on)
    (should (equal (agent-repl-test-prompt-entries--line) "1.1 - yes"))
    (should (cl-some (lambda (m) (string-match-p "neighbor-failure ws=ws-1 label=1.1" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-a-neighbor-answered-by-an-unknown-arm-is-an-error ()
  "An answer arm the composer does not know is recorded at ERROR."
  (agent-repl-test-prompt-entries--opening '(:arm :mystery)
    (goto-char 3)
    (agent-repl-prompt-entries-step-on)
    (should (cl-some (lambda (m) (string-match-p "neighbor-unknown-arm ws=ws-1 arm=:mystery" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-entry-keys-are-bound ()
  "`o'/`O' stay unbound, `C-i'/`C-o' bind in command and insert mode, `M-j'/`M-k'/`C-SPC'/`C-S-SPC' in insert mode."
  (let (bound)
    (cl-letf (((symbol-function 'evil-define-key*)
               (lambda (state map &rest bindings) (push (list state (eq map agent-repl-input-mode-map) bindings) bound))))
      (agent-repl-prompt-entries-bind-keys))
    (should (equal (nreverse bound)
                   (list (list '(normal insert) t (list [C-i] (agent-repl-prompt-entries--on-entry-binding
                                                                    #'agent-repl-prompt-entries-step-on)))
                         (list '(normal insert) t (list (kbd "C-o") (agent-repl-prompt-entries--on-entry-binding
                                                              #'agent-repl-prompt-entries-step-back)))
                         (list 'insert t (list (kbd "M-j") (agent-repl-prompt-entries--on-entry-binding
                                                          #'agent-repl-prompt-entries-open-sibling-above)))
                         (list 'insert t (list (kbd "M-k") (agent-repl-prompt-entries--on-entry-binding
                                                          #'agent-repl-prompt-entries-open-sibling-below)))
                         (list 'insert t (list (kbd "C-SPC") (agent-repl-prompt-entries--on-entry-binding
                                                            #'agent-repl-prompt-entries-advance-or-open-sibling
                                                            'agent-repl-prompt-entries--on-entry-or-blank-filter)))
                         (list 'insert t (list (kbd "C-S-SPC") (agent-repl-prompt-entries--on-entry-binding
                                                              #'agent-repl-prompt-entries-retreat-or-open-previous)))
                         (list 'insert t (list (kbd "S-RET") (agent-repl-prompt-entries--on-entry-binding
                                                            #'agent-repl-prompt-entries-newline))))))))

;;;; ---- Opening an entry's sibling ----

(ert-deftest agent-repl-test-prompt-entries-sibling-steps-the-last-numeral ()
  "A sibling moves only the label's last numeral, and nothing stands before the first."
  ;; Each case: the label, the offset, the sibling.
  (dolist (case '(("3.3" -1 "3.2")
                  ("3.3" 1 "3.4")
                  ("3.9" 1 "3.10")
                  ("3.10" -1 "3.9")
                  ("3" 1 "4")
                  ("3" -1 "2")
                  ("3.1.2" 1 "3.1.3")
                  ("3.1" -1 nil)
                  ("1" -1 nil)))
    ;; Act / Assert
    (should (equal (list (car case) (cadr case) (agent-repl-prompt-entries--sibling (car case) (cadr case)))
                   case))))

(ert-deftest agent-repl-test-prompt-entries-sibling-of-no-label-is-an-error ()
  "A label that is no dotted run of numerals is an error, never a guessed sibling."
  (dolist (label '("" "3." ".3" "3.a" "a"))
    (should-error (agent-repl-prompt-entries--sibling label 1))))

(defmacro agent-repl-test-prompt-entries--siblings (third &rest body)
  "Run BODY as `agent-repl-test-prompt-entries--opening' does, the third line's label written THIRD.
THIRD is three characters, so the fake tree's spans still hold.  The flash
is recorded on `flashed'."
  (declare (indent 1))
  `(let ((flashed nil))
     (agent-repl-test-prompt-entries--opening agent-repl-test-prompt-entries--none
       (cl-letf (((symbol-function 'agent-repl--input-flash) (lambda (ws text) (push (list ws text) flashed))))
         (save-excursion (goto-char 21) (delete-char 3) (insert ,third))
         ,@body))))

(ert-deftest agent-repl-test-prompt-entries-M-k-opens-the-next-sibling-below ()
  "`M-k' on `1.1 - yes' opens `1.2 - ' below it, asking the daemon nothing."
  (agent-repl-test-prompt-entries--siblings "2.1"
    ;; Arrange
    (goto-char 3)
    ;; Act
    (agent-repl-prompt-entries-open-sibling-below)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) (line-number-at-pos) asked)
                   '("1.2 - " 2 nil)))
    (should (cl-some (lambda (m) (string-match-p "sibling ws=ws-1 label=1.1 way=:next sibling=1.2" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-M-j-opens-the-previous-sibling-above ()
  "`M-j' on `2.2 - no' opens `2.1 - ' above it, asking the daemon nothing."
  (agent-repl-test-prompt-entries--siblings "2.2"
    ;; Arrange
    (goto-char 25)
    ;; Act
    (agent-repl-prompt-entries-open-sibling-above)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) (line-number-at-pos) asked)
                   '("2.1 - " 3 nil)))
    (should (cl-some (lambda (m) (string-match-p "sibling ws=ws-1 label=2.2 way=:previous sibling=2.1" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-M-k-onto-a-sibling-below-goes-to-it ()
  "`M-k' whose next sibling already has an entry below goes to that line's end in insert mode."
  (agent-repl-test-prompt-entries--siblings "1.2"
    ;; Arrange
    (goto-char 3)
    (let ((before (buffer-string)))
      ;; Act
      (agent-repl-prompt-entries-open-sibling-below)
      ;; Assert
      (should (equal (list (buffer-string) (point) (agent-repl-test-prompt-entries--line) inserting)
                     (list before 29 "1.2 - no" t))))))

(ert-deftest agent-repl-test-prompt-entries-M-j-at-the-first-sibling-opens-nothing-and-says-so ()
  "`M-j' on a first sibling leaves the composer as it was; it flashes why, recorded at info."
  (agent-repl-test-prompt-entries--siblings "2.1"
    ;; Arrange
    (goto-char 3)
    (let ((before (buffer-string)))
      ;; Act
      (agent-repl-prompt-entries-open-sibling-above)
      ;; Assert
      (should (equal (list (buffer-string) (point) flashed)
                     (list before 3 '(("ws-1" "1.1 is the first sibling")))))
      (should (cl-some (lambda (m) (string-match-p "sibling-none ws=ws-1 label=1.1 way=:previous" m)) logs)))))

(ert-deftest agent-repl-test-prompt-entries-a-sibling-off-an-entry-refuses ()
  "Run off an entry line, either sibling command is refused and recorded, the composer untouched."
  (dolist (case '((agent-repl-prompt-entries-open-sibling-above ":previous")
                  (agent-repl-prompt-entries-open-sibling-below ":next")))
    (agent-repl-test-prompt-entries--siblings "2.1"
      ;; Arrange
      (goto-char 15)
      (let ((before (buffer-string)))
        ;; Act / Assert
        (should-error (funcall (car case)) :type 'user-error)
        (should (equal (buffer-string) before))
        (should (cl-some (lambda (m) (string-match-p (format "sibling-off-entry ws=ws-1 way=%s" (cadr case)) m)) logs))))))

;;;; ---- Stepping an entry along its tree ----

(defmacro agent-repl-test-prompt-entries--stepping (answer &rest body)
  "Run BODY as `agent-repl-test-prompt-entries--opening' does, the flash recorded on `flashed'."
  (declare (indent 1))
  `(let ((flashed nil))
     (agent-repl-test-prompt-entries--opening ,answer
       (cl-letf (((symbol-function 'agent-repl--input-flash) (lambda (ws text) (push (list ws text) flashed))))
         ,@body))))

(defun agent-repl-test-prompt-entries--found (label)
  "The daemon naming LABEL as the neighbor asked for."
  `(:arm :success :value (:neighbor (:arm :found :value (:label ,label)))))

(defconst agent-repl-test-prompt-entries--none
  '(:arm :success :value (:neighbor (:arm :none :value nil)))
  "The daemon naming no neighbor that way.")

(ert-deftest agent-repl-test-prompt-entries-C-i-relabels-the-entry-to-the-following-node ()
  "`C-i' on an entry relabels it to the node read after its own, its words kept."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.2")
    ;; Arrange
    (goto-char 10)
    ;; Act
    (agent-repl-prompt-entries-step-on)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) (plist-get (car asked) :direction) (plist-get (car asked) :label))
                   '("1.2 - yes" (:arm :following) "1.1")))))

(ert-deftest agent-repl-test-prompt-entries-C-o-relabels-the-entry-to-the-enclosing-node ()
  "`C-o' on an entry relabels it to the node `C-o' steps out to, its words kept."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1")
    ;; Arrange
    (goto-char 10)
    ;; Act
    (agent-repl-prompt-entries-step-back)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) (plist-get (car asked) :direction) (plist-get (car asked) :label))
                   '("1 - yes" (:arm :enclosing) "1.1")))))

(ert-deftest agent-repl-test-prompt-entries-C-i-keeps-point-after-the-label ()
  "Point after the label stays as far from the line's end; in the label it goes to the new label's end."
  ;; Each case: where point stands in `1.1 - yes', and its column after the
  ;; label grows by two: the line's end, just past the separator, inside `1.1'.
  (dolist (case '((10 11) (7 8) (2 5)))
    (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.1.1")
      ;; Arrange
      (goto-char (car case))
      ;; Act
      (agent-repl-prompt-entries-step-on)
      ;; Assert
      (should (equal (list (car case) (- (point) (line-beginning-position))) case)))))

(ert-deftest agent-repl-test-prompt-entries-C-i-at-the-last-node-keeps-the-label-and-says-so ()
  "The tree's last node keeps its label under `C-i'; the composer flashes why, recorded at info."
  (agent-repl-test-prompt-entries--stepping agent-repl-test-prompt-entries--none
    ;; Arrange
    (goto-char 10)
    ;; Act
    (agent-repl-prompt-entries-step-on)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) flashed)
                   '("1.1 - yes" (("ws-1" "1.1 is the last node to answer")))))
    (should (cl-some (lambda (m) (string-match-p "step-none ws=ws-1 label=1.1 way=:following" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-C-o-at-the-first-node-keeps-the-label-and-says-so ()
  "The tree's first node keeps its label under `C-o'; the composer flashes why, recorded at info."
  (agent-repl-test-prompt-entries--stepping agent-repl-test-prompt-entries--none
    ;; Arrange
    (goto-char 10)
    ;; Act
    (agent-repl-prompt-entries-step-back)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) flashed)
                   '("1.1 - yes" (("ws-1" "1.1 is the first node to answer")))))
    (should (cl-some (lambda (m) (string-match-p "step-none ws=ws-1 label=1.1 way=:enclosing" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-a-step-is-recorded-at-info ()
  "A step leaves an INFO record naming the label, the way and the new label."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.1.1")
    ;; Arrange
    (goto-char 10)
    ;; Act
    (agent-repl-prompt-entries-step-on)
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "stepped ws=ws-1 label=1.1 way=:following to=1.1.1" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-a-step-off-an-entry-refuses-and-asks-nothing ()
  "Run off an entry line, either step is refused, recorded, and asks the daemon nothing."
  (dolist (case '((agent-repl-prompt-entries-step-on ":following")
                  (agent-repl-prompt-entries-step-back ":enclosing")))
    (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.1.1")
      ;; Arrange
      (goto-char 15)
      ;; Act / Assert
      (should-error (funcall (car case)) :type 'user-error)
      (should (equal asked nil))
      (should (cl-some (lambda (m) (string-match-p (format "step-off-entry ws=ws-1 way=%s" (cadr case)) m)) logs)))))

(ert-deftest agent-repl-test-prompt-entries-on-entry-acts-on-the-label-and-its-target ()
  "On an entry line with a target, the shared helper runs its action on both labels and flashes nothing."
  (agent-repl-test-prompt-entries--siblings "2.1"
    ;; Arrange
    (let (acted)
      (goto-char 3)
      ;; Act
      (agent-repl-prompt-entries--on-entry "kind" :way (lambda (label) (concat label ".9")) "%s none"
                                           (lambda (label to) (push (list label to) acted)))
      ;; Assert
      (should (equal (list acted flashed) '((("1.1" "1.1.9")) nil))))))

(ert-deftest agent-repl-test-prompt-entries-on-entry-with-no-target-flashes-and-acts-not ()
  "With no target the shared helper flashes NONE, records KIND's none at info, and never acts."
  (agent-repl-test-prompt-entries--siblings "2.1"
    ;; Arrange
    (let (acted)
      (goto-char 3)
      ;; Act
      (agent-repl-prompt-entries--on-entry "kind" :way #'ignore "%s none" (lambda (&rest args) (push args acted)))
      ;; Assert
      (should (equal (list acted flashed) '(nil (("ws-1" "1.1 none")))))
      (should (cl-some (lambda (m) (string-match-p "kind-none ws=ws-1 label=1.1 way=:way" m)) logs)))))

(ert-deftest agent-repl-test-prompt-entries-on-entry-off-an-entry-refuses-and-asks-no-target ()
  "Off an entry line the shared helper refuses, records KIND's off-entry, and never asks for a target."
  (agent-repl-test-prompt-entries--siblings "2.1"
    ;; Arrange
    (let (asked-target)
      (goto-char 15)
      ;; Act / Assert
      (should-error (agent-repl-prompt-entries--on-entry "kind" :way (lambda (l) (push l asked-target)) "%s" #'ignore)
                    :type 'user-error)
      (should (null asked-target))
      (should (cl-some (lambda (m) (string-match-p "kind-off-entry ws=ws-1 way=:way point=15" m)) logs)))))

(ert-deftest agent-repl-test-prompt-entries-on-entry-binding-is-a-filtered-menu-item ()
  "The entry-only binding of a command is a menu item the on-entry filter guards."
  (should (equal (agent-repl-prompt-entries--on-entry-binding 'agent-repl-test-prompt-entries--cmd)
                 '(menu-item "" agent-repl-test-prompt-entries--cmd
                             :filter agent-repl-prompt-entries--on-entry-filter))))

(ert-deftest agent-repl-test-prompt-entries-every-entry-key-shares-the-on-entry-shape ()
  "Each entry-only key is bound through `agent-repl-prompt-entries--on-entry-binding'."
  (dolist (key (append agent-repl-prompt-entries--entry-keys agent-repl-prompt-entries--insert-entry-keys))
    (should (equal (cdr key) (agent-repl-prompt-entries--on-entry-binding
                              (nth 2 (cdr key)) (plist-get (nthcdr 3 (cdr key)) :filter))))))

(ert-deftest agent-repl-test-prompt-entries-the-on-entry-filter-names-the-command-only-on-an-entry-line ()
  "The on-entry filter yields its command on an entry line and nil elsewhere."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.1.1")
    (dolist (case '((3 agent-repl-test-prompt-entries--cmd) (15 nil)))
      ;; Arrange
      (goto-char (car case))
      ;; Act / Assert
      (should (equal (list (car case) (agent-repl-prompt-entries--on-entry-filter 'agent-repl-test-prompt-entries--cmd))
                     case)))))

(ert-deftest agent-repl-test-prompt-entries-entry-keys-fall-through-off-an-entry-line ()
  "Looked up through the active keymaps, `C-i' and `C-o' step on an entry line and keep their own bindings elsewhere."
  (pcase-dolist (`(,key ,command) `(([C-i] agent-repl-prompt-entries-step-on)
                                    (,(kbd "C-o") agent-repl-prompt-entries-step-back)))
    (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.1.1")
      ;; Arrange: the composer's map above a map binding the key as it always was.
      (let ((ours (make-sparse-keymap))
            (theirs (make-sparse-keymap)))
        (define-key ours key (alist-get key agent-repl-prompt-entries--entry-keys nil nil #'equal))
        (define-key theirs key 'agent-repl-test-prompt-entries--its-own)
        (use-local-map theirs)
        (let ((minor-mode-map-alist (cons (cons t ours) minor-mode-map-alist)))
          (dolist (case `((3 ,command) (15 agent-repl-test-prompt-entries--its-own)))
            ;; Act
            (goto-char (car case))
            ;; Assert
            (should (equal (list key (car case) (key-binding key)) (cons key case)))))))))

(ert-deftest agent-repl-test-prompt-entries-sibling-keys-fall-through-off-an-entry-line ()
  "Looked up through the active keymaps, `M-j' and `M-k' open a sibling on an entry line and keep their own bindings elsewhere."
  (pcase-dolist (`(,key ,command) `((,(kbd "M-j") agent-repl-prompt-entries-open-sibling-above)
                                    (,(kbd "M-k") agent-repl-prompt-entries-open-sibling-below)))
    (agent-repl-test-prompt-entries--opening agent-repl-test-prompt-entries--none
      ;; Arrange: the composer's map above a map binding the key as it always was.
      (let ((ours (make-sparse-keymap))
            (theirs (make-sparse-keymap)))
        (define-key ours key (alist-get key agent-repl-prompt-entries--insert-entry-keys nil nil #'equal))
        (define-key theirs key 'agent-repl-test-prompt-entries--its-own)
        (use-local-map theirs)
        (let ((minor-mode-map-alist (cons (cons t ours) minor-mode-map-alist)))
          (dolist (case `((3 ,command) (15 agent-repl-test-prompt-entries--its-own)))
            ;; Act
            (goto-char (car case))
            ;; Assert
            (should (equal (list key (car case) (key-binding key)) (cons key case)))))))))

(ert-deftest agent-repl-test-prompt-entries-C-i-off-an-entry-line-leaves-the-key-unbound ()
  "Off an entry line `[C-i]' looks up as nothing, so Doom decodes a GUI `C-i' as `TAB' there."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.1.1")
    ;; Arrange
    (let ((ours (make-sparse-keymap)))
      (define-key ours [C-i] (alist-get [C-i] agent-repl-prompt-entries--entry-keys nil nil #'equal))
      (use-local-map (make-sparse-keymap))
      (let ((minor-mode-map-alist (cons (cons t ours) minor-mode-map-alist)))
        ;; Act
        (goto-char 15)
        ;; Assert
        (should (null (key-binding [C-i] nil t)))))))

(ert-deftest agent-repl-test-prompt-entries-relabel-refuses-a-line-not-opening-on-its-label ()
  "Relabelling a line that does not open on the label it names is an error, the line untouched."
  (with-temp-buffer
    ;; Arrange
    (insert "2.1 - no")
    ;; Act / Assert
    (should-error (agent-repl-prompt-entries--relabel "1.1" "1.1.1"))
    (should (equal (buffer-string) "2.1 - no"))))

(provide 'test-prompt-entries)

;;; test-prompt-entries.el ends here

;;;; ---- S-RET clears an empty entry ----

(ert-deftest agent-repl-test-prompt-entries-S-RET-on-an-empty-entry-clears-it-and-moves-to-the-new-line ()
  "`S-RET' on `1.1 - ' empties that line and leaves point on a new line below."
  (agent-repl-test-prompt-entries--stepping agent-repl-test-prompt-entries--none
    ;; Arrange
    (save-excursion (goto-char 7) (delete-char 3) (insert "   "))
    (goto-char 10)
    ;; Act
    (agent-repl-prompt-entries-newline)
    ;; Assert
    (should (equal (list (buffer-substring-no-properties (line-beginning-position 0) (line-end-position 0))
                         (agent-repl-test-prompt-entries--line))
                   '("" "")))
    (should (= (line-number-at-pos) 2))))

(ert-deftest agent-repl-test-prompt-entries-S-RET-on-a-filled-entry-keeps-its-text ()
  "`S-RET' on `1.1 - yes' is a plain newline."
  (agent-repl-test-prompt-entries--stepping agent-repl-test-prompt-entries--none
    ;; Arrange
    (goto-char 10)
    ;; Act
    (agent-repl-prompt-entries-newline)
    ;; Assert
    (should (equal (buffer-substring-no-properties (line-beginning-position 0) (line-end-position 0))
                   "1.1 - yes"))
    (should (= (line-number-at-pos) 2))))

;;;; ---- C-SPC advances an empty entry ----

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-an-empty-entry-relabels-to-the-next-sibling ()
  "`C-SPC' on `1.1 - ' relabels it to the daemon's `:next' node, `1.2 - '."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.2")
    ;; Arrange
    (save-excursion (goto-char 7) (delete-char 3) (insert "   "))
    (goto-char 6)
    ;; Act
    (agent-repl-prompt-entries-advance-or-open-sibling)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) (plist-get (car asked) :direction) (plist-get (car asked) :label))
                   '("1.2 -    " (:arm :next) "1.1")))))

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-a-bare-label-relabels-too ()
  "`C-SPC' on `1.1' with no dash is empty as well."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "2")
    ;; Arrange
    (save-excursion (goto-char 4) (delete-char 6) (insert "      "))
    (goto-char 6)
    ;; Act
    (agent-repl-prompt-entries-advance-or-open-sibling)
    ;; Assert
    (should (equal (agent-repl-test-prompt-entries--line) "2      "))))

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-an-empty-last-sibling-flashes ()
  "With no later sibling or aunt the entry keeps its label and the composer says so."
  (agent-repl-test-prompt-entries--stepping agent-repl-test-prompt-entries--none
    ;; Arrange
    (save-excursion (goto-char 7) (delete-char 3) (insert "   "))
    (goto-char 6)
    ;; Act
    (agent-repl-prompt-entries-advance-or-open-sibling)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) flashed)
                   '("1.1 -    " (("ws-1" "1.1 is the last sibling to answer")))))))

(ert-deftest agent-repl-test-prompt-entries-C-S-SPC-is-bound-to-the-inverse-of-C-SPC ()
  "`C-S-SPC' runs `agent-repl-prompt-entries-retreat-or-open-previous'."
  (should (eq (nth 2 (alist-get (kbd "C-S-SPC") agent-repl-prompt-entries--insert-entry-keys nil nil #'equal))
              #'agent-repl-prompt-entries-retreat-or-open-previous)))

(ert-deftest agent-repl-test-prompt-entries-C-S-SPC-on-a-filled-entry-opens-the-previous-node-above ()
  "`C-S-SPC' on `2.2 - no' opens the daemon's `:previous' node, `2.1 - ', above."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "2.1")
    ;; Arrange
    (save-excursion (goto-char 21) (delete-char 3) (insert "2.2"))
    (goto-char 25)
    ;; Act
    (agent-repl-prompt-entries-retreat-or-open-previous)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) (line-number-at-pos)
                         (plist-get (car asked) :direction) (plist-get (car asked) :label))
                   '("2.1 - " 3 (:arm :previous) "2.2")))
    (should (cl-some (lambda (m) (string-match-p "advance-open ws=ws-1 label=2.2 way=:previous to=2.1" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-C-S-SPC-on-a-filled-first-sibling-opens-its-parent ()
  "`C-S-SPC' on a filled first sibling opens its parent `2 - ' above, never a missing `2.0 - '."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "2")
    ;; Arrange
    (save-excursion (goto-char 21) (delete-char 3) (insert "2.1"))
    (goto-char 25)
    ;; Act
    (agent-repl-prompt-entries-retreat-or-open-previous)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) (line-number-at-pos))
                   '("2 - " 3)))))

(ert-deftest agent-repl-test-prompt-entries-C-S-SPC-on-a-filled-entry-goes-to-the-previous-node-already-above ()
  "`C-S-SPC' whose previous node already has an entry above goes to that line's end in insert mode."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.1")
    ;; Arrange
    (save-excursion (goto-char 21) (delete-char 3) (insert "2.2"))
    (goto-char 25)
    (let ((before (buffer-string)))
      ;; Act
      (agent-repl-prompt-entries-retreat-or-open-previous)
      ;; Assert
      (should (equal (list (buffer-string) (point) (agent-repl-test-prompt-entries--line) inserting)
                     (list before 10 "1.1 - yes" t))))))

(ert-deftest agent-repl-test-prompt-entries-C-S-SPC-on-an-empty-entry-relabels-to-the-previous-node ()
  "`C-S-SPC' on `1.2 - ' relabels it to the daemon's `:previous' node, `1.1 - '."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.1")
    ;; Arrange
    (save-excursion (goto-char 1) (delete-char 3) (insert "1.2") (goto-char 7) (delete-char 3) (insert "   "))
    (goto-char 6)
    ;; Act
    (agent-repl-prompt-entries-retreat-or-open-previous)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) (plist-get (car asked) :direction) (plist-get (car asked) :label))
                   '("1.1 -    " (:arm :previous) "1.2")))))

(ert-deftest agent-repl-test-prompt-entries-C-S-SPC-with-no-previous-node-says-so ()
  "With no node before it a filled entry opens nothing; the composer flashes why, recorded at info."
  (agent-repl-test-prompt-entries--stepping agent-repl-test-prompt-entries--none
    ;; Arrange
    (goto-char 3)
    (let ((before (buffer-string)))
      ;; Act
      (agent-repl-prompt-entries-retreat-or-open-previous)
      ;; Assert
      (should (equal (list (buffer-string) (point) flashed)
                     (list before 3 '(("ws-1" "1.1 is the first node to answer")))))
      (should (cl-some (lambda (m) (string-match-p "advance-none ws=ws-1 label=1.1 way=:previous" m)) logs)))))

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-a-filled-entry-opens-the-next-node-below ()
  "`C-SPC' on `1.1 - yes' opens the daemon's `:next' node, `1.2 - ', below."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.2")
    ;; Arrange
    (goto-char 3)
    ;; Act
    (agent-repl-prompt-entries-advance-or-open-sibling)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) (line-number-at-pos)
                         (plist-get (car asked) :direction) (plist-get (car asked) :label))
                   '("1.2 - " 2 (:arm :next) "1.1")))
    (should (cl-some (lambda (m) (string-match-p "advance-open ws=ws-1 label=1.1 way=:next to=1.2" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-a-filled-last-sibling-opens-its-aunt ()
  "`C-SPC' on a filled last sibling opens its aunt `2 - ' below, never a missing `1.2 - '."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "2")
    ;; Arrange
    (goto-char 3)
    ;; Act
    (agent-repl-prompt-entries-advance-or-open-sibling)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) (line-number-at-pos))
                   '("2 - " 2)))))

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-a-filled-entry-goes-to-the-next-node-already-below ()
  "`C-SPC' whose next node already has an entry below goes to that line's end in insert mode."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.2")
    ;; Arrange
    (save-excursion (goto-char 21) (delete-char 3) (insert "1.2"))
    (goto-char 3)
    (let ((before (buffer-string)))
      ;; Act
      (agent-repl-prompt-entries-advance-or-open-sibling)
      ;; Assert
      (should (equal (list (buffer-string) (point) (agent-repl-test-prompt-entries--line) inserting)
                     (list before 29 "1.2 - no" t))))))

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-a-filled-last-node-opens-nothing-and-says-so ()
  "With no later sibling or aunt a filled entry opens nothing; the composer flashes why, recorded at info."
  (agent-repl-test-prompt-entries--stepping agent-repl-test-prompt-entries--none
    ;; Arrange
    (goto-char 3)
    (let ((before (buffer-string)))
      ;; Act
      (agent-repl-prompt-entries-advance-or-open-sibling)
      ;; Assert
      (should (equal (list (buffer-string) (point) flashed)
                     (list before 3 '(("ws-1" "1.1 is the last sibling to answer")))))
      (should (cl-some (lambda (m) (string-match-p "advance-none ws=ws-1 label=1.1 way=:next" m)) logs)))))

;;;; ---- C-SPC on a blank line ----

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-a-blank-line-fills-it-with-the-nearest-entrys-next-node ()
  "`C-SPC' on the blank last line asks for `2.1''s `:next' and writes `2.2 - ' there, opening no line."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "2.2")
    ;; Arrange
    (goto-char (point-max))
    ;; Act
    (agent-repl-prompt-entries-advance-or-open-sibling)
    ;; Assert
    (should (equal (list (buffer-string) (plist-get (car asked) :label) (plist-get (car asked) :direction))
                   (list "1.1 - yes\n1 🔧 Fixed\n2.1 - no\n2.2 - " "2.1" '(:arm :next))))
    (should (cl-some (lambda (m) (string-match-p "blank-open ws=ws-1 label=2.1 way=:next to=2.2" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-a-blank-line-under-a-blank-entry-uses-that-blank-entry ()
  "The nearest entry above is used though it is blank: `2.1 - ' gives `2.2 - ', not the filled `1.1'."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "2.2")
    ;; Arrange
    (save-excursion (goto-char 25) (delete-region 25 29))
    (goto-char (point-max))
    ;; Act
    (agent-repl-prompt-entries-advance-or-open-sibling)
    ;; Assert
    (should (equal (list (plist-get (car asked) :label) (agent-repl-test-prompt-entries--line))
                   '("2.1" "2.2 - ")))))

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-a-blank-line-falls-back-to-the-aunt ()
  "The daemon's aunt answer, `3', is written as `3 - '."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "3")
    ;; Arrange
    (goto-char (point-max))
    ;; Act
    (agent-repl-prompt-entries-advance-or-open-sibling)
    ;; Assert
    (should (equal (agent-repl-test-prompt-entries--line) "3 - "))))

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-a-blank-line-with-no-next-node-flashes ()
  "With no next node the blank line stays blank and the composer says so."
  (agent-repl-test-prompt-entries--stepping agent-repl-test-prompt-entries--none
    ;; Arrange
    (goto-char (point-max))
    ;; Act
    (agent-repl-prompt-entries-advance-or-open-sibling)
    ;; Assert
    (should (equal (list (agent-repl-test-prompt-entries--line) flashed)
                   '("" (("ws-1" "2.1 is the last sibling to answer")))))
    (should (cl-some (lambda (m) (string-match-p "blank-none ws=ws-1 label=2.1" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-C-SPC-on-a-blank-line-above-every-entry-refuses ()
  "A blank line with no entry above refuses and asks the daemon nothing."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "2.2")
    ;; Arrange
    (erase-buffer)
    (insert "\n2.1 - no")
    (goto-char (point-min))
    ;; Act / Assert
    (cl-letf (((symbol-function 'agent-repl-prompt-entries--entries) (lambda () '(("2.1" 2 8)))))
      (should-error (agent-repl-prompt-entries-advance-or-open-sibling) :type 'user-error))
    (should (null asked))))

;;;; ---- C-SPC with no entries ----

(ert-deftest agent-repl-test-prompt-entries-C-SPC-with-no-entries-starts-1-at-the-bottom ()
  "An empty buffer gets `1 - ' with point after it, asking the daemon nothing."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "2")
    ;; Arrange
    (erase-buffer)
    ;; Act
    (cl-letf (((symbol-function 'agent-repl-prompt-entries--entries) #'ignore))
      (agent-repl-prompt-entries-advance-or-open-sibling))
    ;; Assert
    (should (equal (list (buffer-string) (point) asked) (list "1 - " 5 nil)))
    (should (cl-some (lambda (m) (string-match-p "open-first ws=ws-1" m)) logs))))

(ert-deftest agent-repl-test-prompt-entries-C-SPC-with-no-entries-opens-below-existing-prose ()
  "Prose at the bottom keeps its line and `1 - ' opens on a new line below it."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "2")
    ;; Arrange
    (erase-buffer)
    (insert "hello")
    (goto-char (point-min))
    ;; Act
    (cl-letf (((symbol-function 'agent-repl-prompt-entries--entries) #'ignore))
      (agent-repl-prompt-entries-advance-or-open-sibling))
    ;; Assert
    (should (equal (list (buffer-string) (point)) (list "hello\n1 - " 11)))))

(ert-deftest agent-repl-test-prompt-entries-the-on-entry-or-blank-filter-yields-the-command-with-no-entries ()
  "With no entry in the buffer the C-SPC filter yields its command."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "2")
    ;; Arrange
    (erase-buffer)
    (insert "hello")
    ;; Act / Assert
    (cl-letf (((symbol-function 'agent-repl-prompt-entries--entries) #'ignore))
      (should (eq (agent-repl-prompt-entries--on-entry-or-blank-filter 'agent-repl-test-prompt-entries--cmd)
                  'agent-repl-test-prompt-entries--cmd)))))

(ert-deftest agent-repl-test-prompt-entries-the-on-entry-or-blank-filter-names-the-command-on-an-entry-or-a-blank-line-below-one ()
  "The C-SPC filter yields its command on an entry line and a blank line below one, else nil."
  (agent-repl-test-prompt-entries--stepping (agent-repl-test-prompt-entries--found "1.1.1")
    (dolist (case `((3 agent-repl-test-prompt-entries--cmd) (,(point-max) agent-repl-test-prompt-entries--cmd) (15 nil)))
      ;; Arrange
      (goto-char (car case))
      ;; Act / Assert
      (should (equal (list (car case) (agent-repl-prompt-entries--on-entry-or-blank-filter 'agent-repl-test-prompt-entries--cmd))
                     case)))))
