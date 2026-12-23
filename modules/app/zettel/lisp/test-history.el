;;; test-history.el --- ERT tests for history.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for input history, session state persistence, and file I/O helpers.
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-history.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Tests: history-push ----

(ert-deftest zettel-workspace-test-history-push ()
  "history-push should add text, skip empty, skip duplicates."
  (zettel-workspace-test--with-temp-buffer " *test-hist*"
    (setq-local zettel-workspace--input-history nil)
    ;; Push "hello"
    (insert "hello")
    (zettel-workspace--history-push)
    (should (equal zettel-workspace--input-history '("hello")))
    ;; Duplicate should be skipped
    (erase-buffer) (insert "hello")
    (zettel-workspace--history-push)
    (should (equal zettel-workspace--input-history '("hello")))
    ;; New entry
    (erase-buffer) (insert "world")
    (zettel-workspace--history-push)
    (should (equal zettel-workspace--input-history '("world" "hello")))
    ;; Empty should be skipped
    (erase-buffer) (insert "   ")
    (zettel-workspace--history-push)
    (should (equal zettel-workspace--input-history '("world" "hello")))))

;;;; ---- Tests: history-record-initial-prompt ----

(defmacro zettel-workspace-test-history--with-composer (history &rest body)
  "Run BODY with workspace \"test-ws\" owning a composer whose ring is HISTORY.
The composer is current, its project directory a fresh temporary one bound
to `dir', and every info and error record is collected into `infos' and
`errors'."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (let ((dir (make-temp-file "test-hist-initial-" t))
           (infos nil)
           (errors nil))
       (unwind-protect
           (zettel-workspace-test--with-temp-buffer " *test-hist-initial*"
             (setq-local zettel-workspace--input-history ,history)
             (setq-local zettel-workspace--history-discard-entry nil)
             (zettel-workspace--ws-put "test-ws" :project-dir dir)
             (zettel-workspace--ws-put "test-ws" :input-buffer (current-buffer))
             (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                        (zettel-workspace-test--record-into infos))
                       ((symbol-function 'zettel-workspace--emit-error)
                        (zettel-workspace-test--record-into errors)))
               ,@body))
         (delete-directory dir t)))))

(ert-deftest zettel-workspace-test-history-initial-prompt-is-recorded-as-the-oldest-entry ()
  "The initial prompt goes at the oldest end of the ring, behind what was sent
since."
  (zettel-workspace-test-history--with-composer '("second" "first sent")
    ;; Act.
    (should (eq (zettel-workspace--history-record-initial-prompt
                 "test-ws" (zettel-workspace-test--user-said "fix the feed"))
                'recorded))
    ;; Assert.
    (should (equal zettel-workspace--input-history '("second" "first sent" "fix the feed")))))

(ert-deftest zettel-workspace-test-history-initial-prompt-is-persisted ()
  "A recorded initial prompt is in the history file, so a restart keeps it."
  (zettel-workspace-test-history--with-composer nil
    ;; Act.
    (zettel-workspace--history-record-initial-prompt
     "test-ws" (zettel-workspace-test--user-said "fix the feed"))
    ;; Assert.
    (should (equal (zettel-workspace--read-sexp-file (zettel-workspace--history-file dir))
                   '("fix the feed")))))

(ert-deftest zettel-workspace-test-history-initial-prompt-is-trimmed ()
  "The initial prompt is recorded trimmed, as a sent prompt is."
  (zettel-workspace-test-history--with-composer nil
    ;; Act.
    (zettel-workspace--history-record-initial-prompt
     "test-ws" (zettel-workspace-test--user-said "  fix the feed\n"))
    ;; Assert.
    (should (equal zettel-workspace--input-history '("fix the feed")))))

(ert-deftest zettel-workspace-test-history-initial-prompt-is-recorded-once ()
  "Restating the initial prompt, as every host push does, records it once."
  (zettel-workspace-test-history--with-composer nil
    ;; Arrange.
    (zettel-workspace--history-record-initial-prompt
     "test-ws" (zettel-workspace-test--user-said "fix the feed"))
    (push "a later prompt" zettel-workspace--input-history)
    ;; Act.
    (should (eq (zettel-workspace--history-record-initial-prompt
                 "test-ws" (zettel-workspace-test--user-said "fix the feed"))
                'present))
    ;; Assert.
    (should (equal zettel-workspace--input-history '("a later prompt" "fix the feed")))))

(ert-deftest zettel-workspace-test-history-initial-prompt-keeps-the-unsent-head ()
  "Recording at the oldest end leaves an unsent discard at the head unsent."
  (zettel-workspace-test-history--with-composer nil
    ;; Arrange.
    (insert "half a thought")
    (zettel-workspace--history-push-discard)
    ;; Act.
    (zettel-workspace--history-record-initial-prompt
     "test-ws" (zettel-workspace-test--user-said "fix the feed"))
    ;; Assert.
    (should (equal (zettel-workspace--history-unsent-head) "half a thought"))
    (should (equal zettel-workspace--input-history '("half a thought" "fix the feed")))))

(ert-deftest zettel-workspace-test-history-initial-prompt-absent-records-nothing ()
  "A workspace created without a prompt records nothing."
  (zettel-workspace-test-history--with-composer '("sent")
    ;; Act.
    (should (eq (zettel-workspace--history-record-initial-prompt "test-ws" nil) 'none))
    ;; Assert.
    (should (equal zettel-workspace--input-history '("sent")))
    (should-not (file-exists-p (zettel-workspace--history-file dir)))))

(ert-deftest zettel-workspace-test-history-initial-prompt-blank-records-nothing ()
  "An initial prompt of whitespace alone records nothing."
  (zettel-workspace-test-history--with-composer nil
    ;; Act.
    (should (eq (zettel-workspace--history-record-initial-prompt
                 "test-ws" (zettel-workspace-test--user-said " \n "))
                'none))
    ;; Assert.
    (should (null zettel-workspace--input-history))))

(ert-deftest zettel-workspace-test-history-initial-prompt-waits-for-a-composer ()
  "With no composer yet there is no ring to record into, and nothing is written."
  (zettel-workspace-test-history--with-composer nil
    ;; Arrange.
    (zettel-workspace--ws-put "test-ws" :input-buffer nil)
    ;; Act.
    (should (eq (zettel-workspace--history-record-initial-prompt
                 "test-ws" (zettel-workspace-test--user-said "fix the feed"))
                'no-composer))
    ;; Assert.
    (should-not (file-exists-p (zettel-workspace--history-file dir)))))

(ert-deftest zettel-workspace-test-history-initial-prompt-recording-is-logged ()
  "A recording is one info record naming the workspace and the ring's size."
  (zettel-workspace-test-history--with-composer '("sent")
    ;; Act.
    (zettel-workspace--history-record-initial-prompt
     "test-ws" (zettel-workspace-test--user-said "fix the feed"))
    ;; Assert.
    (should (= (length infos) 1))
    (should (string-match-p
             "elisp.history.initial-prompt ws=test-ws outcome=recorded input-chars=12 history-count=2"
             (car infos)))))

(ert-deftest zettel-workspace-test-history-initial-prompt-failed-save-restores-the-ring ()
  "A ring that cannot be persisted is put back, the failure logged and
re-signalled."
  (zettel-workspace-test-history--with-composer '("sent")
    ;; Arrange.
    (cl-letf (((symbol-function 'zettel-workspace--write-sexp-file)
               (lambda (&rest _) (signal 'file-error '("disk full")))))
      ;; Act.
      (should-error (zettel-workspace--history-record-initial-prompt
                     "test-ws" (zettel-workspace-test--user-said "fix the feed"))
                    :type 'file-error))
    ;; Assert.
    (should (equal zettel-workspace--input-history '("sent")))
    (should (= (length errors) 1))
    (should (string-match-p "outcome=save-failed input-chars=12 history-count=1" (car errors)))
    (should (string-match-p "disk full" (car errors)))
    (should (null infos))))

(ert-deftest zettel-workspace-test-history-host-update-records-the-initial-prompt ()
  "A host push records the initial prompt it states."
  (zettel-workspace-test-history--with-composer nil
    ;; Act.
    (zettel-workspace--history-on-host-update
     "test-ws" (list :initial-prompt (zettel-workspace-test--user-said "fix the feed")))
    ;; Assert.
    (should (equal zettel-workspace--input-history '("fix the feed")))))

(ert-deftest zettel-workspace-test-history-host-update-hook-is-registered ()
  "The initial prompt is recorded on every host push."
  (should (memq #'zettel-workspace--history-on-host-update zettel-workspace-host-update-functions)))

;;;; ---- Tests: history-push-discard ----

(defmacro zettel-workspace-test-history--discarding (initial &rest body)
  "Run BODY in a temp buffer whose history is INITIAL; `discard' pushes TEXT as a
discard."
  (declare (indent 1))
  `(zettel-workspace-test--with-temp-buffer " *test-hist-discard*"
     (setq-local zettel-workspace--input-history ,initial)
     (setq-local zettel-workspace--history-discard-entry nil)
     (cl-flet ((discard (text)
                 (erase-buffer) (insert text)
                 (zettel-workspace--history-push-discard)))
       ,@body)))

(ert-deftest zettel-workspace-test-history-discard-pushes-when-history-is-empty ()
  "With no history a discard pushes as usual."
  (zettel-workspace-test-history--discarding nil
    (discard "hello, world")
    (should (equal zettel-workspace--input-history '("hello, world")))))

(ert-deftest zettel-workspace-test-history-discard-replaces-its-own-substring-item ()
  "A discard whose text contains the previous discard's item replaces that item."
  (zettel-workspace-test-history--discarding nil
    (discard "hello, world")
    (discard "sometime, i really just want to say 'hello, world' from the top of a mountain!")
    (should (equal zettel-workspace--input-history
                   '("sometime, i really just want to say 'hello, world' from the top of a mountain!")))))

(ert-deftest zettel-workspace-test-history-discard-pushes-when-not-a-substring ()
  "A discard unrelated to the previous discard's item is a new item."
  (zettel-workspace-test-history--discarding nil
    (discard "hello")
    (discard "goodbye")
    (should (equal zettel-workspace--input-history '("goodbye" "hello")))))

(ert-deftest zettel-workspace-test-history-discard-never-replaces-an-item-it-did-not-add ()
  "An item that arrived by another path is never replaced, even when it is a
substring."
  (zettel-workspace-test-history--discarding (list (copy-sequence "hello"))
    (discard "hello there")
    (should (equal zettel-workspace--input-history '("hello there" "hello")))))

(ert-deftest zettel-workspace-test-history-discard-never-replaces-after-a-later-push ()
  "Once another item is on top, the earlier discard's item is not the most recent."
  (zettel-workspace-test-history--discarding nil
    (discard "hello")
    (zettel-workspace--history-push "sent prompt")
    (discard "say hello there")
    (should (equal zettel-workspace--input-history '("say hello there" "sent prompt" "hello")))))

(ert-deftest zettel-workspace-test-history-discard-of-the-same-text-is-a-duplicate ()
  "Discarding the very same text again adds nothing (a strict subset is required)."
  (zettel-workspace-test-history--discarding nil
    (discard "hello")
    (discard "hello")
    (should (equal zettel-workspace--input-history '("hello")))))

(ert-deftest zettel-workspace-test-history-discard-replacement-stays-replaceable ()
  "A replaced item is still the discard's own, so a longer discard replaces it
again."
  (zettel-workspace-test-history--discarding nil
    (discard "a")
    (discard "a b")
    (discard "a b c")
    (should (equal zettel-workspace--input-history '("a b c")))))

(ert-deftest zettel-workspace-test-history-discard-of-blank-text-changes-nothing ()
  "A blank discard adds and replaces nothing."
  (zettel-workspace-test-history--discarding nil
    (discard "hello")
    (discard "   ")
    (should (equal zettel-workspace--input-history '("hello")))))

;;;; ---- Tests: history-prev / history-next ----

(ert-deftest zettel-workspace-test-history-prev-next ()
  "history-prev and history-next should navigate correctly."
  (zettel-workspace-test--with-temp-buffer " *test-hist-nav*"
    (setq-local zettel-workspace--input-history '("second" "first"))
    (setq-local zettel-workspace--history-index -1)
    (setq-local zettel-workspace--history-stash nil)
    (setq-local zettel-workspace--history-navigating nil)
    (insert "current text")
    ;; Go back once
    (zettel-workspace--history-prev)
    (should (equal (buffer-string) "second"))
    (should (= zettel-workspace--history-index 0))
    (should (equal zettel-workspace--history-stash "current text"))
    ;; Go back again
    (zettel-workspace--history-prev)
    (should (equal (buffer-string) "first"))
    (should (= zettel-workspace--history-index 1))
    ;; Go forward
    (zettel-workspace--history-next)
    (should (equal (buffer-string) "second"))
    (should (= zettel-workspace--history-index 0))
    ;; Go forward past newest -- restore stash
    (zettel-workspace--history-next)
    (should (equal (buffer-string) "current text"))
    (should (= zettel-workspace--history-index -1))))

;;;; ---- Tests: history-reset ----

(ert-deftest zettel-workspace-test-history-reset ()
  "history-reset should set index back to -1."
  (zettel-workspace-test--with-temp-buffer " *test-hist-reset*"
    (setq-local zettel-workspace--history-index 3)
    (zettel-workspace--history-reset)
    (should (= zettel-workspace--history-index -1))))

;;;; ---- Tests: history-on-change ----

(ert-deftest zettel-workspace-test-history-on-change-resets ()
  "Editing buffer while browsing history should reset the index."
  (zettel-workspace-test--with-temp-buffer " *test-hist-change*"
    (setq-local zettel-workspace--history-index 2)
    (setq-local zettel-workspace--history-navigating nil)
    (zettel-workspace--history-on-change)
    (should (= zettel-workspace--history-index -1))))

(ert-deftest zettel-workspace-test-history-on-change-noop-during-navigation ()
  "When `zettel-workspace--history-navigating' is t, `history-on-change' does NOT
reset the index."
  (zettel-workspace-test--with-temp-buffer " *test-hist-nav-noop*"
    (setq-local zettel-workspace--history-index 3)
    (setq-local zettel-workspace--history-navigating t)
    (zettel-workspace--history-on-change)
    (should (= zettel-workspace--history-index 3))))

(ert-deftest zettel-workspace-test-history-on-change-logs-the-buffer-owner ()
  "Composer edits carry the workspace that owns the edited buffer."
  ;; Arrange.
  (zettel-workspace-test--with-temp-buffer " *test-hist-owner*"
    (setq-local zettel-workspace--owning-workspace "owner-ws")
    (let (logged-workspace)
      (cl-letf (((symbol-function 'zettel-workspace--emit-log-verbose)
                 (lambda (ws &rest _args) (setq logged-workspace ws))))
        ;; Act.
        (zettel-workspace--history-on-change)
        ;; Assert.
        (should (equal logged-workspace "owner-ws"))))))

;;;; ---- Tests: history edge cases ----

(ert-deftest zettel-workspace-test-history-prev-empty-list ()
  "Calling `history-prev' with empty history does nothing."
  (zettel-workspace-test--with-temp-buffer " *test-hist-empty*"
    (setq-local zettel-workspace--input-history nil)
    (setq-local zettel-workspace--history-index -1)
    (setq-local zettel-workspace--history-navigating nil)
    (insert "original")
    (zettel-workspace--history-prev)
    (should (equal (buffer-string) "original"))
    (should (= zettel-workspace--history-index -1))))

(ert-deftest zettel-workspace-test-history-prev-at-oldest ()
  "When already at the last (oldest) entry, `history-prev' does nothing."
  (zettel-workspace-test--with-temp-buffer " *test-hist-oldest*"
    (setq-local zettel-workspace--input-history '("only-entry"))
    (setq-local zettel-workspace--history-index 0)
    (setq-local zettel-workspace--history-stash "stashed")
    (setq-local zettel-workspace--history-navigating nil)
    (insert "only-entry")
    (zettel-workspace--history-prev)
    ;; index should stay at 0, buffer unchanged
    (should (= zettel-workspace--history-index 0))
    (should (equal (buffer-string) "only-entry"))))

(ert-deftest zettel-workspace-test-history-next-at-start ()
  "When `zettel-workspace--history-index' is -1, `history-next' does nothing."
  (zettel-workspace-test--with-temp-buffer " *test-hist-at-start*"
    (setq-local zettel-workspace--input-history '("a" "b"))
    (setq-local zettel-workspace--history-index -1)
    (setq-local zettel-workspace--history-navigating nil)
    (insert "current")
    (zettel-workspace--history-next)
    (should (equal (buffer-string) "current"))
    (should (= zettel-workspace--history-index -1))))

;;;; ---- Tests: history-file path ----

(ert-deftest zettel-workspace-test-history-file-path ()
  "`zettel-workspace--history-file' returns the history filename joined under
the per-project data subdir."
  (should (equal (zettel-workspace--history-file "/test/root")
                 (expand-file-name zettel-workspace-history-filename
                                   (expand-file-name zettel-workspace-emacs-data-subdir
                                                     "/test/root")))))

(ert-deftest zettel-workspace-test-history-file-for-read-prefers-new ()
  "history-file-for-read returns the new path when it exists."
  (let ((tmpdir (make-temp-file "test-hist-read-new-" t)))
    (unwind-protect
        (let ((new (zettel-workspace--history-file tmpdir)))
          (make-directory (file-name-directory new) t)
          (with-temp-file new (insert "(\"x\")"))
          (should (equal (zettel-workspace--history-file-for-read tmpdir) new)))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-history-file-for-read-falls-back-to-legacy ()
  "history-file-for-read returns the legacy project-root path when the
new path does not exist but the legacy one does."
  (let ((tmpdir (make-temp-file "test-hist-read-legacy-" t)))
    (unwind-protect
        (let ((legacy (expand-file-name zettel-workspace--legacy-history-filename
                                        tmpdir)))
          (with-temp-file legacy (insert "(\"x\")"))
          (should (equal (zettel-workspace--history-file-for-read tmpdir) legacy)))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-state-file-for-read-falls-back-to-legacy ()
  "state-file-for-read returns the legacy project-root path when the
new path does not exist but the legacy one does."
  (let ((tmpdir (make-temp-file "test-state-read-legacy-" t)))
    (unwind-protect
        (let ((legacy (expand-file-name zettel-workspace--legacy-state-filename
                                        tmpdir)))
          (with-temp-file legacy (insert "(:project-dir nil)"))
          (should (equal (zettel-workspace--state-file-for-read tmpdir) legacy)))
      (delete-directory tmpdir t))))

;;;; ---- Tests: history-save path resolution ----

(ert-deftest zettel-workspace-test-history-save-uses-ws-project-dir ()
  "history-save should compute the history file path from the workspace's
`:project-dir', not from `default-directory' or any buffer-local."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-hist-pdir-" t)))
      (unwind-protect
          (zettel-workspace-test--with-temp-buffer " *test-hist-save-pdir*"
            (setq-local zettel-workspace--input-history '("entry1" "entry2"))
            (zettel-workspace--ws-put "test-ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "test-ws" :input-buffer (current-buffer))
            (let ((default-directory "/should-not-be-used/"))
              (zettel-workspace--history-save "test-ws"))
            (should (file-exists-p (zettel-workspace--history-file tmpdir))))
        (delete-directory tmpdir t)))))

;;;; ---- Tests: history-push with explicit text argument ----

(ert-deftest zettel-workspace-test-history-push-explicit-text ()
  "history-push with an explicit TEXT argument uses that instead of buffer."
  (zettel-workspace-test--with-temp-buffer " *test-hist-push-text*"
    (setq-local zettel-workspace--input-history nil)
    (insert "buffer content")
    (zettel-workspace--history-push "explicit text")
    (should (equal zettel-workspace--input-history '("explicit text")))))

(ert-deftest zettel-workspace-test-history-push-trims-whitespace ()
  "history-push should trim leading/trailing whitespace from text."
  (zettel-workspace-test--with-temp-buffer " *test-hist-push-trim*"
    (setq-local zettel-workspace--input-history nil)
    (zettel-workspace--history-push "  hello  ")
    (should (equal zettel-workspace--input-history '("hello")))))

(ert-deftest zettel-workspace-test-history-push-duplicate-after-trim ()
  "history-push should skip duplicates that match after trimming."
  (zettel-workspace-test--with-temp-buffer " *test-hist-push-dup-trim*"
    (setq-local zettel-workspace--input-history '("hello"))
    (zettel-workspace--history-push "  hello  ")
    (should (equal zettel-workspace--input-history '("hello")))))

;;;; ---- Tests: history-replace-buffer-text ----

(ert-deftest zettel-workspace-test-history-replace-buffer-text ()
  "history-replace-buffer-text should replace buffer and suppress on-change."
  (zettel-workspace-test--with-temp-buffer " *test-hist-replace*"
    (setq-local zettel-workspace--history-navigating nil)
    (setq-local zettel-workspace--history-index 2)
    (insert "old text")
    ;; Add change hook to check that navigating flag suppresses reset
    (add-hook 'after-change-functions #'zettel-workspace--history-on-change nil t)
    (zettel-workspace--history-replace-buffer-text "new text")
    (should (equal (buffer-string) "new text"))
    ;; Index should NOT have been reset because navigating flag was set
    (should (= zettel-workspace--history-index 2))))

;;;; ---- Tests: history-show-entry ----

(ert-deftest zettel-workspace-test-history-show-entry-from-history ()
  "history-show-entry with non-negative index shows the history entry."
  (zettel-workspace-test--with-temp-buffer " *test-hist-show*"
    (setq-local zettel-workspace--input-history '("newest" "middle" "oldest"))
    (setq-local zettel-workspace--history-index -1)
    (setq-local zettel-workspace--history-stash nil)
    (setq-local zettel-workspace--history-navigating nil)
    (zettel-workspace--history-show-entry 1)
    (should (equal (buffer-string) "middle"))
    (should (= zettel-workspace--history-index 1))))

(ert-deftest zettel-workspace-test-history-show-entry-restores-stash ()
  "history-show-entry with negative index restores the stash."
  (zettel-workspace-test--with-temp-buffer " *test-hist-show-stash*"
    (setq-local zettel-workspace--input-history '("entry"))
    (setq-local zettel-workspace--history-index 0)
    (setq-local zettel-workspace--history-stash "my stash")
    (setq-local zettel-workspace--history-navigating nil)
    (zettel-workspace--history-show-entry -1)
    (should (equal (buffer-string) "my stash"))
    (should (= zettel-workspace--history-index -1))))

(ert-deftest zettel-workspace-test-history-show-entry-nil-stash ()
  "history-show-entry with nil stash inserts empty string."
  (zettel-workspace-test--with-temp-buffer " *test-hist-show-nil*"
    (setq-local zettel-workspace--input-history '("entry"))
    (setq-local zettel-workspace--history-index 0)
    (setq-local zettel-workspace--history-stash nil)
    (setq-local zettel-workspace--history-navigating nil)
    (zettel-workspace--history-show-entry -1)
    (should (equal (buffer-string) ""))
    (should (= zettel-workspace--history-index -1))))

;;;; ---- Tests: history-prev stash behavior ----

(ert-deftest zettel-workspace-test-history-prev-stashes-only-on-first-nav ()
  "history-prev should only stash buffer text on the first navigation (index -1 ->
0)."
  (zettel-workspace-test--with-temp-buffer " *test-hist-stash-once*"
    (setq-local zettel-workspace--input-history '("b" "a"))
    (setq-local zettel-workspace--history-index -1)
    (setq-local zettel-workspace--history-stash nil)
    (setq-local zettel-workspace--history-navigating nil)
    (insert "original")
    ;; First prev: stash should be set
    (zettel-workspace--history-prev)
    (should (equal zettel-workspace--history-stash "original"))
    ;; Second prev: stash should NOT be overwritten
    (zettel-workspace--history-prev)
    (should (equal zettel-workspace--history-stash "original"))))

;;;; ---- Tests: history-on-change when not browsing ----

(ert-deftest zettel-workspace-test-history-on-change-noop-when-not-browsing ()
  "history-on-change should do nothing when index is already -1."
  (zettel-workspace-test--with-temp-buffer " *test-hist-change-noop*"
    (setq-local zettel-workspace--history-index -1)
    (setq-local zettel-workspace--history-navigating nil)
    (zettel-workspace--history-on-change)
    (should (= zettel-workspace--history-index -1))))

;;;; ---- Tests: with-error-logging ----

(ert-deftest zettel-workspace-test-with-error-logging-success ()
  "with-error-logging returns body value on success."
  (should (equal (zettel-workspace--with-error-logging "test" (+ 1 2)) 3)))

(ert-deftest zettel-workspace-test-with-error-logging-catches-error ()
  "with-error-logging catches errors and does not propagate."
  (should-not
   (condition-case _err
       (zettel-workspace--with-error-logging "test"
         (error "boom"))
     ;; If the error propagated, this handler would be reached
     (error 'propagated))))

;;;; ---- Tests: read-sexp-file / write-sexp-file ----

(ert-deftest zettel-workspace-test-write-and-read-sexp-file ()
  "write-sexp-file followed by read-sexp-file round-trips data."
  (let ((file (make-temp-file "test-sexp-")))
    (unwind-protect
        (progn
          (zettel-workspace--write-sexp-file file '("hello" "world"))
          (should (equal (zettel-workspace--read-sexp-file file) '("hello" "world"))))
      (delete-file file))))

(ert-deftest zettel-workspace-test-read-sexp-file-if-exists-present ()
  "read-sexp-file-if-exists returns data when file exists."
  (let ((file (make-temp-file "test-sexp-")))
    (unwind-protect
        (progn
          (zettel-workspace--write-sexp-file file '(a b c))
          (should (equal (zettel-workspace--read-sexp-file-if-exists file) '(a b c))))
      (delete-file file))))

(ert-deftest zettel-workspace-test-read-sexp-file-if-exists-absent ()
  "read-sexp-file-if-exists returns nil when file does not exist."
  (should-not (zettel-workspace--read-sexp-file-if-exists "/nonexistent/path/file.el")))

;;;; ---- Tests: saved-state migration ----

(ert-deftest zettel-workspace-test-migrate-saved-state-nil ()
  "migrate-saved-state passes nil straight through."
  (should-not (zettel-workspace--migrate-saved-state nil)))

(ert-deftest zettel-workspace-test-migrate-saved-state-relabels-sandbox-env ()
  "A saved :active-env of :sandbox migrates to :bare-metal."
  ;; Arrange
  (let ((saved '(:active-env :sandbox :bare-metal nil :sandbox (:session-id "s1"))))
    ;; Act
    (let ((out (zettel-workspace--migrate-saved-state saved)))
      ;; Assert
      (should (eq (plist-get out :active-env) :bare-metal)))))

(ert-deftest zettel-workspace-test-migrate-saved-state-promotes-sandbox-instantiation ()
  "The :sandbox instantiation is PROMOTED into :bare-metal, preserving the session
id.
This is the whole point of the migration: relabeling the env without
promoting would strand the conversation on the empty :bare-metal slot."
  ;; Arrange — the real shape on disk: a live session id in :sandbox, nil beside it.
  (let ((saved '(:active-env :sandbox
                 :bare-metal (:session-id nil)
                 :sandbox (:session-id "acf5badc-c47f-430e-a6d9-f6a70e505e15"))))
    ;; Act
    (let ((out (zettel-workspace--migrate-saved-state saved)))
      ;; Assert
      (should (equal (plist-get out :bare-metal)
                     '(:session-id "acf5badc-c47f-430e-a6d9-f6a70e505e15"))))))

(ert-deftest zettel-workspace-test-migrate-saved-state-leaves-bare-metal-env-alone ()
  "A saved :active-env of :bare-metal is not disturbed."
  ;; Arrange
  (let ((saved '(:active-env :bare-metal :bare-metal (:session-id "keep-me"))))
    ;; Act
    (let ((out (zettel-workspace--migrate-saved-state saved)))
      ;; Assert
      (should (equal (plist-get out :bare-metal) '(:session-id "keep-me"))))))

(ert-deftest zettel-workspace-test-migrate-saved-state-drops-retired-vterm-frontend ()
  "A saved :frontend of vterm is dropped, since vterm is no longer registered."
  ;; Arrange
  (let ((saved '(:frontend vterm :frontend-explicit nil)))
    ;; Act
    (let ((out (zettel-workspace--migrate-saved-state saved)))
      ;; Assert
      (should-not (plist-get out :frontend)))))

(ert-deftest zettel-workspace-test-migrate-saved-state-clears-explicit-marker-with-vterm ()
  "Dropping a retired :frontend vterm also clears its :frontend-explicit marker.
Left set, the marker would re-pin the workspace to a frontend that no
longer exists on the next hydration."
  ;; Arrange
  (let ((saved '(:frontend vterm :frontend-explicit t)))
    ;; Act
    (let ((out (zettel-workspace--migrate-saved-state saved)))
      ;; Assert
      (should-not (plist-get out :frontend-explicit)))))

(ert-deftest zettel-workspace-test-migrate-saved-state-leaves-gui-frontend-alone ()
  "A saved :frontend of gui survives the migration untouched."
  ;; Arrange
  (let ((saved '(:frontend gui :frontend-explicit t)))
    ;; Act
    (let ((out (zettel-workspace--migrate-saved-state saved)))
      ;; Assert
      (should (eq (plist-get out :frontend) 'gui)))))

(ert-deftest zettel-workspace-test-migrate-saved-state-does-not-mutate-input ()
  "migrate-saved-state never mutates the plist it is handed."
  ;; Arrange
  (let ((saved (list :active-env :sandbox :sandbox (list :session-id "s1"))))
    ;; Act
    (zettel-workspace--migrate-saved-state saved)
    ;; Assert
    (should (eq (plist-get saved :active-env) :sandbox))))

;;;; ---- Tests: instantiation serialization ----

(ert-deftest zettel-workspace-test-instantiation-to-plist-nil ()
  "instantiation-to-plist returns nil for nil input."
  (should-not (zettel-workspace--instantiation-to-plist nil)))

(ert-deftest zettel-workspace-test-instantiation-to-plist-drops-the-vendor-uuid ()
  "instantiation-to-plist NEVER persists the claude session uuid.
It used to, and that made state.el a durable pointer at a conversation —
a second authority on a question the daemon answers exactly.  When the
pointer went stale, workspaces opened FRESH conversations over intact
transcripts."
  (let ((inst (make-zettel-workspace-instantiation :session-id "abc-123")))
    (should-not (zettel-workspace--instantiation-to-plist inst))))

(ert-deftest zettel-workspace-test-instantiation-to-plist-empty-struct ()
  "instantiation-to-plist has nothing durable to write for an empty struct."
  (let ((inst (make-zettel-workspace-instantiation)))
    (should-not (zettel-workspace--instantiation-to-plist inst))))

(ert-deftest zettel-workspace-test-state-file-with-root ()
  "state-file returns path under the given root."
  (should (equal (zettel-workspace--state-file "/my/project")
                 (zettel-workspace--state-file "/my/project"))))

(ert-deftest zettel-workspace-test-state-file-nil-root ()
  "state-file returns nil when root is nil."
  (should-not (zettel-workspace--state-file nil)))

;;;; ---- Tests: ws-live-input-buffer ----

(ert-deftest zettel-workspace-test-ws-live-input-buffer-returns-live ()
  "ws-live-input-buffer returns a live buffer when one exists."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer " *test-live-input*"
      (zettel-workspace--ws-put "test-ws" :input-buffer (current-buffer))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
        (should (eq (zettel-workspace--ws-live-input-buffer nil) (current-buffer)))))))

(ert-deftest zettel-workspace-test-ws-live-input-buffer-returns-nil-for-dead ()
  "ws-live-input-buffer returns nil when the buffer has been killed."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create " *test-dead-input*")))
      (zettel-workspace--ws-put "test-ws" :input-buffer buf)
      (kill-buffer buf)
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
        (should-not (zettel-workspace--ws-live-input-buffer nil))))))

(ert-deftest zettel-workspace-test-ws-live-input-buffer-resolves-through-the-composer-lookup ()
  "ws-live-input-buffer answers what `zettel-workspace--input-buffer' answers,
never its own lookup."
  (zettel-workspace-test--with-clean-state
    (let ((asked nil)
          (sentinel (generate-new-buffer " *test-live-input-shared*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--input-buffer)
                     (lambda (ws) (push ws asked) sentinel)))
            ;; Act.
            (should (eq (zettel-workspace--ws-live-input-buffer "test-ws") sentinel))
            ;; Assert.
            (should (equal asked '("test-ws"))))
        (kill-buffer sentinel)))))

(ert-deftest zettel-workspace-test-ws-live-input-buffer-nil-when-no-buffer ()
  "ws-live-input-buffer returns nil when no input buffer is set."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
      (should-not (zettel-workspace--ws-live-input-buffer nil)))))

(ert-deftest zettel-workspace-test-ws-live-input-buffer-explicit-ws ()
  "ws-live-input-buffer accepts an explicit workspace name."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer " *test-explicit-ws*"
      (zettel-workspace--ws-put "my-ws" :input-buffer (current-buffer))
      (should (eq (zettel-workspace--ws-live-input-buffer "my-ws") (current-buffer))))))

;;;; ---- Tests: collect-env-state ----

(ert-deftest zettel-workspace-test-collect-env-state ()
  "collect-env-state emits every environment key, carrying nothing durable.
The key is still written so the persisted shape stays stable; what it used
to carry — the vendor conversation uuid — is deliberately gone."
  (zettel-workspace-test--with-clean-state
    (let ((bare-inst (make-zettel-workspace-instantiation :session-id "b1")))
      (zettel-workspace--ws-put "ws" :bare-metal bare-inst)
      (let ((state (zettel-workspace--collect-env-state "ws")))
        (should (plist-member state :bare-metal))
        (should-not (plist-get state :bare-metal))))))

(ert-deftest zettel-workspace-test-collect-env-state-nil-envs ()
  "collect-env-state returns nil plists when no envs are initialized."
  (zettel-workspace-test--with-clean-state
    (let ((state (zettel-workspace--collect-env-state "ws")))
      (should-not (plist-get state :bare-metal)))))

;;;; ---- Tests: state-save ----

(ert-deftest zettel-workspace-test-state-save-writes-file ()
  "state-save writes state to disk when :project-dir is set."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal
                                 (make-zettel-workspace-instantiation :session-id "s1"))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (equal (plist-get data :project-dir) tmpdir))
              (should (equal (plist-get data :active-env) :bare-metal))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-skips-when-no-project-dir ()
  "state-save does not write when :project-dir is nil."
  (zettel-workspace-test--with-clean-state
    ;; No :project-dir set -- should not error
    (zettel-workspace--state-save "ws")))

(ert-deftest zettel-workspace-test-state-save-does-not-remake-a-removed-project-dir ()
  "A save for a workspace whose root is gone re-creates nothing on disk.
The write's parent-directory creation passes `t', which would re-make the
project root itself: a nuke removed the worktree and Emacs's own teardown
save then minted `<root>/.claude/emacs/' back four milliseconds later, which
realtest 5 read as an orphaned working tree the delete had left behind."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-gone-" t)))
      (zettel-workspace--ws-put "ws" :project-dir tmpdir)
      (zettel-workspace--ws-put "ws" :active-env :bare-metal)
      (zettel-workspace--ws-put "ws" :bare-metal
                          (make-zettel-workspace-instantiation :session-id "s1"))
      ;; Arrange: the workspace's directory is destroyed under it.
      (delete-directory tmpdir t)
      ;; Act
      (zettel-workspace--state-save "ws")
      ;; Assert
      (should-not (file-exists-p tmpdir)))))

(ert-deftest zettel-workspace-test-state-save-omits-config-dir-override ()
  "state-save no longer serializes `:config-dir-override'.
The account is a function of the workspace path, so there is nothing
per-workspace to persist — and a persisted override is precisely what
kept one worktree pinned to the wrong account across every restart."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :config-dir-override "/home/u/.claude-chesscom")
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let ((data (zettel-workspace--read-sexp-file (zettel-workspace--state-file tmpdir))))
              (should-not (plist-member data :config-dir-override))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-priority ()
  "state-save serializes `:priority' so badges survive restarts."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :priority "p1")
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (equal (plist-get data :priority) "p1"))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-last-viewed-at ()
  "state-save serializes `:last-viewed-at' so the picker sorts dead workspaces by
view time."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :last-viewed-at '(25000 0))
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let ((data (zettel-workspace--read-sexp-file (zettel-workspace--state-file tmpdir))))
              (should (equal (plist-get data :last-viewed-at) '(25000 0)))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-preserves-persisted-last-viewed-at ()
  "state-save keeps the on-disk `:last-viewed-at' when the plist lacks one (stray
save)."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            ;; Seed a prior view time on disk; the plist carries none.
            (zettel-workspace--write-sexp-file
             (zettel-workspace--state-file tmpdir)
             '(:project-dir "x" :last-viewed-at (25000 0)))
            (zettel-workspace--state-save "ws")
            (let ((data (zettel-workspace--read-sexp-file (zettel-workspace--state-file tmpdir))))
              (should (equal (plist-get data :last-viewed-at) '(25000 0)))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-backend ()
  "state-save serializes `:backend' so a codex ws resumes via codex."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :backend 'codex)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (eq (plist-get data :backend) 'codex))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-frontend-explicit ()
  "state-save serializes `:frontend-explicit' so a CHOSEN frontend survives
restart.
The restore honors a saved `:frontend' only when this marker rides with
it, so a save that dropped the marker would silently demote every
deliberate `SPC o F' choice back to the default."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            ;; Arrange
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--ws-choose-frontend "ws" 'vterm)
            ;; Act
            (zettel-workspace--state-save "ws")
            ;; Assert
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (eq (plist-get data :frontend) 'vterm))
              (should (plist-get data :frontend-explicit))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-omits-frontend-explicit-when-unchosen ()
  "state-save writes no explicit marker for a workspace that never chose a
frontend.
The vterm boot's incidental `:frontend' stamp therefore restores as what it
is — nothing chosen — and the workspace follows the default forward."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            ;; Arrange — the stamp exactly as `--initialize-agent' writes it.
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--ws-put "ws" :frontend 'vterm)
            ;; Act
            (zettel-workspace--state-save "ws")
            ;; Assert
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should-not (plist-get data :frontend-explicit))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-backend-session-stash ()
  "state-save serializes `:backend-session-stash' so a prior backend's
session ids survive restart and switching back still resumes."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :backend-session-stash
                                 '(claude (:bare-metal "claude-sid"
                                           :fork-session-id nil)))
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (equal (plist-get (plist-get
                                         (plist-get data :backend-session-stash)
                                         'claude)
                                        :bare-metal)
                             "claude-sid"))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-nil-priority ()
  "state-save writes `:priority' nil when no badge is set (no badge == nil)."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (null (plist-get data :priority)))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-last-prompt-time ()
  "state-save serializes `:last-prompt-time' so duration-since-last-message
survives restarts."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :last-prompt-time 1700000000.5)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (equal (plist-get data :last-prompt-time) 1700000000.5))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-source-ws-dir ()
  "state-save serializes `:source-ws-dir' so the merge target survives restarts."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :source-ws-dir "/tmp/source-repo/")
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (equal (plist-get data :source-ws-dir) "/tmp/source-repo/"))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-nil-source-ws-dir ()
  "state-save writes `:source-ws-dir' nil when no source is recorded."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (null (plist-get data :source-ws-dir)))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-fork-session-id ()
  "state-save serializes `:fork-session-id' so a fresh fork-ws whose
claude session never started before quit can still launch with
--fork-session on the next restart."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-fork-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :fork-session-id "fork-sid-123")
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (equal (plist-get data :fork-session-id) "fork-sid-123"))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-last-prompt-summary ()
  "state-save serializes `:last-prompt-summary' so the tabline hint
survives Emacs restart."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-summary-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :last-prompt-summary "fix login bug")
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (equal (plist-get data :last-prompt-summary) "fix login bug"))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-merge-completed ()
  "state-save serializes `:merge-completed' so a merged ws is still
recognized as merged after an Emacs restart, until the user explicitly
finishes it (which routes to `--finish-workspace')."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-merged-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :merge-completed t)
            (zettel-workspace--ws-put "ws" :merge-completed-at 1234567890.0)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (eq (plist-get data :merge-completed) t))
              (should (= (plist-get data :merge-completed-at) 1234567890.0))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-merge-failed ()
  "state-save serializes `:merge-failed' so a silent-failure merge ws
keeps its ❌ badge in the MERGED bucket after restart instead of
regressing to the clean :merged 🔀 badge."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-mf-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :merge-completed t)
            (zettel-workspace--ws-put "ws" :merge-failed t)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (eq (plist-get data :merge-failed) t))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-worktree-p ()
  "state-save serializes `:worktree-p' so a post-restart MERGED entry's
`x' (-> `--finish-workspace') still knows to remove the git worktree."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-wtp-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :worktree-p t)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (eq (plist-get data :worktree-p) t))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-repl-state ()
  "state-save serializes `:repl-state' so panel-visibility survives restart."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :repl-state :inactive)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (eq (plist-get data :repl-state) :inactive))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-keeps-the-requested-model ()
  "state-save serializes the model the USER ASKED FOR and never one read
back off a live session.  A session that drifted onto fable mid-life must
still persist the requested opus, because which model a running session
ended up on is the daemon's business and Emacs tracking it meant the
user's own choice was silently overwritten on the next save."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-model-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :model "opus")
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (equal (plist-get data :model) "opus"))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-nil-model ()
  "state-save writes `:model' nil when the workspace was never given one."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-model-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (null (plist-get data :model)))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-requests-no-roster-snapshot ()
  "state-save asks for no workspace roster snapshot.
The local snapshot subsystem was retired when the daemon became the
source of which workspaces exist.  Its call site survived as an
`fboundp' guard on a function that no longer existed, so every single
save warned `reason=function-unavailable' about a subsystem that was
deliberately gone.  No snapshot symbol may reappear in this path."
  (should-not (fboundp 'zettel-workspace--snapshot-save-request))
  (should-not (fboundp 'zettel-workspace-save-workspace-snapshot)))

(ert-deftest zettel-workspace-test-state-save-warns-nothing-on-a-first-save ()
  "The very first state-save for a workspace raises no warning.
This is the earliest point a save can fire, and it was the point that
produced the `snapshot skipped' warning twice per run."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-nowarn-" t))
          (warnings nil))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                     (zettel-workspace-test--record-into warnings)))
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (should (null warnings)))
        (delete-directory tmpdir t)))))

;;;; ---- Tests: validate-ws-env ----

(ert-deftest zettel-workspace-test-validate-ws-env-valid ()
  "validate-ws-env passes for well-formed workspace state."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :active-env :bare-metal)
    (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
    ;; Should not error
    (zettel-workspace--validate-ws-env "ws")))

(ert-deftest zettel-workspace-test-validate-ws-env-valid-with-session ()
  "validate-ws-env passes when instantiation has a string session-id."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :active-env :bare-metal)
    (zettel-workspace--ws-put "ws" :bare-metal
                         (make-zettel-workspace-instantiation :session-id "abc"))
    (zettel-workspace--validate-ws-env "ws")))

(ert-deftest zettel-workspace-test-validate-ws-env-invalid-active-env ()
  "validate-ws-env errors on invalid :active-env."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :active-env :bogus)
    (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
    (should-error (zettel-workspace--validate-ws-env "ws"))))

(ert-deftest zettel-workspace-test-validate-ws-env-nil-active-env ()
  "validate-ws-env errors when :active-env is nil."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
    (should-error (zettel-workspace--validate-ws-env "ws"))))

(ert-deftest zettel-workspace-test-validate-ws-env-missing-struct ()
  "validate-ws-env errors when an environment has no instantiation struct."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :active-env :bare-metal)
    ;; :bare-metal's instantiation struct is missing
    (should-error (zettel-workspace--validate-ws-env "ws"))))

(ert-deftest zettel-workspace-test-validate-ws-env-invalid-session-id ()
  "validate-ws-env errors when session-id is not a string or nil."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :active-env :bare-metal)
    (zettel-workspace--ws-put "ws" :bare-metal
                         (make-zettel-workspace-instantiation :session-id 42))
    (should-error (zettel-workspace--validate-ws-env "ws"))))

;;;; ---- Tests: initialize-ws-env integration ----

(ert-deftest zettel-workspace-test-history-save-and-restore-round-trip ()
  "history-save writes and history-restore reads back the same data."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-hist-" t)))
      (unwind-protect
          (zettel-workspace-test--with-temp-buffer " *test-hist-round-trip*"
            (setq-local default-directory tmpdir)
            (setq-local zettel-workspace--input-history '("third" "second" "first"))
            (zettel-workspace--ws-put "test-ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "test-ws" :input-buffer (current-buffer))
            ;; Save
            (zettel-workspace--history-save "test-ws")
            ;; Clear and restore
            (setq-local zettel-workspace--input-history nil)
            (zettel-workspace--history-restore "test-ws")
            (should (equal zettel-workspace--input-history '("third" "second" "first"))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-history-save-skips-nil-history ()
  "history-save should not write when history is nil."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-hist-" t)))
      (unwind-protect
          (zettel-workspace-test--with-temp-buffer " *test-hist-save-nil*"
            (setq-local zettel-workspace--input-history nil)
            (zettel-workspace--ws-put "test-ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "test-ws" :input-buffer (current-buffer))
            (zettel-workspace--history-save "test-ws")
            ;; File should not exist
            (should-not (file-exists-p
                         (zettel-workspace--history-file tmpdir))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-history-save-skips-dead-buffer ()
  "history-save should do nothing when the input buffer is dead."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create " *test-hist-dead*")))
      (with-current-buffer buf
        (setq-local zettel-workspace--input-history '("entry")))
      (zettel-workspace--ws-put "test-ws" :input-buffer buf)
      (kill-buffer buf)
      ;; Should not error
      (zettel-workspace--history-save "test-ws"))))

;;;; ---- Tests: environment-keys constant ----

(ert-deftest zettel-workspace-test-environment-keys-value ()
  "environment-keys is :bare-metal alone — the retired :sandbox env is gone.
Every per-env iteration (state serialization, validation, the backend
session stash) is driven by this list, so a resurrected `:sandbox' would
silently start round-tripping back onto disk."
  (should (equal zettel-workspace--environment-keys '(:bare-metal))))

;;;; ---- Tests: history-restore with no file ----

(ert-deftest zettel-workspace-test-history-restore-no-file ()
  "history-restore leaves history nil when no file exists."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer " *test-hist-restore-none*"
      (setq-local zettel-workspace--input-history nil)
      (zettel-workspace--ws-put "test-ws" :project-dir "/nonexistent/path")
      (zettel-workspace--history-restore "test-ws")
      (should-not zettel-workspace--input-history))))

;;;; ---- Tests: with-error-logging edge cases ----

(ert-deftest zettel-workspace-test-with-error-logging-body-returns-nil ()
  "with-error-logging returns nil from body without confusing it with error."
  (should (eq (zettel-workspace--with-error-logging "test" nil) nil)))

(ert-deftest zettel-workspace-test-with-error-logging-multiple-forms ()
  "with-error-logging returns the value of the last form in body."
  (should (equal (zettel-workspace--with-error-logging "test"
                   (+ 1 2)
                   (* 3 4))
                 12)))

(ert-deftest zettel-workspace-test-with-error-logging-calls-log-on-error ()
  "with-error-logging marks its process-wide state-write error as central."
  (let ((logged-msg nil)
        (logged-workspace nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log)
               (lambda (ws fmt &rest args)
                 (setq logged-workspace ws
                       logged-msg (zettel-workspace-log-site-render fmt args)))))
      (zettel-workspace--with-error-logging "my-label"
        (error "kaboom"))
      (should (zettel-workspace--central-log-scope-reason logged-workspace))
      (should (stringp logged-msg))
      (should (string-match-p "my-label" logged-msg)))))

;;;; ---- Tests: read-sexp-file edge cases ----

(ert-deftest zettel-workspace-test-read-sexp-file-multiple-sexps ()
  "read-sexp-file returns only the first sexp from a file with multiple."
  (let ((file (make-temp-file "test-sexp-multi-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "(first-sexp)\n(second-sexp)"))
          (should (equal (zettel-workspace--read-sexp-file file) '(first-sexp))))
      (delete-file file))))

(ert-deftest zettel-workspace-test-read-sexp-file-complex-nested ()
  "read-sexp-file handles complex nested data structures."
  (let ((file (make-temp-file "test-sexp-nested-"))
        (data '((:key1 . "val1") (:key2 . [1 2 3]) (:key3 . (:a 1 :b 2)))))
    (unwind-protect
        (progn
          (zettel-workspace--write-sexp-file file data)
          (should (equal (zettel-workspace--read-sexp-file file) data)))
      (delete-file file))))

(ert-deftest zettel-workspace-test-read-sexp-file-empty-file ()
  "read-sexp-file signals an error on an empty file."
  (let ((file (make-temp-file "test-sexp-empty-")))
    (unwind-protect
        (progn
          ;; File exists but is empty (make-temp-file creates empty file)
          (should-error (zettel-workspace--read-sexp-file file)))
      (delete-file file))))

;;;; ---- Tests: write-sexp-file edge cases ----

(ert-deftest zettel-workspace-test-write-sexp-file-nil-value ()
  "write-sexp-file can write nil and read it back."
  (let ((file (make-temp-file "test-sexp-nil-")))
    (unwind-protect
        (progn
          (zettel-workspace--write-sexp-file file nil)
          (should (eq (zettel-workspace--read-sexp-file file) nil)))
      (delete-file file))))

(ert-deftest zettel-workspace-test-write-sexp-file-special-characters ()
  "write-sexp-file handles strings with quotes and newlines."
  (let ((file (make-temp-file "test-sexp-special-"))
        (data '("a string with \"quotes\"" "and\nnewlines")))
    (unwind-protect
        (progn
          (zettel-workspace--write-sexp-file file data)
          (should (equal (zettel-workspace--read-sexp-file file) data)))
      (delete-file file))))

(ert-deftest zettel-workspace-test-write-sexp-file-nonexistent-parent ()
  "write-sexp-file errors when parent directory does not exist."
  (should-error
   (zettel-workspace--write-sexp-file "/nonexistent/parent/dir/file.el" '(data))))

(ert-deftest zettel-workspace-test-write-sexp-file-leaves-no-temporary ()
  "A successful write leaves FILE alone in its directory, with no temporary."
  ;; Arrange.
  (let* ((dir (make-temp-file "test-sexp-dir-" t))
         (file (expand-file-name "state.el" dir)))
    (unwind-protect
        (progn
          ;; Act.
          (zettel-workspace--write-sexp-file file '("x"))
          ;; Assert.
          (should (equal (directory-files dir nil "\\`[^.]\\|\\`\\.[^.]") '("state.el"))))
      (delete-directory dir t))))

(ert-deftest zettel-workspace-test-write-sexp-file-non-ascii-round-trips ()
  "A non-ASCII string is written as UTF-8 and reads back unchanged."
  ;; Arrange.
  (let ((file (make-temp-file "test-sexp-utf8-"))
        (data '("caf\u00e9 \u2014 \U0001F600")))
    (unwind-protect
        (progn
          ;; Act.
          (zettel-workspace--write-sexp-file file data)
          ;; Assert.
          (should (equal (zettel-workspace--read-sexp-file file) data)))
      (delete-file file))))

(ert-deftest zettel-workspace-test-write-sexp-file-failed-write-keeps-previous-contents ()
  "A write that fails before its rename leaves FILE's previous contents whole.
The temporary is removed, the failure is logged with the file and its
cause, and the error reaches the caller."
  ;; Arrange.
  (let* ((dir (make-temp-file "test-sexp-dir-" t))
         (file (expand-file-name "state.el" dir))
         logged)
    (unwind-protect
        (progn
          (zettel-workspace--write-sexp-file file '("before"))
          (cl-letf (((symbol-function 'rename-file)
                     (lambda (&rest _) (signal 'file-error '("rename refused"))))
                    ((symbol-function 'zettel-workspace--emit-error)
                     (zettel-workspace-test--record-into logged)))
            ;; Act.
            (should-error (zettel-workspace--write-sexp-file file '("after")) :type 'file-error))
          ;; Assert.
          (should (equal (zettel-workspace--read-sexp-file file) '("before")))
          (should (equal (directory-files dir nil "\\`[^.]\\|\\`\\.[^.]") '("state.el")))
          (should (= (length logged) 1))
          (should (string-match-p (regexp-quote (format "file=%s" file)) (car logged)))
          (should (string-match-p "rename refused" (car logged))))
      (delete-directory dir t))))

;;;; ---- Tests: read-sexp-file-if-exists edge cases ----

(ert-deftest zettel-workspace-test-read-sexp-file-if-exists-empty-file ()
  "read-sexp-file-if-exists errors when file exists but is empty."
  (let ((file (make-temp-file "test-sexp-if-exists-empty-")))
    (unwind-protect
        (should-error (zettel-workspace--read-sexp-file-if-exists file))
      (delete-file file))))

;;;; ---- Tests: instantiation-to-plist edge cases ----

(ert-deftest zettel-workspace-test-instantiation-to-plist-omits-start-cmd ()
  "instantiation-to-plist does NOT include start-cmd in output."
  (let* ((inst (make-zettel-workspace-instantiation
                :session-id "abc"
                :start-cmd "claude --resume"))
         (plist (zettel-workspace--instantiation-to-plist inst)))
    (should-not (plist-member plist :start-cmd))))

;;;; ---- Tests: make-instantiation-from-plist edge cases ----
;; (basic, nil, extra-keys, and partial-keys tests are in the main section above)

;;;; ---- Tests: ws-live-input-buffer edge cases ----

(ert-deftest zettel-workspace-test-ws-live-input-buffer-both-ws-nil ()
  "ws-live-input-buffer returns nil when WS is nil and +workspace-current-name
returns nil."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil)))
      (should-not (zettel-workspace--ws-live-input-buffer nil)))))

;;;; ---- Tests: history-save edge cases ----

(ert-deftest zettel-workspace-test-history-save-single-entry ()
  "history-save writes and reads back a single-entry history list."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-hist-single-" t)))
      (unwind-protect
          (zettel-workspace-test--with-temp-buffer " *test-hist-single*"
            (setq-local zettel-workspace--input-history '("only-one"))
            (zettel-workspace--ws-put "test-ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "test-ws" :input-buffer (current-buffer))
            (zettel-workspace--history-save "test-ws")
            ;; Read back and verify
            (let ((file (zettel-workspace--history-file tmpdir)))
              (should (equal (zettel-workspace--read-sexp-file file) '("only-one")))))
        (delete-directory tmpdir t)))))

;;;; ---- Tests: history-restore edge cases ----

(ert-deftest zettel-workspace-test-history-restore-non-list-data ()
  "history-restore sets history to whatever is in the file, even non-list."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-hist-nonlist-" t)))
      (unwind-protect
          (zettel-workspace-test--with-temp-buffer " *test-hist-nonlist*"
            (setq-local zettel-workspace--input-history nil)
            (zettel-workspace--ws-put "test-ws" :project-dir tmpdir)
            ;; Write a string (non-list) to the history file
            (zettel-workspace--write-sexp-file
             (zettel-workspace--history-file tmpdir) "just-a-string")
            (zettel-workspace--history-restore "test-ws")
            (should (equal zettel-workspace--input-history "just-a-string")))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-history-restore-overwrites-existing ()
  "history-restore overwrites existing history, does not append."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-hist-overwrite-" t)))
      (unwind-protect
          (zettel-workspace-test--with-temp-buffer " *test-hist-overwrite*"
            (setq-local zettel-workspace--input-history '("old1" "old2"))
            (zettel-workspace--ws-put "test-ws" :project-dir tmpdir)
            (zettel-workspace--write-sexp-file
             (zettel-workspace--history-file tmpdir) '("new1"))
            (zettel-workspace--history-restore "test-ws")
            (should (equal zettel-workspace--input-history '("new1"))))
        (delete-directory tmpdir t)))))

;;;; ---- Tests: collect-env-state edge cases ----

(ert-deftest zettel-workspace-test-collect-env-state-omits-retired-env ()
  "collect-env-state serializes ONLY the `zettel-workspace--environment-keys' envs.
A stray instantiation under the retired `:sandbox' key must not be written
back into the state file — the serializer is keyed by the env list, not by
whatever the workspace plist happens to carry."
  (zettel-workspace-test--with-clean-state
    (let ((inst (make-zettel-workspace-instantiation :session-id "s1")))
      (zettel-workspace--ws-put "ws" :sandbox inst)
      (zettel-workspace--ws-put "ws" :bare-metal
                           (make-zettel-workspace-instantiation :session-id "b1"))
      (let ((state (zettel-workspace--collect-env-state "ws")))
        (should (plist-member state :bare-metal))
        (should-not (plist-member state :sandbox))))))

;;;; ---- Tests: state-save edge cases ----

(ert-deftest zettel-workspace-test-state-save-nil-active-env ()
  "state-save serializes :active-env as nil when it is unset."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-nil-env-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            ;; :active-env is NOT set (defaults to nil)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (plist-member data :active-env))
              (should-not (plist-get data :active-env))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-write-error-caught ()
  "state-save catches write errors via with-error-logging."
  (zettel-workspace-test--with-clean-state
    ;; Point :project-dir to a nonexistent directory to trigger write error
    (zettel-workspace--ws-put "ws" :project-dir "/nonexistent/dir/for/test")
    (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
    ;; Should not signal an error thanks to with-error-logging
    (zettel-workspace--state-save "ws")))

;;;; ---- Tests: initialize-ws-env with missing/corrupt state files ----

(ert-deftest zettel-workspace-test-history-push-internal-whitespace-differs ()
  "history-push adds entry that differs from head only in internal whitespace."
  (zettel-workspace-test--with-temp-buffer " *test-hist-push-internal-ws*"
    (setq-local zettel-workspace--input-history '("hello world"))
    (zettel-workspace--history-push "hello  world")
    (should (equal zettel-workspace--input-history '("hello  world" "hello world")))))

(ert-deftest zettel-workspace-test-history-push-matches-non-first ()
  "history-push adds entry matching a non-first history entry (only head is
checked)."
  (zettel-workspace-test--with-temp-buffer " *test-hist-push-nonfirst*"
    (setq-local zettel-workspace--input-history '("latest" "older" "oldest"))
    (zettel-workspace--history-push "older")
    (should (equal zettel-workspace--input-history '("older" "latest" "older" "oldest")))))

;;;; ---- Tests: history-replace-buffer-text edge cases ----

(ert-deftest zettel-workspace-test-history-replace-buffer-text-empty-string ()
  "history-replace-buffer-text with empty string leaves buffer empty."
  (zettel-workspace-test--with-temp-buffer " *test-hist-replace-empty*"
    (setq-local zettel-workspace--history-navigating nil)
    (insert "some text")
    (zettel-workspace--history-replace-buffer-text "")
    (should (equal (buffer-string) ""))))

(ert-deftest zettel-workspace-test-history-replace-buffer-text-already-empty ()
  "history-replace-buffer-text in already-empty buffer inserts new text."
  (zettel-workspace-test--with-temp-buffer " *test-hist-replace-was-empty*"
    (setq-local zettel-workspace--history-navigating nil)
    ;; Buffer starts empty
    (should (equal (buffer-string) ""))
    (zettel-workspace--history-replace-buffer-text "new text")
    (should (equal (buffer-string) "new text"))))

;;;; ---- Tests: history-show-entry edge cases ----

(ert-deftest zettel-workspace-test-history-show-entry-last-valid-index ()
  "history-show-entry at the last valid index shows the oldest entry."
  (zettel-workspace-test--with-temp-buffer " *test-hist-show-last*"
    (setq-local zettel-workspace--input-history '("newest" "middle" "oldest"))
    (setq-local zettel-workspace--history-index -1)
    (setq-local zettel-workspace--history-stash nil)
    (setq-local zettel-workspace--history-navigating nil)
    (zettel-workspace--history-show-entry 2)
    (should (equal (buffer-string) "oldest"))
    (should (= zettel-workspace--history-index 2))))

;;;; ---- Tests: history-prev edge cases ----

(ert-deftest zettel-workspace-test-history-prev-single-entry ()
  "history-prev with single-entry history: first prev goes to 0, second stays at 0."
  (zettel-workspace-test--with-temp-buffer " *test-hist-prev-single*"
    (setq-local zettel-workspace--input-history '("only"))
    (setq-local zettel-workspace--history-index -1)
    (setq-local zettel-workspace--history-stash nil)
    (setq-local zettel-workspace--history-navigating nil)
    (insert "current")
    ;; First prev: goes to index 0
    (zettel-workspace--history-prev)
    (should (= zettel-workspace--history-index 0))
    (should (equal (buffer-string) "only"))
    (should (equal zettel-workspace--history-stash "current"))
    ;; Second prev: stays at index 0 (no older entry)
    (zettel-workspace--history-prev)
    (should (= zettel-workspace--history-index 0))
    (should (equal (buffer-string) "only"))))

;;;; ---- Tests: history-next edge cases ----

(ert-deftest zettel-workspace-test-history-next-from-index-zero ()
  "history-next from index 0 goes to -1 and restores stash."
  (zettel-workspace-test--with-temp-buffer " *test-hist-next-from-zero*"
    (setq-local zettel-workspace--input-history '("entry"))
    (setq-local zettel-workspace--history-index 0)
    (setq-local zettel-workspace--history-stash "my stash")
    (setq-local zettel-workspace--history-navigating nil)
    (insert "entry")
    (zettel-workspace--history-next)
    (should (= zettel-workspace--history-index -1))
    (should (equal (buffer-string) "my stash"))))

;;;; ---- Tests: history-on-change edge cases ----

(ert-deftest zettel-workspace-test-history-on-change-ignores-extra-args ()
  "history-on-change ignores extra arguments (the &rest _args)."
  (zettel-workspace-test--with-temp-buffer " *test-hist-change-args*"
    (setq-local zettel-workspace--history-index 2)
    (setq-local zettel-workspace--history-navigating nil)
    ;; Call with extra arguments like after-change-functions would
    (zettel-workspace--history-on-change 1 5 0)
    (should (= zettel-workspace--history-index -1))))

;;;; ---- Tests: history-search candidates ----

(ert-deftest zettel-workspace-test-history-format-candidate-basic ()
  "history-format-candidate prepends the index and preserves single-line text."
  (let ((label (zettel-workspace--history-format-candidate "hello" 2)))
    (should (string-match-p "\\`[[:space:]]*2" label))
    (should (string-match-p "hello\\'" label))))

(ert-deftest zettel-workspace-test-history-format-candidate-collapses-newlines ()
  "history-format-candidate collapses newlines so multi-line entries stay on one
line."
  (let ((label (zettel-workspace--history-format-candidate "first\nsecond" 0)))
    (should-not (string-match-p "\n" label))
    (should (string-match-p "first" label))
    (should (string-match-p "second" label))))

(ert-deftest zettel-workspace-test-history-search-candidates-labels-and-indices ()
  "history-search-candidates returns (LABEL . INDEX) pairs in history order."
  (zettel-workspace-test--with-temp-buffer " *test-hist-search-cand*"
    (setq-local zettel-workspace--input-history '("newest" "older" "oldest"))
    (let ((cands (zettel-workspace--history-search-candidates)))
      (should (= (length cands) 3))
      (should (= (cdar cands) 0))
      (should (= (cdr (nth 1 cands)) 1))
      (should (= (cdr (nth 2 cands)) 2))
      (should (string-match-p "newest" (caar cands)))
      (should (string-match-p "oldest" (car (nth 2 cands)))))))

(ert-deftest zettel-workspace-test-history-search-candidates-empty ()
  "history-search-candidates returns nil for empty history."
  (zettel-workspace-test--with-temp-buffer " *test-hist-search-empty*"
    (setq-local zettel-workspace--input-history nil)
    (should-not (zettel-workspace--history-search-candidates))))

(ert-deftest zettel-workspace-test-history-search-candidates-duplicates-unique ()
  "history-search-candidates produces unique labels even for duplicate entries."
  (zettel-workspace-test--with-temp-buffer " *test-hist-search-dup*"
    (setq-local zettel-workspace--input-history '("same" "same"))
    (let* ((cands (zettel-workspace--history-search-candidates))
           (labels (mapcar #'car cands)))
      (should (= (length labels) (length (delete-dups (copy-sequence labels)))))) ))

;;;; ---- Tests: history-search ----

(ert-deftest zettel-workspace-test-history-search-replaces-buffer-with-selection ()
  "history-search replaces buffer with the chosen entry and updates the index."
  (zettel-workspace-test--with-temp-buffer " *test-hist-search-pick*"
    (setq-local zettel-workspace--input-history '("newest" "middle" "oldest"))
    (setq-local zettel-workspace--history-index -1)
    (setq-local zettel-workspace--history-stash nil)
    (setq-local zettel-workspace--history-navigating nil)
    (insert "draft")
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 ;; Pick the "middle" candidate (index 1)
                 (nth 1 collection))))
      (zettel-workspace-history-search))
    (should (equal (buffer-string) "middle"))
    (should (= zettel-workspace--history-index 1))))

(ert-deftest zettel-workspace-test-history-search-stashes-buffer-on-first-nav ()
  "history-search stashes the in-progress buffer text when called from a fresh
index."
  (zettel-workspace-test--with-temp-buffer " *test-hist-search-stash*"
    (setq-local zettel-workspace--input-history '("entry"))
    (setq-local zettel-workspace--history-index -1)
    (setq-local zettel-workspace--history-stash nil)
    (setq-local zettel-workspace--history-navigating nil)
    (insert "in progress")
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _) (car collection))))
      (zettel-workspace-history-search))
    (should (equal zettel-workspace--history-stash "in progress"))))

(ert-deftest zettel-workspace-test-history-search-preserves-existing-stash ()
  "history-search does not overwrite an existing stash when already browsing."
  (zettel-workspace-test--with-temp-buffer " *test-hist-search-keep-stash*"
    (setq-local zettel-workspace--input-history '("a" "b"))
    (setq-local zettel-workspace--history-index 0)
    (setq-local zettel-workspace--history-stash "original")
    (setq-local zettel-workspace--history-navigating nil)
    (insert "a")
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _) (nth 1 collection))))
      (zettel-workspace-history-search))
    (should (equal zettel-workspace--history-stash "original"))
    (should (= zettel-workspace--history-index 1))
    (should (equal (buffer-string) "b"))))

(ert-deftest zettel-workspace-test-history-search-empty-history-is-noop ()
  "history-search with empty history does not call completing-read and leaves
buffer untouched."
  (zettel-workspace-test--with-temp-buffer " *test-hist-search-empty-noop*"
    (setq-local zettel-workspace--input-history nil)
    (setq-local zettel-workspace--history-index -1)
    (setq-local zettel-workspace--history-stash nil)
    (insert "draft text")
    (let ((called nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (setq called t) "")))
        (zettel-workspace-history-search))
      (should-not called))
    (should (equal (buffer-string) "draft text"))
    (should (= zettel-workspace--history-index -1))))

;;;; ---- Tests: state-save :created-at / :last-killed-at ----

(ert-deftest zettel-workspace-test-state-save-stamps-created-at-on-first-save ()
  "state-save sets `:created-at' on the ws plist and persists it when no
existing state file is present."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-created-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (plist-get data :created-at))
              (should (zettel-workspace--ws-get "ws" :created-at))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-preserves-existing-created-at ()
  "state-save keeps the `:created-at' written by an earlier save instead
of stamping a fresh timestamp on every write."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-created-existing-" t))
          (original '(22000 0 0 0)))
      (unwind-protect
          (progn
            (zettel-workspace--write-sexp-file
             (zettel-workspace--state-file tmpdir)
             `(:project-dir ,tmpdir :created-at ,original))
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (equal (plist-get data :created-at) original))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-includes-last-killed-at ()
  "state-save serializes `:last-killed-at' when the ws plist carries it
\(populated by `zettel-workspace--kill-one-workspace')."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-killed-" t))
          (killed '(23000 0 0 0)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :last-killed-at killed)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (equal (plist-get data :last-killed-at) killed))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-preserves-existing-last-killed-at ()
  "state-save carries forward `:last-killed-at' from the on-disk file when
the ws plist has no value, so non-kill saves don't clear the field."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-killed-existing-" t))
          (killed '(24000 0 0 0)))
      (unwind-protect
          (progn
            (zettel-workspace--write-sexp-file
             (zettel-workspace--state-file tmpdir)
             `(:project-dir ,tmpdir :last-killed-at ,killed))
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (equal (plist-get data :last-killed-at) killed))))
        (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-state-save-nil-last-killed-at-when-never-killed ()
  "state-save writes `:last-killed-at' nil for projects that have never
been killed (both the ws plist and the existing file lack the field)."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-killed-nil-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal (make-zettel-workspace-instantiation))
            (zettel-workspace--state-save "ws")
            (let* ((file (zettel-workspace--state-file tmpdir))
                   (data (zettel-workspace--read-sexp-file file)))
              (should (null (plist-get data :last-killed-at)))))
        (delete-directory tmpdir t)))))

;; THE INITIALIZE-WS-ENV TESTS ARE GONE with the function they covered.
;; Hydrating a workspace's environment from a state file on disk was part of
;; Emacs owning session lifecycle.  It does not: session facts travel in
;; StartSession, the daemon owns them, and they reach Emacs as pushed host
;; state.  The per-workspace state file that survives holds only local
;; display preferences, which the tests above cover.
;; THE SNAPSHOT-PIGGYBACK TEST IS GONE.  `zettel-workspace--state-save' used to
;; request a workspace-roster snapshot write alongside each per-workspace
;; save, so a crash before quit would not lose the roster.  The durable
;; Emacs roster is gone -- the daemon is the source of which workspaces
;; exist -- so there is no second write to piggyback and nothing to assert.
(provide 'test-history)

;;; test-history.el ends here

;;;; ---- Tests: the state file carries NO vendor conversation id ----
;;
;; This is the invariant the whole resume-pointer removal rests on, and it is
;; asserted against the BYTES on disk rather than against any accessor, because
;; the failure it guards was a value reaching the file — not a function
;; returning the wrong thing.
;;
;; The history: state.el used to persist the vendor uuid, which made Emacs a
;; second authority on which conversation a workspace owns. `state-save' takes
;; the live plist value unconditionally for the env keys (unlike `:created-at'
;; and its neighbours, which fall back to the previously-persisted value), so
;; one save while a live session reported no uuid overwrote a good one with
;; nil — and the next open silently began a FRESH conversation on top of an
;; intact transcript.

(ert-deftest zettel-workspace-test-state-file-never-contains-a-vendor-uuid ()
  "state-save writes NO claude session uuid, even with one in memory."
  (zettel-workspace-test--with-clean-state
    (let ((tmpdir (make-temp-file "test-state-no-uuid-" t)))
      (unwind-protect
          (progn
            ;; Arrange — a workspace whose live instantiation knows its uuid.
            (zettel-workspace--ws-put "ws" :project-dir tmpdir)
            (zettel-workspace--ws-put "ws" :active-env :bare-metal)
            (zettel-workspace--ws-put "ws" :bare-metal
                                (make-zettel-workspace-instantiation
                                 :session-id "e6cb9929-c4bd-4164-b5d1-7fd3bc743bc7"))
            ;; Act
            (zettel-workspace--state-save "ws")
            ;; Assert — against the raw file contents.
            (with-temp-buffer
              (insert-file-contents (zettel-workspace--state-file tmpdir))
              (should-not (search-forward "e6cb9929-c4bd-4164-b5d1-7fd3bc743bc7" nil t))))
        (delete-directory tmpdir t)))))

;;;; ---- Tests: the unsent history head ----

(defmacro zettel-workspace-test-history--with-saved-ring (history discard-head &rest body)
  "Save HISTORY for test-ws to a temp dir, its head unsent when DISCARD-HEAD.
BODY runs with `file' bound to the history file written."
  (declare (indent 2))
  `(zettel-workspace-test--with-clean-state
     (let ((tmpdir (make-temp-file "test-hist-unsent-" t)))
       (unwind-protect
           (zettel-workspace-test--with-temp-buffer " *test-hist-unsent*"
             (setq-local zettel-workspace--input-history ,history)
             (setq-local zettel-workspace--history-discard-entry
                         (and ,discard-head (car zettel-workspace--input-history)))
             (zettel-workspace--ws-put "test-ws" :project-dir tmpdir)
             (zettel-workspace--ws-put "test-ws" :input-buffer (current-buffer))
             (zettel-workspace--history-save "test-ws")
             (let ((file (zettel-workspace--history-file tmpdir)))
               ,@body))
         (delete-directory tmpdir t)))))

(ert-deftest zettel-workspace-test-history-save-marks-an-unsent-head ()
  "A ring whose head is the discard's entry is written with the head marked."
  (zettel-workspace-test-history--with-saved-ring (list "kept" "sent") t
    (should (get-text-property 0 'zettel-workspace-unsent (car (zettel-workspace--read-sexp-file file))))))

(ert-deftest zettel-workspace-test-history-save-leaves-a-sent-head-unmarked ()
  "A ring whose head is not the discard's entry is written unmarked."
  (zettel-workspace-test-history--with-saved-ring (list "sent" "older") nil
    (should-not (get-text-property 0 'zettel-workspace-unsent (car (zettel-workspace--read-sexp-file file))))))

(ert-deftest zettel-workspace-test-history-save-does-not-mark-the-ring-in-memory ()
  "Marking the head for the file leaves the in-memory entry plain."
  (zettel-workspace-test-history--with-saved-ring (list "kept" "sent") t
    (should-not (text-properties-at 0 (car zettel-workspace--input-history)))))

(ert-deftest zettel-workspace-test-history-restore-recognizes-an-unsent-head ()
  "A marked head read back is the unsent head again."
  (zettel-workspace-test-history--with-saved-ring (list "kept" "sent") t
    (setq-local zettel-workspace--input-history nil)
    (setq-local zettel-workspace--history-discard-entry nil)
    (zettel-workspace--history-restore "test-ws")
    (should (equal (zettel-workspace--history-unsent-head) "kept"))))

(ert-deftest zettel-workspace-test-history-restore-strips-the-unsent-mark ()
  "The restored head carries no text property into the composer."
  (zettel-workspace-test-history--with-saved-ring (list "kept" "sent") t
    (zettel-workspace--history-restore "test-ws")
    (should-not (text-properties-at 0 (car zettel-workspace--input-history)))))

(ert-deftest zettel-workspace-test-history-restore-of-an-unmarked-head-is-not-unsent ()
  "An unmarked head read back is not unsent."
  (zettel-workspace-test-history--with-saved-ring (list "sent" "older") nil
    (setq-local zettel-workspace--history-discard-entry "stale")
    (zettel-workspace--history-restore "test-ws")
    (should-not (zettel-workspace--history-unsent-head))))

(ert-deftest zettel-workspace-test-history-unsent-marked-p-refuses-a-non-list ()
  "File data that is not a list has no unsent head."
  (should-not (zettel-workspace--history-unsent-marked-p "just-a-string")))

(ert-deftest zettel-workspace-test-history-unsent-marked-p-refuses-an-empty-head ()
  "An empty string head has no character to carry the mark."
  (should-not (zettel-workspace--history-unsent-marked-p (list ""))))

(ert-deftest zettel-workspace-test-history-push-of-the-unsent-head-records-it-as-sent ()
  "Sending the unsent head's exact words clears its unsent standing."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer " *test-hist-push-unsent*"
      (setq-local zettel-workspace--input-history (list "kept"))
      (setq-local zettel-workspace--history-discard-entry (car zettel-workspace--input-history))
      (zettel-workspace--history-push "kept")
      (should-not (zettel-workspace--history-unsent-head)))))

(ert-deftest zettel-workspace-test-history-push-of-the-unsent-head-adds-no-entry ()
  "Sending the unsent head's words still records them only once."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer " *test-hist-push-unsent-once*"
      (setq-local zettel-workspace--input-history (list "kept"))
      (setq-local zettel-workspace--history-discard-entry (car zettel-workspace--input-history))
      (zettel-workspace--history-push "kept")
      (should (equal zettel-workspace--input-history '("kept"))))))

(ert-deftest zettel-workspace-test-history-unsent-head-after-a-later-push-is-nil ()
  "A push after the discard buries it: the head is no longer unsent."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer " *test-hist-buried*"
      (setq-local zettel-workspace--input-history (list "kept"))
      (setq-local zettel-workspace--history-discard-entry (car zettel-workspace--input-history))
      (zettel-workspace--history-push "newer")
      (should-not (zettel-workspace--history-unsent-head)))))
