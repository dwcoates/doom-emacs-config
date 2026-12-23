;;; test-workspace.el --- ERT tests for Zettel workspace.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the workspace state encapsulation API in workspace.el.
;; One edge case per test, AAA structure.
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-workspace.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;; `defvar' with no value marks a symbol special only within the file that
;; carries it, so workspace.el's declaration does not reach this file — a
;; `let' here would bind lexically and never meet the dynamic binding
;; `zettel-workspace--ws-remove-buffer' establishes.  Redeclare it to test that.
(defvar persp-autokill-buffer-on-remove)

;;;; ---- Tests: ws-get / ws-put (moved from test-core.el) ----

(ert-deftest zettel-workspace-test-ws-get-nonexistent-workspace ()
  "ws-get on non-existent workspace should return nil."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--ws-get "nonexistent" :status))))

(ert-deftest zettel-workspace-test-ws-get-nonexistent-key ()
  "ws-get for non-existent key on existing workspace should return nil."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :status "active")
    (should-not (zettel-workspace--ws-get "ws1" :nonexistent-key))))

(ert-deftest zettel-workspace-test-ws-get-zero-value ()
  "ws-get should return 0 when key is set to 0 (not confuse with nil)."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :counter 0)
    (should (equal (zettel-workspace--ws-get "ws1" :counter) 0))))

(ert-deftest zettel-workspace-test-ws-get-empty-string-value ()
  "ws-get should return empty string when key is set to empty string."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :name "")
    (should (equal (zettel-workspace--ws-get "ws1" :name) ""))))

;;;; ---- Tests: ws-plist --------------------------------------------------

(ert-deftest zettel-workspace-test-ws-plist-returns-complete-copy ()
  "ws-plist returns every field without exposing the owned top-level plist."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-put "ws1" :priority :p1)
    (let ((snapshot (zettel-workspace--ws-plist "ws1")))
      (should (equal (plist-get snapshot :project-dir) "/tmp/ws1"))
      (should (eq (plist-get snapshot :priority) :p1))
      (setf (plist-get snapshot :priority) :p9)
      (should (eq (zettel-workspace--ws-get "ws1" :priority) :p1)))))

(ert-deftest zettel-workspace-test-ws-plist-allows-known-tombstone ()
  "ws-plist keeps identity state queryable after a workspace tombstones."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-del "ws1")
    (let ((snapshot (zettel-workspace--ws-plist "ws1")))
      (should (equal (plist-get snapshot :project-dir) "/tmp/ws1"))
      (should (plist-get snapshot :killed-at)))))

(ert-deftest zettel-workspace-test-ws-plist-rejects-unknown-workspace ()
  "ws-plist makes an invalid serialization target fail loudly."
  (zettel-workspace-test--with-clean-state
    (should-error (zettel-workspace--ws-plist "missing") :type 'user-error)))

;;;; ---- Tests: ws-holding ------------------------------------------------

(ert-deftest zettel-workspace-test-ws-holding-finds-the-workspace-whose-key-holds-the-token ()
  "The live workspace holding TOKEN under KEY is found, by identity."
  (zettel-workspace-test--with-clean-state
    (let ((token (list 'x)))
      (zettel-workspace--ws-put "a" :project-dir "/tmp/a/")
      (zettel-workspace--ws-put "b" :project-dir "/tmp/b/")
      (zettel-workspace--ws-put "b" :tok token)
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("a" "b"))))
        (should (equal (zettel-workspace--ws-holding :tok token) "b"))))))

(ert-deftest zettel-workspace-test-ws-holding-answers-nil-when-no-workspace-holds-the-token ()
  "An equal but distinct token is not the one held, and nil is answered."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "a" :project-dir "/tmp/a/")
    (zettel-workspace--ws-put "a" :tok (list 'x))
    (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("a"))))
      (should-not (zettel-workspace--ws-holding :tok (list 'x))))))

;;;; ---- Tests: ws-of-composer --------------------------------------------

(ert-deftest zettel-workspace-test-ws-of-composer-answers-the-new-name-after-a-rename ()
  "A renamed workspace's composer is found under the name it has now."
  (zettel-workspace-test--with-clean-state
    (let ((composer (generate-new-buffer " composer")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "old" :project-dir "/tmp/old/")
            (zettel-workspace--ws-put "old" :input-buffer composer)
            (zettel-workspace--ws-rename-state "old" "new" "/tmp/new/")
            (should (equal (zettel-workspace--ws-of-composer composer) "new")))
        (kill-buffer composer)))))

(ert-deftest zettel-workspace-test-ws-of-composer-answers-nil-for-a-buffer-no-workspace-owns ()
  "A buffer that is no live workspace's composer is owned by none."
  (zettel-workspace-test--with-clean-state
    (let ((composer (generate-new-buffer " composer"))
          (other (generate-new-buffer " other")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "a" :project-dir "/tmp/a/")
            (zettel-workspace--ws-put "a" :input-buffer composer)
            (should-not (zettel-workspace--ws-of-composer other)))
        (kill-buffer composer)
        (kill-buffer other)))))

(ert-deftest zettel-workspace-test-ws-of-composer-answers-nil-once-the-workspace-is-tombstoned ()
  "A tombstoned workspace owns no composer, whatever buffer it held."
  (zettel-workspace-test--with-clean-state
    (let ((composer (generate-new-buffer " composer")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "a" :project-dir "/tmp/a/")
            (zettel-workspace--ws-put "a" :input-buffer composer)
            (zettel-workspace--ws-del "a")
            (should-not (zettel-workspace--ws-of-composer composer)))
        (kill-buffer composer)))))

;;;; ---- Tests: ws-move-dir ----------------------------------------------

(ert-deftest zettel-workspace-test-ws-move-dir-moves-the-state-and-its-buffers ()
  "A moved directory moves the workspace's dir, its hash, and its buffers."
  (zettel-workspace-test--with-clean-state
    (let* ((root (make-temp-file "ws-move" t))
           (old (expand-file-name "old" root))
           (new (expand-file-name "new" root))
           (visiting nil)
           (dired nil))
      (unwind-protect
          (progn
            (make-directory new)
            (with-temp-file (expand-file-name "a.txt" new) (insert "a"))
            (zettel-workspace--ws-put "w" :project-dir old)
            (zettel-workspace--ws-put "w" :ws-dir-hash "stale")
            (setq visiting (generate-new-buffer " visiting"))
            (with-current-buffer visiting
              (setq buffer-file-name (expand-file-name "a.txt" old)
                    default-directory (file-name-as-directory old)))
            (setq dired (generate-new-buffer " cwd"))
            (with-current-buffer dired
              (setq default-directory (file-name-as-directory (expand-file-name "sub" old))))
            ;; Act
            (should (zettel-workspace--ws-move-dir "w" new))
            ;; Assert
            (should (equal (zettel-workspace--ws-get "w" :project-dir) (zettel-workspace--path-canonical new)))
            (should-not (zettel-workspace--ws-get "w" :ws-dir-hash))
            (with-current-buffer visiting
              (should (equal buffer-file-name
                             (concat (file-name-as-directory (zettel-workspace--path-canonical new)) "a.txt")))
              (should-not (buffer-modified-p)))
            (with-current-buffer dired
              (should (string-suffix-p "/sub/" default-directory))
              (should (string-prefix-p (file-name-as-directory (zettel-workspace--path-canonical new)) default-directory))))
        (when (buffer-live-p visiting) (kill-buffer visiting))
        (when (buffer-live-p dired) (kill-buffer dired))
        (delete-directory root t)))))

(ert-deftest zettel-workspace-test-ws-move-dir-to-where-it-stands-moves-nothing ()
  "A row naming the directory the workspace already has changes nothing."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "w" :project-dir "/w/a")
    (zettel-workspace--ws-put "w" :ws-dir-hash "kept")
    ;; Act
    (should-not (zettel-workspace--ws-move-dir "w" "/w/a"))
    ;; Assert
    (should (equal (zettel-workspace--ws-get "w" :ws-dir-hash) "kept"))))

(ert-deftest zettel-workspace-test-ws-move-dir-leaves-a-sibling-directory-alone ()
  "A buffer in a directory that merely shares the old one's prefix stays."
  (zettel-workspace-test--with-clean-state
    (let ((sibling (generate-new-buffer " sibling")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "w" :project-dir "/w/foo")
            (with-current-buffer sibling (setq default-directory "/w/foo-bar/"))
            ;; Act
            (cl-letf (((symbol-function 'zettel-workspace--path-canonical) #'directory-file-name))
              (zettel-workspace--ws-move-dir "w" "/w/baz"))
            ;; Assert
            (with-current-buffer sibling (should (equal default-directory "/w/foo-bar/"))))
        (kill-buffer sibling)))))

(ert-deftest zettel-workspace-test-ws-move-dir-refuses-an-unknown-workspace ()
  "Moving a workspace the registry does not know is refused."
  (zettel-workspace-test--with-clean-state
    (should-error (zettel-workspace--ws-move-dir "missing" "/w/x") :type 'user-error)))

(ert-deftest zettel-workspace-test-ws-move-dir-refuses-a-blank-directory ()
  "A blank directory is refused before anything changes."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "w" :project-dir "/w/a")
    (should-error (zettel-workspace--ws-move-dir "w" "") :type 'user-error)
    (should (equal (zettel-workspace--ws-get "w" :project-dir) "/w/a"))))

;;;; ---- Tests: ws-rename-state -------------------------------------------

(ert-deftest zettel-workspace-test-ws-rename-state-moves-complete-live-state ()
  "State rename moves the full plist, rewrites its dir, and clears its dir hash."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "old" :project-dir "/old/path")
    (zettel-workspace--ws-put "old" :priority :p1)
    (zettel-workspace--ws-put "old" :ws-dir-hash "stale")
    (cl-letf (((symbol-function 'zettel-workspace--path-canonical)
               (lambda (path) (concat "CANON:" path))))
      (should (equal (zettel-workspace--ws-rename-state
                      "old" "new" "/new/path")
                     "new")))
    (should-not (zettel-workspace--ws-known-p "old"))
    (should (zettel-workspace--ws-live-p "new"))
    (should (eq (zettel-workspace--ws-get "new" :priority) :p1))
    (should (equal (zettel-workspace--ws-get "new" :project-dir)
                   "CANON:/new/path"))
    (should-not (zettel-workspace--ws-get "new" :ws-dir-hash))))

(ert-deftest zettel-workspace-test-ws-rename-state-rejects-unknown-source ()
  "State rename rejects an unregistered source without creating a target."
  (zettel-workspace-test--with-clean-state
    (should-error
     (zettel-workspace--ws-rename-state "missing" "new" "/new/path")
     :type 'user-error)
    (should-not (zettel-workspace--ws-known-p "new"))))

(ert-deftest zettel-workspace-test-ws-rename-state-rejects-tombstoned-source ()
  "State rename does not resurrect a tombstone under a new name."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "old" :project-dir "/old/path")
    (zettel-workspace--ws-del "old")
    (should-error
     (zettel-workspace--ws-rename-state "old" "new" "/new/path")
     :type 'user-error)
    (should (zettel-workspace--ws-tombstoned-p "old"))
    (should-not (zettel-workspace--ws-known-p "new"))))

(ert-deftest zettel-workspace-test-ws-rename-state-rejects-known-target-atomically ()
  "Target collision leaves both workspace records byte-for-byte unchanged."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "old" :project-dir "/old/path")
    (zettel-workspace--ws-put "new" :project-dir "/occupied/path")
    (let ((old-before (zettel-workspace--ws-plist "old"))
          (new-before (zettel-workspace--ws-plist "new")))
      (should-error
       (zettel-workspace--ws-rename-state "old" "new" "/new/path")
       :type 'user-error)
      (should (equal (zettel-workspace--ws-plist "old") old-before))
      (should (equal (zettel-workspace--ws-plist "new") new-before)))))

(ert-deftest zettel-workspace-test-ws-rename-state-canonicalizes-before-mutation ()
  "A project-dir resolution error leaves the source registered and target absent."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "old" :project-dir "/old/path")
    (cl-letf (((symbol-function 'zettel-workspace--path-canonical)
               (lambda (_path) (error "cannot canonicalize"))))
      (should-error
       (zettel-workspace--ws-rename-state "old" "new" "/new/path")
       :type 'error))
    (should (zettel-workspace--ws-live-p "old"))
    (should-not (zettel-workspace--ws-known-p "new"))))

(ert-deftest zettel-workspace-test-ws-rename-state-renames-a-walks-origin-and-landing ()
  "A rename carries a running recency walk\='s origin and landing to the new name."
  (dolist (slot '(zettel-workspace--recency-walk-origin zettel-workspace--recency-walk-landing))
    ;; Arrange
    (zettel-workspace-test--with-clean-state
      (zettel-workspace--ws-put "old" :project-dir "/old/path")
      (let ((zettel-workspace--recency-walk-origin (and (eq slot 'zettel-workspace--recency-walk-origin) "old"))
            (zettel-workspace--recency-walk-landing (and (eq slot 'zettel-workspace--recency-walk-landing) "old")))
        ;; Act
        (zettel-workspace--ws-rename-state "old" "new" "/new/path")
        ;; Assert
        (should (equal (symbol-value slot) "new"))))))

(ert-deftest zettel-workspace-test-ws-rename-state-rejected-leaves-the-walk ()
  "A rejected rename leaves a running walk\='s origin untouched."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "old" :project-dir "/old/path")
    (zettel-workspace--ws-put "new" :project-dir "/occupied/path")
    (let ((zettel-workspace--recency-walk-origin "old"))
      ;; Act
      (should-error (zettel-workspace--ws-rename-state "old" "new" "/new/path")
                    :type 'user-error)
      ;; Assert
      (should (equal zettel-workspace--recency-walk-origin "old")))))

;;;; ---- Tests: ws-rewrite-source-back-refs -------------------------------

(ert-deftest zettel-workspace-test-ws-rewrite-source-back-refs-targets-matches-only ()
  "Back-ref rewrite updates matching peers, clears their cache, and returns count."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "match" :project-dir "/match")
    (zettel-workspace--ws-put "match" :source-ws-dir "/source/old")
    (zettel-workspace--ws-put "match" :source-ws-name "old")
    (zettel-workspace--ws-put "other" :project-dir "/other")
    (zettel-workspace--ws-put "other" :source-ws-dir "/source/other")
    (zettel-workspace--ws-put "other" :source-ws-name "other")
    (zettel-workspace--ws-put "root" :project-dir "/root")
    (cl-letf (((symbol-function 'zettel-workspace--path-canonical)
               (lambda (path) (concat "CANON:" path))))
      (should (= 1 (zettel-workspace--ws-rewrite-source-back-refs
                    "/source/old" "/source/new"))))
    (should (equal (zettel-workspace--ws-get "match" :source-ws-dir)
                   "CANON:/source/new"))
    (should-not (zettel-workspace--ws-get "match" :source-ws-name))
    (should (equal (zettel-workspace--ws-get "other" :source-ws-dir)
                   "/source/other"))
    (should (equal (zettel-workspace--ws-get "other" :source-ws-name)
                   "other"))
    (should-not (zettel-workspace--ws-get "root" :source-ws-dir))))

(ert-deftest zettel-workspace-test-ws-rewrite-source-back-refs-updates-tombstones ()
  "Historical source identity is corrected even on tombstoned peers."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "child" :project-dir "/child")
    (zettel-workspace--ws-put "child" :source-ws-dir "/source/old")
    (zettel-workspace--ws-del "child")
    (should (= 1 (zettel-workspace--ws-rewrite-source-back-refs
                  "/source/old" "/source/new")))
    (should (zettel-workspace--ws-tombstoned-p "child"))
    (should (equal (zettel-workspace--ws-get "child" :source-ws-dir)
                   (zettel-workspace--path-canonical "/source/new")))))

(ert-deftest zettel-workspace-test-ws-rewrite-source-back-refs-rejects-identical-dirs ()
  "Canonical no-change requests fail before clearing any cached source name."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "child" :project-dir "/child")
    (zettel-workspace--ws-put "child" :source-ws-dir "/source")
    (zettel-workspace--ws-put "child" :source-ws-name "parent")
    (cl-letf (((symbol-function 'zettel-workspace--path-canonical)
               (lambda (_path) "SAME")))
      (should-error
       (zettel-workspace--ws-rewrite-source-back-refs "/old" "/new")
       :type 'user-error))
    (should (equal (zettel-workspace--ws-get "child" :source-ws-dir)
                   "/source"))
    (should (equal (zettel-workspace--ws-get "child" :source-ws-name)
                   "parent"))))

(ert-deftest zettel-workspace-test-ws-rewrite-source-back-refs-logs-peer-workspace ()
  "Each rewrite log is scoped to the peer whose back-reference changed."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "child" :project-dir "/child")
    (zettel-workspace--ws-put "child" :source-ws-dir "/source/old")
    (let (calls)
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (lambda (ws fmt &rest args)
                   (push (list ws (zettel-workspace-log-site-render fmt args)) calls))))
        (zettel-workspace--ws-rewrite-source-back-refs
         "/source/old" "/source/new"))
      (should
       (cl-find-if
        (lambda (call)
          (and (equal (car call) "child")
               (string-match-p "REWROTE" (cadr call))))
        calls)))))

(ert-deftest zettel-workspace-test-ws-put-new-workspace ()
  "ws-put to a brand new workspace should create the entry."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "new-ws" :status "ready")
    (should (equal (zettel-workspace--ws-get "new-ws" :status) "ready"))))

(ert-deftest zettel-workspace-test-ws-put-overwrite ()
  "ws-put should overwrite an existing key."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :status "old")
    (zettel-workspace--ws-put "ws1" :status "new")
    (should (equal (zettel-workspace--ws-get "ws1" :status) "new"))))

(ert-deftest zettel-workspace-test-ws-put-nil-value ()
  "ws-put with nil value should set key to nil."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :status "active")
    (zettel-workspace--ws-put "ws1" :status nil)
    (should-not (zettel-workspace--ws-get "ws1" :status))))

(ert-deftest zettel-workspace-test-ws-put-multiple-keys ()
  "ws-put should support multiple keys on the same workspace."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :status "ready")
    (zettel-workspace--ws-put "ws1" :priority "p1")
    (zettel-workspace--ws-put "ws1" :counter 42)
    (should (equal (zettel-workspace--ws-get "ws1" :status) "ready"))
    (should (equal (zettel-workspace--ws-get "ws1" :priority) "p1"))
    (should (equal (zettel-workspace--ws-get "ws1" :counter) 42))))

(ert-deftest zettel-workspace-test-ws-put-stub-create-emits-noisy-log ()
  "ws-put that creates a fresh entry with a non-:project-dir key should
emit a noisy unconditional log at info."
  (zettel-workspace-test--with-clean-state
    (let ((log-calls nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws site &rest values)
                   (push (list ws (zettel-workspace-log-site-render site values) values)
                         log-calls))))
        (zettel-workspace--ws-put "stub-ws" :priority "p1"))
      (should (= 1 (length log-calls)))
      (should (string-match-p "STUB-CREATE" (nth 1 (car log-calls)))))))

(ert-deftest zettel-workspace-test-ws-put-stub-create-log-routes-globally ()
  "The stub-create record is emitted to the reasoned central scope.
Its subject IS that the entry has no `:project-dir', which is exactly what
denies it a durable sink, so the global sink is the record's correct
destination and the name travels in the message text instead."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((log-calls nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws site &rest values)
                   (push (list ws (zettel-workspace-log-site-render site values) values)
                         log-calls))))
        ;; Act
        (zettel-workspace--ws-put "stub-ws" :priority "p1"))
      ;; Assert
      (should (zettel-workspace--central-log-scope-reason (nth 0 (car log-calls)))))))

(ert-deftest zettel-workspace-test-ws-put-stub-create-names-the-workspace ()
  "Routing the stub-create record globally must not lose the workspace name."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((log-calls nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws site &rest values)
                   (push (list ws (zettel-workspace-log-site-render site values) values)
                         log-calls))))
        ;; Act
        (zettel-workspace--ws-put "stub-ws" :priority "p1"))
      ;; Assert
      (should (member "stub-ws" (nth 2 (car log-calls)))))))


(ert-deftest zettel-workspace-test-ws-put-project-dir-first-no-log ()
  "ws-put that creates an entry by setting :project-dir as the first key
should not emit the stub-create log."
  (zettel-workspace-test--with-clean-state
    (let ((log-calls nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws site &rest values)
                   (push (list ws (zettel-workspace-log-site-render site values) values)
                         log-calls))))
        (zettel-workspace--ws-put "good-ws" :project-dir "/some/dir"))
      (should (null log-calls)))))

(ert-deftest zettel-workspace-test-ws-put-existing-entry-no-log ()
  "ws-put on an existing entry should not emit the stub-create log
even when writing a non-:project-dir key on an entry that itself
has no :project-dir (no new entry is being created)."
  (zettel-workspace-test--with-clean-state
    ;; Seed an entry via :project-dir first so it exists.
    (zettel-workspace--ws-put "ws1" :project-dir "/some/dir")
    (let ((log-calls nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws site &rest values)
                   (push (list ws (zettel-workspace-log-site-render site values) values)
                         log-calls))))
        (zettel-workspace--ws-put "ws1" :priority "p1"))
      (should (null log-calls)))))

(ert-deftest zettel-workspace-test-ws-put-stub-log-includes-caller-trace ()
  "Stub-create log payload should include a caller-trace string so the
producer of the leak can be identified from the message alone."
  (zettel-workspace-test--with-clean-state
    (let ((log-calls nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws site &rest values)
                   (push (list ws (zettel-workspace-log-site-render site values) values)
                         log-calls))))
        (zettel-workspace--ws-put "stub-ws" :priority "p1"))
      (should (= 1 (length log-calls)))
      (let* ((args (nth 2 (car log-calls)))
             (trace (car (last args))))
        (should (stringp trace))
        (should (> (length trace) 0))))))

;;;; ---- Tests: --ws-caller-trace ----

(defun zettel-workspace-test-ws--trace-outer ()
  "Call the traced inner function, so the trace names this one."
  (zettel-workspace-test-ws--trace-inner))

(defun zettel-workspace-test-ws--trace-inner ()
  "Ask for a caller trace that skips this function as recording machinery."
  (zettel-workspace--ws-caller-trace '(zettel-workspace-test-ws--trace-inner)))

(defun zettel-workspace-test-ws--trace-deep (n)
  "Recurse N more times, then return a caller trace skipping nothing."
  (if (> n 0)
      (zettel-workspace-test-ws--trace-deep (1- n))
    (zettel-workspace--ws-caller-trace nil)))

(ert-deftest zettel-workspace-test-ws-caller-trace-leaves-out-the-skipped-frames ()
  "The trace starts at the first caller outside SKIP and the helper itself."
  ;; Act
  (let ((trace (zettel-workspace-test-ws--trace-outer)))
    ;; Assert
    (should (string-prefix-p "zettel-workspace-test-ws--trace-outer <- " trace))))

(ert-deftest zettel-workspace-test-ws-caller-trace-names-at-most-eight-frames ()
  "A deep stack is cut to its eight innermost named frames."
  ;; Act
  (let ((trace (zettel-workspace-test-ws--trace-deep 12)))
    ;; Assert
    (should (equal (split-string trace " <- ")
                   (make-list 8 "zettel-workspace-test-ws--trace-deep")))))

(ert-deftest zettel-workspace-test-ws-put-stub-trace-is-the-shared-caller-trace ()
  "The stub-create record carries `zettel-workspace--ws-caller-trace', asked to
skip `--ws-put'."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((log-calls nil) (skips nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws site &rest values)
                   (push (list ws (zettel-workspace-log-site-render site values) values)
                         log-calls)))
                ((symbol-function 'zettel-workspace--ws-caller-trace)
                 (lambda (skip) (push skip skips) "shared-trace")))
        ;; Act
        (zettel-workspace--ws-put "stub-ws" :priority "p1"))
      ;; Assert
      (should (equal skips '((zettel-workspace--ws-put))))
      (should (equal "shared-trace" (car (last (nth 2 (car log-calls)))))))))

;;;; ---- Tests: the perspective kill record ----

(defvar persp-before-kill-functions)

(defun zettel-workspace-test-ws--kill-caller (persp)
  "Run the kill record for PERSP the way persp-mode's kill does."
  (run-hook-with-args 'zettel-workspace-test-ws--kill-hook persp))

(defvar zettel-workspace-test-ws--kill-hook '(zettel-workspace--ws-record-persp-kill)
  "A stand-in for `persp-before-kill-functions'.")

(defmacro zettel-workspace-test-ws--with-kill-records (records &rest body)
  "Run BODY collecting each kill record's message into RECORDS."
  (declare (indent 1))
  `(let ((,records nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-persp-name) (lambda (persp) (car persp)))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (scope fmt &rest args)
                  (push (cons scope (zettel-workspace-log-site-render fmt args)) ,records))))
       ,@body)))

(ert-deftest zettel-workspace-test-ws-a-persp-kill-is-recorded-with-its-caller ()
  "A kill names the perspective, the command, and the caller outside the recording."
  (zettel-workspace-test-ws--with-kill-records records
    ;; Act
    (let ((this-command 'some-kill-command))
      (zettel-workspace-test-ws--kill-caller '("alpha")))
    ;; Assert
    (should (= 1 (length records)))
    (should (string-prefix-p
             "elisp.workspace.persp-kill: ws=alpha command=some-kill-command callers=zettel-workspace-test-ws--kill-caller <- "
             (cdar records)))))

(ert-deftest zettel-workspace-test-ws-a-persp-kill-is-recorded-centrally ()
  "The kill record goes to the central log, since no workspace may own the kill."
  (zettel-workspace-test-ws--with-kill-records records
    ;; Act
    (zettel-workspace--ws-record-persp-kill '("alpha"))
    ;; Assert
    (should (equal (caar records) zettel-workspace--ws-persp-kill-scope))))

(ert-deftest zettel-workspace-test-ws-a-persp-kill-trace-is-the-shared-caller-trace ()
  "The kill record carries `zettel-workspace--ws-caller-trace', skipping the
recording frames."
  (zettel-workspace-test-ws--with-kill-records records
    ;; Arrange
    (let ((skips nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-caller-trace)
                 (lambda (skip) (push skip skips) "shared-trace")))
        ;; Act
        (zettel-workspace--ws-record-persp-kill '("alpha")))
      ;; Assert
      (should (equal skips '((zettel-workspace--ws-record-persp-kill run-hook-with-args))))
      (should (string-suffix-p "callers=shared-trace" (cdar records))))))

(ert-deftest zettel-workspace-test-ws-the-persp-kill-record-is-registered-when-persp-mode-loads ()
  "Loading persp-mode puts the kill record on `persp-before-kill-functions'.
Providing the feature runs the queued registration; the hook is
scratch-bound and the feature withdrawn afterwards."
  ;; Arrange
  (let ((persp-before-kill-functions nil)
        (persp-activated-functions nil)
        (persp-before-deactivate-functions nil)
        (already (featurep 'persp-mode)))
    (unwind-protect
        (progn
          ;; Act
          (unless already (provide 'persp-mode))
          ;; Assert
          (should (memq #'zettel-workspace--ws-record-persp-kill persp-before-kill-functions)))
      (unless already (setq features (delq 'persp-mode features))))))

;;;; ---- Tests: an unasked kill of a tab's perspective is refused ----

(defmacro zettel-workspace-test-ws--with-tab (asked &rest body)
  "Run BODY with \"alpha\" a roster-owned tab and ASKED the kill Zettel asked for.
A perspective is its name here.  Each INFO record is collected into `infos'."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (let ((infos nil))
       (zettel-workspace--ws-put "alpha" :project-dir "/w/alpha")
       (zettel-workspace--ws-put "alpha" :ref '(:id "w-alpha" :dir "/w/alpha"))
       (zettel-workspace--ws-put "scratch" :project-dir "/w/scratch")
       (cl-letf (((symbol-function 'zettel-workspace--ws-persp-name) #'identity)
                 ((symbol-function 'zettel-workspace--ws-persp-kill-asked-p)
                  (lambda (ws) (equal ws ,asked)))
                 ((symbol-function 'zettel-workspace--emit-info)
                  (zettel-workspace-test--record-into infos)))
         ,@body))))

(ert-deftest zettel-workspace-test-ws-an-unasked-kill-of-a-tab-is-refused-naming-the-verbs ()
  "Doom's `+workspace/kill' on a tab is refused with a message naming SPC j d and
SPC j x."
  (zettel-workspace-test-ws--with-tab nil
    (let ((this-command '+workspace/kill))
      ;; Act
      (let ((err (should-error (zettel-workspace--ws-refuse-unasked-persp-kill "alpha") :type 'user-error)))
        ;; Assert
        (should (equal (cadr err)
                       "alpha is a Zettel workspace: finish it with SPC j d, or kill its session with SPC j x"))
        (should (member "elisp.workspace.persp-kill-refused: ws=alpha command=+workspace/kill" infos))))))

(ert-deftest zettel-workspace-test-ws-zettels-own-kill-of-a-tab-is-let-through ()
  "Zettel's own teardown kill is not refused."
  (zettel-workspace-test-ws--with-tab "alpha"
    ;; Act / Assert
    (should-not (zettel-workspace--ws-refuse-unasked-persp-kill "alpha"))
    (should-not infos)))

(ert-deftest zettel-workspace-test-ws-a-kill-of-a-perspective-that-is-no-tab-is-let-through ()
  "A perspective with no roster-owned tab is not Zettel's to refuse."
  (zettel-workspace-test-ws--with-tab nil
    ;; Act / Assert
    (should-not (zettel-workspace--ws-refuse-unasked-persp-kill "scratch"))
    (should-not (zettel-workspace--ws-refuse-unasked-persp-kill "main"))))

(ert-deftest zettel-workspace-test-ws-a-refused-kill-aborts-the-kill-before-any-buffer-leaves ()
  "The refusal signals from the kill hook, so a kill running the hook stops there."
  (zettel-workspace-test-ws--with-tab nil
    (let ((removed nil)
          (persp-before-kill-functions (list #'zettel-workspace--ws-refuse-unasked-persp-kill)))
      ;; Act
      (should-error (progn (run-hook-with-args 'persp-before-kill-functions "alpha")
                           (setq removed t))
                    :type 'user-error)
      ;; Assert
      (should-not removed))))

(ert-deftest zettel-workspace-test-ws-the-unasked-kill-refusal-is-registered-when-persp-mode-loads ()
  "Loading persp-mode puts the refusal on `persp-before-kill-functions'."
  ;; Arrange
  (let ((persp-before-kill-functions nil)
        (persp-activated-functions nil)
        (persp-before-deactivate-functions nil)
        (already (featurep 'persp-mode)))
    (unwind-protect
        (progn
          ;; Act
          (unless already (provide 'persp-mode))
          ;; Assert
          (should (memq #'zettel-workspace--ws-refuse-unasked-persp-kill persp-before-kill-functions)))
      (unless already (setq features (delq 'persp-mode features))))))

;;;; ---- Tests: ws-forget (hard removal of a tombstone) ----

(ert-deftest zettel-workspace-test-ws-forget-removes-tombstoned-entry ()
  "ws-forget hard-removes a tombstoned entry from the hash."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-del "ws1")
    (zettel-workspace--ws-forget "ws1")
    (should-not (zettel-workspace--ws-known-p "ws1"))))

(ert-deftest zettel-workspace-test-ws-forget-refuses-live-workspace ()
  "ws-forget signals rather than removing a live workspace."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (should-error (zettel-workspace--ws-forget "ws1"))
    (should (zettel-workspace--ws-live-p "ws1"))))

(ert-deftest zettel-workspace-test-ws-forget-refuses-unknown-workspace ()
  "ws-forget signals on a name that was never registered."
  (zettel-workspace-test--with-clean-state
    (should-error (zettel-workspace--ws-forget "never-registered"))))

;;;; ---- Tests: ws-del (tombstone semantics; moved from test-core.el) ----

(ert-deftest zettel-workspace-test-ws-del-clears-runtime-key ()
  "ws-del clears every key listed in `zettel-workspace--ws-runtime-keys'.
Asserts a representative runtime key (`:pending-show-panels') is reset to
nil so post-kill passes don't act on stale runtime intent."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-put "ws1" :pending-show-panels t)
    (zettel-workspace--ws-del "ws1")
    (should-not (zettel-workspace--ws-get "ws1" :pending-show-panels))))

(ert-deftest zettel-workspace-test-ws-del-forgets-emacs-log-target-without-deleting-history ()
  "Tombstoning forgets only in-memory target ownership for a workspace name."
  (zettel-workspace-test--with-clean-state
    (let* ((target (make-temp-file "zettel-workspace-ws-history-"))
           (canonical (make-temp-file "zettel-workspace-ws-link-"))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (delete-file canonical)
            (make-symbolic-link target canonical)
            (zettel-workspace--ws-put "ws1" :project-dir temporary-file-directory)
            ;; Installed under the IDENTITY key the forget sweep matches on.
            ;; A hand-placed entry under the old name key would let the
            ;; assertion below pass vacuously.
            (let ((identity (zettel-workspace--workspace-log-identity "ws1")))
              (puthash (zettel-workspace--workspace-log-target-key identity)
                       (append (list :target target) identity)
                       zettel-workspace--workspace-log-targets))
            (should (zettel-workspace--workspace-log-target-entry "ws1"))
            (cl-letf (((symbol-function 'zettel-workspace--emit-log) (lambda (&rest _) nil)))
              (zettel-workspace--ws-del "ws1"))
            (should-not (zettel-workspace--workspace-log-target-entry "ws1"))
            (should (file-exists-p target))
            (should (file-symlink-p canonical)))
        (when (file-symlink-p canonical) (delete-file canonical))
        (when (file-exists-p target) (delete-file target))))))

(ert-deftest zettel-workspace-test-ws-del-clears-incoming-session-id ()
  "ws-del clears `:incoming-session-id' — a staged id belongs to the
killed session and must never survive into a revived workspace, where
a later activity event could promote a dead session as the resume
target."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-put "ws1" :incoming-session-id "staged-uuid")
    (zettel-workspace--ws-del "ws1")
    (should-not (zettel-workspace--ws-get "ws1" :incoming-session-id))))

(ert-deftest zettel-workspace-test-ws-del-nonexistent ()
  "ws-del on a non-existent workspace should be a no-op."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-del "nonexistent")
    ;; Should not error and should not synthesize an entry.
    (should-not (gethash "nonexistent" zettel-workspace--workspaces))))

(ert-deftest zettel-workspace-test-ws-del-preserves-project-dir ()
  "ws-del preserves `:project-dir' across the tombstone — the entire
point of the tombstone model.  Without this guarantee, `--ws-dir'
callers would resume firing `no :project-dir for workspace X' errors
on persps that outlive their Zettel session."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-del "ws1")
    (should (equal (zettel-workspace--ws-get "ws1" :project-dir) "/tmp/ws1"))))

(ert-deftest zettel-workspace-test-ws-del-preserves-priority ()
  "ws-del preserves `:priority' — identity/historical key, not runtime.
Re-creating a workspace with the same name should resume at its prior
priority badge without the user having to re-rank it."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-put "ws1" :priority :p1)
    (zettel-workspace--ws-del "ws1")
    (should (eq (zettel-workspace--ws-get "ws1" :priority) :p1))))

(ert-deftest zettel-workspace-test-ws-del-stamps-killed-at ()
  "ws-del stamps `:killed-at' with a non-nil time value — the marker
read by `--ws-live-p' and the snapshot persistence layer to distinguish
tombstones from live entries."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-del "ws1")
    (should (zettel-workspace--ws-get "ws1" :killed-at))))

(ert-deftest zettel-workspace-test-ws-del-bumps-last-killed-at ()
  "ws-del bumps `:last-killed-at' so the picker's sort-by-last-killed
sees the tombstone immediately rather than waiting for an external
caller to stamp the timestamp."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-del "ws1")
    (should (zettel-workspace--ws-get "ws1" :last-killed-at))))

(ert-deftest zettel-workspace-test-ws-del-hook-runs-before-runtime-key-clear ()
  "`zettel-workspace-ws-del-hook' fires while runtime keys are still readable.
A release handler reads the key it releases pre-clear (`:frontend-buffer'
is the webview's); a regression that moves the hook after the clear loop
would silently strand every resource one of them owns."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *fake-webview*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
            (zettel-workspace--ws-put "ws1" :frontend-buffer buf)
            (let ((seen 'unset)
                  (zettel-workspace-ws-del-hook nil))
              (add-hook 'zettel-workspace-ws-del-hook
                        (lambda (ws)
                          (setq seen (zettel-workspace--ws-get ws :frontend-buffer))))
              ;; Act
              (zettel-workspace--ws-del "ws1")
              ;; Assert — the hook observed the pre-clear value, and the
              ;; tombstone cleared it afterwards.
              (should (eq seen buf))
              (should (null (zettel-workspace--ws-get "ws1" :frontend-buffer)))))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-ws-del-keeps-entry-in-hash ()
  "ws-del leaves the hash entry in place (tombstone, not remhash).
This is the structural inverse of the pre-tombstone behavior — pinning
so a regression that brings remhash back is caught immediately."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-del "ws1")
    (should (gethash "ws1" zettel-workspace--workspaces))))

(ert-deftest zettel-workspace-test-ws-del-logs-had-entry-true ()
  "ws-del logs `had-entry=t' when the workspace was registered."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (lambda (_ws fmt &rest args)
                   (setq logged (zettel-workspace-log-site-render fmt args)))))
        (zettel-workspace--ws-del "ws1")
        (should (string-match-p "ws-del:" logged))
        (should (string-match-p "had-entry=t" logged))))))

(ert-deftest zettel-workspace-test-ws-del-logs-had-entry-nil ()
  "ws-del logs `had-entry=nil' when the workspace was not registered."
  (zettel-workspace-test--with-clean-state
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (lambda (_ws fmt &rest args)
                   (setq logged (zettel-workspace-log-site-render fmt args)))))
        (zettel-workspace--ws-del "nonexistent")
        (should (string-match-p "ws-del:" logged))
        (should (string-match-p "had-entry=nil" logged))))))

(ert-deftest zettel-workspace-test-ws-del-clears-peer-source-ws-name-cache ()
  "`--ws-del' must clear `:source-ws-name' on peers that cached the
deleted ws as their resolved source.  Without the sweep, a future
workspace re-using the deleted name would be returned as a parent it
isn't (different `:project-dir').  Asserts the sweep targets exactly
the affected peers."
  (zettel-workspace-test--with-clean-state
    (puthash "parent" '(:project-dir "/tmp/parent")
             zettel-workspace--workspaces)
    (puthash "child"  '(:project-dir "/tmp/child"
                                     :source-ws-dir "/tmp/parent"
                                     :source-ws-name "parent")
             zettel-workspace--workspaces)
    (puthash "unrelated" '(:project-dir "/tmp/u"
                                        :source-ws-name "someone-else")
             zettel-workspace--workspaces)
    (zettel-workspace--ws-del "parent")
    (should-not (zettel-workspace--ws-get "child" :source-ws-name))
    (should (equal (zettel-workspace--ws-get "unrelated" :source-ws-name)
                   "someone-else"))))

(ert-deftest zettel-workspace-test-ws-del-tombstones-entry-not-removes ()
  "`--ws-del' tombstones the target's own entry rather than removing it —
the post-tombstone-refactor invariant.  The peer-cache sweep above still
fires; this test pins that the same call also leaves the target entry
intact (just with `:killed-at' stamped)."
  (zettel-workspace-test--with-clean-state
    (puthash "doomed" '(:project-dir "/tmp/x") zettel-workspace--workspaces)
    (zettel-workspace--ws-del "doomed")
    (should (gethash "doomed" zettel-workspace--workspaces))
    (should (zettel-workspace--ws-get "doomed" :killed-at))
    (should (equal (zettel-workspace--ws-get "doomed" :project-dir) "/tmp/x"))))

;;;; ---- Tests: ws-live-p (moved from test-core.el) ----

(ert-deftest zettel-workspace-test-ws-live-p-returns-t-for-live-entry ()
  "ws-live-p returns non-nil for a fresh hash entry with no tombstone."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (should (zettel-workspace--ws-live-p "ws1"))))

(ert-deftest zettel-workspace-test-ws-live-p-returns-nil-for-tombstone ()
  "ws-live-p returns nil for a tombstoned entry — the predicate that
keeps tab-bar/picker/state-updater from surfacing killed workspaces."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-del "ws1")
    (should-not (zettel-workspace--ws-live-p "ws1"))))

(ert-deftest zettel-workspace-test-ws-live-p-returns-nil-for-unknown ()
  "ws-live-p returns nil when no hash entry exists at all."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--ws-live-p "never-seen"))))

;;;; ---- Tests: live-ws-names (moved from test-core.el) ----

(ert-deftest zettel-workspace-test-live-ws-names-excludes-tombstones ()
  "live-ws-names returns only non-tombstoned hash keys, regardless of
insertion order — the single helper every hash iterator routes through
to avoid surfacing killed workspaces."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alive" :project-dir "/tmp/alive")
    (zettel-workspace--ws-put "dead" :project-dir "/tmp/dead")
    (zettel-workspace--ws-del "dead")
    (let ((names (zettel-workspace--live-ws-names)))
      (should (member "alive" names))
      (should-not (member "dead" names)))))

(ert-deftest zettel-workspace-test-live-ws-names-empty-hash ()
  "live-ws-names returns nil (not an error) when the hash has no entries."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--live-ws-names))))

(ert-deftest zettel-workspace-test-live-ws-names-excludes-persp-nil-name ()
  "`persp-nil-name' (\"none\") is never a workspace candidate."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((persp-nil-name "none"))
      (zettel-workspace--ws-put "none" :ref "persp-own")
      (zettel-workspace--ws-put "real-ws" :project-dir "/tmp/real")
      ;; Act
      (let ((names (zettel-workspace--live-ws-names)))
        ;; Assert
        (should-not (member "none" names))
        (should (member "real-ws" names))))))

(ert-deftest zettel-workspace-test-live-ws-names-excludes-doom-main ()
  "Doom's startup perspective is never a workspace candidate."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((+workspaces-main "main"))
      (zettel-workspace--ws-put "main" :ref "doom-own")
      (zettel-workspace--ws-put "real-ws" :project-dir "/tmp/real")
      ;; Act
      (let ((names (zettel-workspace--live-ws-names)))
        ;; Assert
        (should-not (member "main" names))
        (should (member "real-ws" names))))))

;;;; ---- Tests: ws-registered-names ---------------------------------------

(ert-deftest zettel-workspace-test-ws-registered-names-includes-live-and-tombstoned ()
  "The complete registration view includes both lifecycle states."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "live" :project-dir "/tmp/live")
    (zettel-workspace--ws-put "tombstone" :project-dir "/tmp/tombstone")
    (zettel-workspace--ws-del "tombstone")
    (let ((names (zettel-workspace--ws-registered-names)))
      (should (member "live" names))
      (should (member "tombstone" names))
      (should (= 2 (length names))))))

(ert-deftest zettel-workspace-test-ws-registered-names-preserves-raw-hash-order ()
  "The wrapper returns the hash's native key traversal without sorting."
  (zettel-workspace-test--with-clean-state
    (dolist (name '("charlie" "alpha" "bravo"))
      (zettel-workspace--ws-put name :project-dir (concat "/tmp/" name)))
    (should (equal (zettel-workspace--ws-registered-names)
                   (hash-table-keys zettel-workspace--workspaces)))))

(ert-deftest zettel-workspace-test-ws-registered-names-empty-hash ()
  "An empty registration table returns nil."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--ws-registered-names))))

(ert-deftest zettel-workspace-test-ws-registered-names-logs-verbose-snapshot ()
  "Enumeration emits its complete key snapshot through verbose logging."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "live" :project-dir "/tmp/live")
    (let (captured)
      (cl-letf (((symbol-function 'zettel-workspace--emit-log-verbose)
                 (lambda (ws fmt &rest args)
                   (setq captured
                         (list ws (zettel-workspace-log-site-render fmt args))))))
        (zettel-workspace--ws-registered-names))
      (should (zettel-workspace--central-log-scope-reason (car captured)))
      (should (string-match-p "count=1" (cadr captured)))
      (should (string-match-p "live" (cadr captured))))))

;;;; ---- Tests: project-pollable workspace partition ----

(ert-deftest zettel-workspace-test-ws-project-pollable-p-requires-live-project ()
  "Only a live entry with `:project-dir' is eligible for project polling."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "project" :project-dir "/tmp/project")
    (zettel-workspace--ws-put "placeholder" :agent-state :idle)
    (zettel-workspace--ws-put "dead" :project-dir "/tmp/dead")
    (zettel-workspace--ws-del "dead")
    (should (equal (zettel-workspace--ws-project-pollable-p "project")
                   "/tmp/project"))
    (should-not (zettel-workspace--ws-project-pollable-p "placeholder"))
    (should-not (zettel-workspace--ws-project-pollable-p "dead"))
    (should-not (zettel-workspace--ws-project-pollable-p "unknown"))))

(ert-deftest zettel-workspace-test-ws-project-poll-partition-separates-placeholders ()
  "Project poll partition excludes tombstones and reports live placeholders.
The placeholders are registered workspaces that have not yet been given a
`:project-dir'.  persp-mode's own perspectives are NOT among them: they are
no longer workspace candidates anywhere, so the poller never sees them."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "project" :project-dir "/tmp/project")
    (zettel-workspace--ws-put "pending-a" :agent-state :idle)
    (zettel-workspace--ws-put "pending-b" :repl-state :inactive)
    (zettel-workspace--ws-put "dead" :project-dir "/tmp/dead")
    (zettel-workspace--ws-del "dead")
    (pcase-let ((`(,pollable . ,placeholders)
                 (zettel-workspace--ws-project-poll-partition)))
      (should (equal pollable '("project")))
      (should (equal (sort placeholders #'string<) '("pending-a" "pending-b"))))))

(ert-deftest zettel-workspace-test-ws-project-poll-partition-omits-pseudo-perspectives ()
  "A pseudo perspective is not even a placeholder: it is not a candidate."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((persp-nil-name "none")
          (+workspaces-main "main"))
      (zettel-workspace--ws-put "none" :repl-state :inactive)
      (zettel-workspace--ws-put "main" :agent-state :idle)
      ;; Act
      (pcase-let ((`(,pollable . ,placeholders)
                   (zettel-workspace--ws-project-poll-partition)))
        ;; Assert
        (should-not pollable)
        (should-not placeholders)))))

;;;; ---- Tests: --ws-dir-owner ----

(ert-deftest zettel-workspace-test-ws-dir-owner-finds-live-owner ()
  "ws-dir-owner returns a live workspace owning the canonical dir."
  (zettel-workspace-test--with-clean-state
    (let ((dir (zettel-workspace--path-canonical "/home/user/proj")))
      (zettel-workspace--ws-put "owner" :project-dir dir)
      (should (equal (zettel-workspace--ws-dir-owner dir) "owner")))))

(ert-deftest zettel-workspace-test-ws-dir-owner-excludes-self ()
  "ws-dir-owner excludes the EXCEPT workspace, so re-init of the owner finds
no OTHER owner."
  (zettel-workspace-test--with-clean-state
    (let ((dir (zettel-workspace--path-canonical "/home/user/proj")))
      (zettel-workspace--ws-put "owner" :project-dir dir)
      (should-not (zettel-workspace--ws-dir-owner dir "owner")))))

(ert-deftest zettel-workspace-test-ws-dir-owner-ignores-tombstoned ()
  "ws-dir-owner ignores a tombstoned (`:killed-at') entry owning the dir, so a
dead shadow never counts as the owner."
  (zettel-workspace-test--with-clean-state
    (let ((dir (zettel-workspace--path-canonical "/home/user/proj")))
      (zettel-workspace--ws-put "dead" :project-dir dir)
      (zettel-workspace--ws-put "dead" :killed-at '(1 2 3 4))
      (should-not (zettel-workspace--ws-dir-owner dir)))))

;;;; ---- Tests: --ws-known-p ----

(ert-deftest zettel-workspace-test-ws-known-p-returns-t-for-live-entry ()
  "A workspace with a hash entry and no :killed-at is known."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (should (zettel-workspace--ws-known-p "ws1"))))

(ert-deftest zettel-workspace-test-ws-known-p-returns-t-for-tombstoned-entry ()
  "A tombstoned workspace (entry + :killed-at set) is still known."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (zettel-workspace--ws-del "ws1")
    (should (zettel-workspace--ws-known-p "ws1"))))

(ert-deftest zettel-workspace-test-ws-known-p-returns-nil-for-unknown ()
  "A workspace name that has never been registered is not known."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--ws-known-p "never-registered"))))

(ert-deftest zettel-workspace-test-ws-known-p-returns-t-for-empty-plist ()
  "A workspace whose plist is the empty list is still present."
  (zettel-workspace-test--with-clean-state
    (puthash "ws1" nil zettel-workspace--workspaces)
    (should (zettel-workspace--ws-known-p "ws1"))))

;;;; ---- Tests: --ws-require-known ----

(ert-deftest zettel-workspace-test-ws-require-known-passes-for-known ()
  "--ws-require-known returns nil (no error) when ws is known."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (should-not (zettel-workspace--ws-require-known "ws1" "ctx"))))

(ert-deftest zettel-workspace-test-ws-require-known-errors-for-unknown ()
  "--ws-require-known signals user-error when ws is not known."
  (zettel-workspace-test--with-clean-state
    (let ((logged-workspace nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (lambda (ws &rest _args) (setq logged-workspace ws))))
        (should-error (zettel-workspace--ws-require-known "missing" "ctx")
                      :type 'user-error))
      (should (zettel-workspace--central-log-scope-reason logged-workspace)))))

(ert-deftest zettel-workspace-test-ws-require-known-includes-context-in-message ()
  "The error message mentions the CONTEXT argument so callers identify themselves."
  (zettel-workspace-test--with-clean-state
    (condition-case err
        (progn (zettel-workspace--ws-require-known "missing" "render-status")
               (ert-fail "expected user-error"))
      (user-error
       (should (string-match-p "render-status" (error-message-string err)))))))

;; The old --ws-render-status derivation tests (idle-async from
;; :async-live, the :agent-state / :repl-state / :merging precedence
;; ladder) were replaced in the agent-shim cutover (design §10): the
;; function is now a pure lookup of the daemon-pushed :pushed-render-state
;; key.  See the ";;;; ---- Tests: --ws-render-status (daemon-pushed
;; lookup)" section below for the new coverage.

;;;; ---- Tests: --ws-tombstoned-p ----

(ert-deftest zettel-workspace-test-ws-tombstoned-p-returns-t-after-ws-del ()
  "A workspace returns t for tombstoned after --ws-del runs on it."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (zettel-workspace--ws-del "ws1")
    (should (zettel-workspace--ws-tombstoned-p "ws1"))))

(ert-deftest zettel-workspace-test-ws-tombstoned-p-returns-nil-for-live-entry ()
  "A live workspace (no :killed-at) is not tombstoned."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (should-not (zettel-workspace--ws-tombstoned-p "ws1"))))

(ert-deftest zettel-workspace-test-ws-tombstoned-p-returns-nil-for-unknown ()
  "An unknown workspace is not tombstoned (it is neither live nor tombstoned)."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--ws-tombstoned-p "missing"))))

(ert-deftest zettel-workspace-test-ws-tombstoned-p-partition-with-live-p ()
  "live and tombstoned are mutually exclusive over known workspaces."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    ;; Arrange: live ws.
    (should (zettel-workspace--ws-live-p "ws1"))
    (should-not (zettel-workspace--ws-tombstoned-p "ws1"))
    ;; Act: tombstone it.
    (zettel-workspace--ws-del "ws1")
    ;; Assert: now the inverse.
    (should-not (zettel-workspace--ws-live-p "ws1"))
    (should (zettel-workspace--ws-tombstoned-p "ws1"))))


;;;; ---- Tests: --ws-revive ----

(ert-deftest zettel-workspace-test-ws-revive-clears-the-tombstone ()
  "Reviving a tombstoned workspace makes the name live again."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (zettel-workspace--ws-del "ws1")
    ;; Act.
    (zettel-workspace--ws-revive "ws1")
    ;; Assert.
    (should (zettel-workspace--ws-live-p "ws1"))))

(ert-deftest zettel-workspace-test-ws-revive-keeps-last-killed-at ()
  "A revive keeps `:last-killed-at': the previous close still happened."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (zettel-workspace--ws-del "ws1")
    ;; Act.
    (zettel-workspace--ws-revive "ws1")
    ;; Assert.
    (should (zettel-workspace--ws-get "ws1" :last-killed-at))))

(ert-deftest zettel-workspace-test-ws-revive-on-a-live-workspace-answers-nil ()
  "Reviving an already-live workspace moves nothing and answers nil."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    ;; Act / Assert.
    (should-not (zettel-workspace--ws-revive "ws1"))))

(ert-deftest zettel-workspace-test-ws-revive-on-an-unknown-workspace-answers-nil ()
  "Reviving an unknown name creates no entry and answers nil."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (let ((logged-workspace nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (lambda (ws &rest _args) (setq logged-workspace ws))))
        ;; Act.
        (should-not (zettel-workspace--ws-revive "missing")))
    ;; Assert.
      (should-not (zettel-workspace--ws-known-p "missing"))
      (should (zettel-workspace--central-log-scope-reason logged-workspace)))))

(ert-deftest zettel-workspace-test-ws-revive-restores-ref-id-reverse-lookup ()
  "After a revive the name answers `--ws-by-ref-id' again."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (zettel-workspace--ws-put "ws1" :ref '(:id "id-1" :dir "/tmp/x"))
    (zettel-workspace--ws-del "ws1")
    (should-not (zettel-workspace--ws-by-ref-id "id-1"))
    ;; Act.
    (zettel-workspace--ws-revive "ws1")
    (zettel-workspace--ws-put "ws1" :ref '(:id "id-1" :dir "/tmp/x"))
    ;; Assert.
    (should (equal (zettel-workspace--ws-by-ref-id "id-1") "ws1"))))

;;;; ---- Tests: --ws-by-ref-id records only a miss ----

(ert-deftest zettel-workspace-test-ws-by-ref-id-records-no-miss ()
  "A ref id no workspace answers to is an ordinary answer, not an event:
every caller treats a miss as one, and recording each wrote 812 records per
switch (2026-10-15)."
  (zettel-workspace-test--with-clean-state
    (let (logged)
      (cl-letf (((symbol-function 'zettel-workspace--emit-log-record)
                 (lambda (_ws _level _verbosity fmt args &rest _)
                   (push (zettel-workspace-log-site-render fmt args) logged))))
        ;; Act
        (zettel-workspace--ws-by-ref-id "nobody")
        ;; Assert
        (should (null logged))))))

(ert-deftest zettel-workspace-test-ws-by-ref-id-records-no-hit ()
  "A lookup that finds its workspace is not an event."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :ref '(:id "id-1" :dir "/tmp/x"))
    (let (logged)
      (cl-letf (((symbol-function 'zettel-workspace--emit-log-verbose)
                 (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace--ws-by-ref-id "id-1")
        ;; Assert
        (should (null logged))))))

;;;; ---- Tests: --ws-hide-tombstoned-p ----

;;;; ---- Tests: --ws-hide-tombstoned-names ----

;;;; ---- Tests: --ws-render-status nil for hide-tombstoned ----

(ert-deftest zettel-workspace-test-ws-render-status-nil-for-hide-tombstoned ()
  "Render-status returns nil for hide-tombstoned ws, collapsed with
kill-tombstoned."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "hidden" :project-dir "/tmp/x")
    (zettel-workspace--ws-put "hidden" :agent-state :thinking)
    (zettel-workspace--ws-put "hidden" :hidden-project-dir t)
    (zettel-workspace--ws-del "hidden")
    (should-not (zettel-workspace--ws-render-status "hidden"))))

;;;; ---- Tests: --ws-open-p ----

(ert-deftest zettel-workspace-test-ws-open-p-returns-t-when-in-persp-cache ()
  "A known workspace present in persp-names-cache is open."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (let ((persp-names-cache '("ws1" "other")))
      (should (zettel-workspace--ws-open-p "ws1")))))

(ert-deftest zettel-workspace-test-ws-open-p-returns-nil-when-not-in-persp-cache ()
  "A known workspace NOT present in persp-names-cache is not open."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (let ((persp-names-cache '("other")))
      (should-not (zettel-workspace--ws-open-p "ws1")))))

(ert-deftest zettel-workspace-test-ws-open-p-errors-for-unknown ()
  "An unknown workspace name signals user-error rather than returning nil."
  (zettel-workspace-test--with-clean-state
    (let ((persp-names-cache '("missing")))
      (should-error (zettel-workspace--ws-open-p "missing") :type 'user-error))))

(ert-deftest zettel-workspace-test-ws-open-p-decouples-from-tombstone ()
  "A tombstoned ws can still be `open' if persp-names-cache still lists it."
  ;; This documents the legitimate divergence between the two data
  ;; sources: tab-bar membership (persp-names-cache) and hash liveness
  ;; (--ws-live-p) are NOT the same thing.  See `--ws-open-p' docstring.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (zettel-workspace--ws-del "ws1")
    (let ((persp-names-cache '("ws1")))
      (should (zettel-workspace--ws-tombstoned-p "ws1"))
      (should (zettel-workspace--ws-open-p "ws1")))))

(ert-deftest zettel-workspace-test-ws-open-p-returns-nil-when-persp-cache-unbound ()
  "--ws-open-p returns nil rather than erroring when persp-names-cache is unbound."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (let (persp-names-cache)
      ;; Unbind the symbol entirely for the duration of this test.
      (makunbound 'persp-names-cache)
      (unwind-protect
          (should-not (zettel-workspace--ws-open-p "ws1"))
        ;; Restore: rebind to an empty list so other tests don't trip
        ;; on the unbound state.
        (setq persp-names-cache nil)))))

;;;; ---- Tests: --ws-list-names ------------------------------------------

(ert-deftest zettel-workspace-test-ws-list-names-intersects-cache-and-known ()
  "Returns names that are BOTH in persp-names-cache AND --ws-known-p."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "known-and-open" :project-dir "/tmp/a")
    (zettel-workspace--ws-put "known-not-open" :project-dir "/tmp/b")
    (let ((persp-names-cache '("known-and-open" "unknown-in-cache")))
      (let ((result (zettel-workspace--ws-list-names)))
        (should (member "known-and-open" result))
        (should-not (member "known-not-open" result))
        (should-not (member "unknown-in-cache" result))))))

(ert-deftest zettel-workspace-test-ws-list-names-excludes-doom-main ()
  "The tab-bar iteration source drops Doom's startup perspective."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((+workspaces-main "main")
          (persp-names-cache '("main" "real-ws")))
      (zettel-workspace--ws-put "main" :ref "doom-own")
      (zettel-workspace--ws-put "real-ws" :project-dir "/tmp/y")
      ;; Act
      (let ((result (zettel-workspace--ws-list-names)))
        ;; Assert
        (should-not (member "main" result))
        (should (member "real-ws" result))))))

(ert-deftest zettel-workspace-test-ws-list-names-excludes-persp-nil-name ()
  "The persp-nil-name sentinel is filtered out even when it appears in cache and
would be known."
  (zettel-workspace-test--with-clean-state
    ;; Arrange a ws whose name equals the nil sentinel (pathological but
    ;; documented elsewhere as a guard pattern).
    (let ((persp-nil-name "none"))
      (zettel-workspace--ws-put "none" :project-dir "/tmp/x")
      (let ((persp-names-cache '("none" "real-ws")))
        (zettel-workspace--ws-put "real-ws" :project-dir "/tmp/y")
        (let ((result (zettel-workspace--ws-list-names)))
          (should-not (member "none" result))
          (should (member "real-ws" result)))))))

(ert-deftest zettel-workspace-test-ws-list-names-preserves-cache-order ()
  "Order of results follows persp-names-cache order so tab-bar order is stable."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "a" :project-dir "/tmp/a")
    (zettel-workspace--ws-put "b" :project-dir "/tmp/b")
    (zettel-workspace--ws-put "c" :project-dir "/tmp/c")
    (let ((persp-names-cache '("c" "a" "b")))
      (should (equal '("c" "a" "b") (zettel-workspace--ws-list-names))))))

(ert-deftest zettel-workspace-test-ws-list-names-returns-nil-when-cache-unbound ()
  "Returns nil rather than erroring when persp-names-cache is unbound."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (let (persp-names-cache)
      (makunbound 'persp-names-cache)
      (unwind-protect
          (should-not (zettel-workspace--ws-list-names))
        (setq persp-names-cache nil)))))

(ert-deftest zettel-workspace-test-ws-list-names-includes-tombstoned-if-in-cache ()
  "A tombstoned ws that still appears in persp-names-cache is listed.
This case is rare in production (the kill path removes from cache
before tombstoning), but the predicate is `--ws-known-p' which is
true for tombstoned, so the list includes it.  Documents the
contract explicitly so a renderer relying on it stays predictable."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (zettel-workspace--ws-del "ws1")
    (let ((persp-names-cache '("ws1")))
      (should (member "ws1" (zettel-workspace--ws-list-names))))))

;;;; ---- Tests: --ws-all-names -------------------------------------------

(ert-deftest zettel-workspace-test-ws-all-names-delegates-when-bound ()
  "--ws-all-names returns the raw +workspace-list-names value when bound."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-list-names)
               (lambda () '("a" "b" "c"))))
      (should (equal (zettel-workspace--ws-all-names) '("a" "b" "c"))))))

(ert-deftest zettel-workspace-test-ws-all-names-unfiltered-by-known ()
  "--ws-all-names returns names even when Zettel never registered them."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-list-names)
               (lambda () '("stray-persp"))))
      (should (equal (zettel-workspace--ws-all-names) '("stray-persp"))))))

(ert-deftest zettel-workspace-test-ws-all-names-returns-nil-when-unbound ()
  "--ws-all-names returns nil when +workspace-list-names is not fboundp."
  (zettel-workspace-test--with-clean-state
    (fmakunbound '+workspace-list-names)
    (should-not (zettel-workspace--ws-all-names))))

;;;; ---- Tests: --ws-tombstoned-names ------------------------------------

;;;; ---- Tests: --ws-render-status (daemon-pushed lookup) ----------------
;;
;; Post-cutover (design §10) --ws-render-status is a pure lookup of the
;; daemon-pushed :pushed-render-state key (set by frontend-state.el); it no
;; longer derives from :agent-state / :repl-state / :merging.  These tests
;; pin the lookup, the :init unpushed case, the tombstone/closed-workspace
;; guard, and that legacy derivation keys are ignored.

(ert-deftest zettel-workspace-test-ws-render-status-errors-for-unknown ()
  "Unknown ws signals user-error via --ws-require-known."
  (zettel-workspace-test--with-clean-state
    (should-error (zettel-workspace--ws-render-status "missing") :type 'user-error)))

(ert-deftest zettel-workspace-test-ws-render-status-nil-for-tombstoned ()
  "Tombstoned (locally-closed) ws returns nil — the guard dominates."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (zettel-workspace--ws-del "ws1")
    (should-not (zettel-workspace--ws-render-status "ws1"))))

(ert-deftest zettel-workspace-test-ws-render-status-tombstone-beats-pushed-state ()
  "The closed-workspace guard suppresses even a pushed state.
Rendering a tombstone's pushed state would resurrect a closed
workspace's badge."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/x")
    (zettel-workspace--ws-put "ws1" :pushed-render-state :thinking)
    (zettel-workspace--ws-del "ws1")
    (should-not (zettel-workspace--ws-render-status "ws1"))))

;;;; ---- Tests: reorder-workspace-by-priority (moved from test-status.el) ----

;;;; ---- Tests: --reorder-workspace-next-to ----

;;;; ---- Tests: --ws-resolve-persp ----

(ert-deftest zettel-workspace-test-ws-resolve-persp-returns-persp-when-found ()
  "ws-resolve-persp returns the persp object when one exists for the name."
  (zettel-workspace-test--with-clean-state
    (let ((fake-persp (list :a-persp-object)))
      (cl-letf (((symbol-function 'persp-get-by-name)
                 (lambda (_ws) fake-persp)))
        (should (eq (zettel-workspace--ws-resolve-persp "my-ws") fake-persp))))))

(ert-deftest zettel-workspace-test-ws-resolve-persp-returns-nil-for-not-persp-sentinel ()
  "ws-resolve-persp returns nil when persp-get-by-name returns the persp-not-persp
keyword."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-get-by-name)
               ;; persp-not-persp is :nil — a keyword — which keywordp catches
               (lambda (_ws) :nil)))
      (should-not (zettel-workspace--ws-resolve-persp "missing-ws")))))

(ert-deftest zettel-workspace-test-ws-resolve-persp-returns-nil-when-unbound ()
  "ws-resolve-persp returns nil when persp-get-by-name is not fboundp."
  (zettel-workspace-test--with-clean-state
    (fmakunbound 'persp-get-by-name)
    (should-not (zettel-workspace--ws-resolve-persp "my-ws"))))

(ert-deftest zettel-workspace-test-ws-resolve-persp-returns-nil-for-nil-result ()
  "ws-resolve-persp returns nil when persp-get-by-name returns nil."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-get-by-name)
               (lambda (_ws) nil)))
      (should-not (zettel-workspace--ws-resolve-persp "my-ws")))))

;;;; ---- Tests: --ws-system-available-p ----

(ert-deftest zettel-workspace-test-ws-system-available-p-returns-t-when-persp-mode-on ()
  "ws-system-available-p returns t when persp-mode is non-nil."
  (zettel-workspace-test--with-clean-state
    (let ((persp-mode t))
      (should (zettel-workspace--ws-system-available-p)))))

(ert-deftest zettel-workspace-test-ws-system-available-p-returns-nil-when-persp-mode-off ()
  "ws-system-available-p returns nil when persp-mode is nil."
  (zettel-workspace-test--with-clean-state
    (let ((persp-mode nil))
      (should-not (zettel-workspace--ws-system-available-p)))))

(ert-deftest zettel-workspace-test-ws-system-available-p-returns-nil-when-persp-mode-unbound ()
  "ws-system-available-p returns nil when persp-mode variable is unbound."
  (zettel-workspace-test--with-clean-state
    ;; bound-and-true-p returns nil for unbound vars, same as nil.
    ;; We test with persp-mode=nil (the test-helpers default).
    (should-not (zettel-workspace--ws-system-available-p))))

;;;; ---- Tests: --ws-switch ----

(ert-deftest zettel-workspace-test-ws-switch-delegates-when-bound ()
  "ws-switch calls +workspace-switch with the given ws name."
  (zettel-workspace-test--with-clean-state
    (let (called-with)
      (cl-letf (((symbol-function '+workspace-switch)
                 (lambda (ws &rest _args) (setq called-with ws))))
        (zettel-workspace--ws-switch "my-ws")
        (should (equal called-with "my-ws"))))))

(ert-deftest zettel-workspace-test-ws-switch-passes-extra-args ()
  "ws-switch forwards additional args to +workspace-switch."
  (zettel-workspace-test--with-clean-state
    (let (captured-args)
      (cl-letf (((symbol-function '+workspace-switch)
                 (lambda (&rest args) (setq captured-args args))))
        (zettel-workspace--ws-switch "my-ws" t)
        (should (equal captured-args '("my-ws" t)))))))

(ert-deftest zettel-workspace-test-ws-switch-noop-when-unbound ()
  "ws-switch is a no-op when +workspace-switch is not fboundp."
  (zettel-workspace-test--with-clean-state
    (fmakunbound '+workspace-switch)
    (should-not (zettel-workspace--ws-switch "my-ws"))))

;;;; ---- Tests: --ws-current-name ----

(ert-deftest zettel-workspace-test-ws-current-name-delegates-to-wrapper ()
  "ws-current-name returns value from +workspace-current-name when bound."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws")))
      (should (equal (zettel-workspace--ws-current-name) "my-ws")))))

(ert-deftest zettel-workspace-test-ws-current-name-returns-nil-when-unbound ()
  "ws-current-name returns nil when +workspace-current-name is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) nil))
      ;; Unbind by fmakunbound so fboundp returns nil.
      (fmakunbound '+workspace-current-name)
      (should-not (zettel-workspace--ws-current-name)))))

(ert-deftest zettel-workspace-test-ws-current-name-returns-nil-when-no-persp ()
  "ws-current-name returns nil when the workspace system returns nil."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil)))
      (should-not (zettel-workspace--ws-current-name)))))

;;;; ---- Tests: --ws-frame-name ----

(ert-deftest zettel-workspace-test-ws-frame-name-names-the-frames-workspace ()
  "ws-frame-name asks persp-mode for FRAME's own workspace."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'get-current-persp)
               (lambda (&optional frame _window) (and (eq frame 'frame-a) 'persp-a)))
              ((symbol-function 'safe-persp-name) (lambda (p) (and (eq p 'persp-a) "chat/why"))))
      (should (equal (zettel-workspace--ws-frame-name 'frame-a) "chat/why")))))

(ert-deftest zettel-workspace-test-ws-frame-name-is-nil-for-a-frame-with-no-workspace ()
  "ws-frame-name answers nil when FRAME shows no workspace."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'get-current-persp) (lambda (&optional _frame _window) nil)))
      (should-not (zettel-workspace--ws-frame-name 'frame-a)))))

(ert-deftest zettel-workspace-test-ws-frame-name-is-nil-without-persp-mode ()
  "ws-frame-name answers nil when persp-mode is not loaded."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'get-current-persp) nil))
      (fmakunbound 'get-current-persp)
      (should-not (zettel-workspace--ws-frame-name 'frame-a)))))

;;;; ---- Tests: --ws-exists-p ----

;;;; ---- Tests: sidebar repaint on tab-bar departure ----
;;
;; A killed workspace loses its sidebar row, so the roster must be
;; re-pushed at the kill rather than at the next 1Hz signature tick.

(ert-deftest zettel-workspace-test-ws-persp-kill-forces-the-sidebar-repaint ()
  "`--ws-persp-kill' pushes a fresh roster after the persp is gone.
The push is FORCED past the sidebar's signature gate: the membership
cache the signature reads may not have registered the kill yet, and a
gated push would then drop the very repaint this exists for."
  (zettel-workspace-test--with-clean-state
    (let (pushed)
      (cl-letf (((symbol-function 'persp-kill) (lambda (_ws)))
                ((symbol-function 'zettel-workspace--sidebar-push)
                 (lambda (&optional force) (setq pushed (list :force force)))))
        (zettel-workspace--ws-persp-kill "doomed")
        (should (equal pushed '(:force t)))))))

(ert-deftest zettel-workspace-test-ws-persp-kill-is-asked-for-during-its-kill ()
  "`--ws-persp-kill' marks its own kill of WS as asked while `persp-kill' runs."
  (zettel-workspace-test--with-clean-state
    (let (asked)
      (cl-letf (((symbol-function 'persp-kill)
                 (lambda (ws) (setq asked (list (zettel-workspace--ws-persp-kill-asked-p ws)
                                                (zettel-workspace--ws-persp-kill-asked-p "other")))))
                ((symbol-function 'zettel-workspace--sidebar-push) #'ignore))
        ;; Act
        (zettel-workspace--ws-persp-kill "doomed"))
      ;; Assert
      (should (equal asked '(t nil))))))

(ert-deftest zettel-workspace-test-ws-a-persp-kill-is-unasked-outside-zettels-kill ()
  "A kill made by anything but `--ws-persp-kill' is not Zettel's own."
  ;; Act / Assert
  (should-not (zettel-workspace--ws-persp-kill-asked-p "doomed")))

(ert-deftest zettel-workspace-test-ws-persp-kill-repaints-after-the-persp-is-gone ()
  "The repaint runs AFTER `persp-kill', so the roster sees the removal."
  (zettel-workspace-test--with-clean-state
    (let ((order nil))
      (cl-letf (((symbol-function 'persp-kill)
                 (lambda (_ws) (push :killed order)))
                ((symbol-function 'zettel-workspace--sidebar-push)
                 (lambda (&optional _force) (push :pushed order))))
        (zettel-workspace--ws-persp-kill "doomed")
        (should (equal (nreverse order) '(:killed :pushed)))))))

(ert-deftest zettel-workspace-test-ws-persp-kill-repaints-the-sidebar ()
  "`--ws-persp-kill' repaints too — it is the other tab-bar exit."
  (zettel-workspace-test--with-clean-state
    (let (pushed)
      (cl-letf (((symbol-function 'persp-kill) (lambda (_ws)))
                ((symbol-function 'zettel-workspace--sidebar-push)
                 (lambda (&optional _force) (setq pushed t))))
        (zettel-workspace--ws-persp-kill "doomed")
        (should (eq pushed t))))))

(ert-deftest zettel-workspace-test-ws-repaint-sidebar-survives-a-push-error ()
  "A failing roster push never turns a teardown into an error."
  (zettel-workspace-test--with-clean-state
    (let (warned)
      (cl-letf (((symbol-function 'zettel-workspace--sidebar-push)
                 (lambda () (error "boom")))
                ;; The contained failure rides the warn rung, so the helper's
                ;; value is the log emitter's rather than a contract; a signal
                ;; escaping the containment still fails this test.
                ((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        (zettel-workspace--ws-repaint-sidebar "doomed" "test")
        (should (cl-some (lambda (l) (string-match-p "push error" l)) warned))))))

(ert-deftest zettel-workspace-test-ws-repaint-sidebar-noop-without-sidebar ()
  "The repaint is skipped when sidebar.el is not loaded."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--sidebar-push) nil))
      (should-not (zettel-workspace--ws-repaint-sidebar "doomed" "test")))))

;;;; ---- Tests: --ws-main-name ----

(ert-deftest zettel-workspace-test-ws-main-name-returns-value ()
  "ws-main-name returns the +workspaces-main value when bound and non-nil."
  (zettel-workspace-test--with-clean-state
    (let ((+workspaces-main "custom-main"))
      (should (equal (zettel-workspace--ws-main-name) "custom-main")))))

(ert-deftest zettel-workspace-test-ws-main-name-returns-nil-when-nil ()
  "ws-main-name returns nil when +workspaces-main is nil."
  (zettel-workspace-test--with-clean-state
    (let ((+workspaces-main nil))
      (should-not (zettel-workspace--ws-main-name)))))

;;;; ---- Tests: --ws-frame-switch ----

;;;; ---- Tests: --ws-create ----

(ert-deftest zettel-workspace-test-ws-create-returns-persp-and-tags-project ()
  "ws-create calls persp-add-new and sets +workspace-project on a real persp."
  (zettel-workspace-test--with-clean-state
    (let (added param-call)
      (cl-letf (((symbol-function 'persp-add-new) (lambda (ws) (setq added ws) 'a-persp))
                ((symbol-function 'set-persp-parameter)
                 (lambda (key val persp) (setq param-call (list key val persp)))))
        (should (eq (zettel-workspace--ws-create "ws1" "/tmp/p") 'a-persp))
        (should (equal added "ws1"))
        (should (equal param-call '(+workspace-project "/tmp/p" a-persp)))))))

(ert-deftest zettel-workspace-test-ws-create-skips-param-when-keyword-sentinel ()
  "ws-create does not set the project param when persp-add-new returns a keyword."
  (zettel-workspace-test--with-clean-state
    (let (param-called)
      (cl-letf (((symbol-function 'persp-add-new) (lambda (_ws) :nil))
                ((symbol-function 'set-persp-parameter)
                 (lambda (&rest _) (setq param-called t))))
        (zettel-workspace--ws-create "ws1" "/tmp/p")
        (should-not param-called)))))

(ert-deftest zettel-workspace-test-ws-create-skips-param-when-no-dir ()
  "ws-create does not set the project param when PROJECT-DIR is nil."
  (zettel-workspace-test--with-clean-state
    (let (param-called)
      (cl-letf (((symbol-function 'persp-add-new) (lambda (_ws) 'a-persp))
                ((symbol-function 'set-persp-parameter)
                 (lambda (&rest _) (setq param-called t))))
        (zettel-workspace--ws-create "ws1")
        (should-not param-called)))))

(ert-deftest zettel-workspace-test-ws-create-noop-when-unbound ()
  "ws-create returns nil when persp-add-new is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-add-new) nil))
      (fmakunbound 'persp-add-new)
      (should-not (zettel-workspace--ws-create "ws1" "/tmp/p")))))

(ert-deftest zettel-workspace-test-ws-create-seeds-project-dir ()
  "ws-create seeds :project-dir into the hash for a real persp + non-nil dir."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-add-new) (lambda (_ws) 'a-persp))
              ((symbol-function 'set-persp-parameter) (lambda (&rest _) nil)))
      (zettel-workspace--ws-create "ws1" "/tmp/p")
      (should (equal (zettel-workspace--ws-get "ws1" :project-dir) "/tmp/p")))))

(ert-deftest zettel-workspace-test-ws-create-no-seed-when-no-dir ()
  "ws-create does not seed :project-dir when PROJECT-DIR is nil."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-add-new) (lambda (_ws) 'a-persp))
              ((symbol-function 'set-persp-parameter) (lambda (&rest _) nil)))
      (zettel-workspace--ws-create "ws1")
      (should-not (zettel-workspace--ws-get "ws1" :project-dir)))))

(ert-deftest zettel-workspace-test-ws-create-no-seed-when-keyword-sentinel ()
  "ws-create does not seed :project-dir when persp-add-new returns a keyword."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-add-new) (lambda (_ws) :nil))
              ((symbol-function 'set-persp-parameter) (lambda (&rest _) nil)))
      (zettel-workspace--ws-create "ws1" "/tmp/p")
      (should-not (zettel-workspace--ws-get "ws1" :project-dir)))))

;;;; ---- Tests: --ws-protected-p ----

;;;; ---- Tests: --ws-add-buffer ----

(ert-deftest zettel-workspace-test-ws-add-buffer-delegates-when-bound ()
  "ws-add-buffer forwards buffer, persp, and switch to persp-add-buffer."
  (zettel-workspace-test--with-clean-state
    (let (captured)
      (cl-letf (((symbol-function 'persp-add-buffer)
                 (lambda (buf persp switch) (setq captured (list buf persp switch)))))
        (zettel-workspace--ws-add-buffer 'buf 'persp t)
        (should (equal captured '(buf persp t)))))))

(ert-deftest zettel-workspace-test-ws-add-buffer-noop-when-unbound ()
  "ws-add-buffer is a no-op when persp-add-buffer is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-add-buffer) nil))
      (fmakunbound 'persp-add-buffer)
      (should-not (zettel-workspace--ws-add-buffer 'buf 'persp nil)))))

;;;; ---- Tests: --ws-buffers ----

(ert-deftest zettel-workspace-test-ws-buffers-delegates-when-bound ()
  "ws-buffers returns the persp-buffers result for a non-nil persp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-buffers) (lambda (_persp) '(b1 b2))))
      (should (equal (zettel-workspace--ws-buffers 'persp) '(b1 b2))))))

(ert-deftest zettel-workspace-test-ws-buffers-returns-nil-for-nil-persp ()
  "ws-buffers returns nil when persp is nil, without calling persp-buffers."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-buffers)
               (lambda (_persp) (error "should not be called"))))
      (should-not (zettel-workspace--ws-buffers nil)))))

(ert-deftest zettel-workspace-test-ws-buffers-returns-nil-when-unbound ()
  "ws-buffers returns nil when persp-buffers is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-buffers) nil))
      (fmakunbound 'persp-buffers)
      (should-not (zettel-workspace--ws-buffers 'persp)))))

;;;; ---- Tests: --ws-rename-persp ----

(ert-deftest zettel-workspace-test-ws-rename-persp-renames-live-persp ()
  "ws-rename-persp renames the resolved persp and returns non-nil on success."
  (zettel-workspace-test--with-clean-state
    (let (captured logged-workspace)
      (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'a-persp))
                ((symbol-function 'persp-rename)
                 (lambda (new persp) (setq captured (list new persp)) t))
                ((symbol-function 'zettel-workspace--emit-log)
                 (lambda (ws &rest _args) (setq logged-workspace ws))))
        (should (zettel-workspace--ws-rename-persp "old" "new"))
        (should (equal captured '("new" a-persp)))
        (should (equal logged-workspace "new"))))))

(ert-deftest zettel-workspace-test-ws-rename-persp-returns-nil-on-failure ()
  "ws-rename-persp returns nil when a live persp exists but persp-rename fails."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'a-persp))
              ((symbol-function 'persp-rename) (lambda (_new _persp) nil)))
      (should-not (zettel-workspace--ws-rename-persp "old" "new")))))

(ert-deftest zettel-workspace-test-ws-rename-persp-noop-when-no-persp ()
  "ws-rename-persp returns non-nil and skips rename when OLD-WS has no live persp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) nil))
              ((symbol-function 'persp-rename)
               (lambda (&rest _) (error "should not be called"))))
      (should (zettel-workspace--ws-rename-persp "old" "new")))))

(ert-deftest zettel-workspace-test-ws-rename-persp-noop-when-unbound ()
  "ws-rename-persp returns non-nil when persp-rename is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-rename) nil))
      (fmakunbound 'persp-rename)
      (should (zettel-workspace--ws-rename-persp "old" "new")))))

;;;; ---- Tests: --ws-frame-ordered-names ----

(ert-deftest zettel-workspace-test-ws-frame-ordered-names-delegates-when-bound ()
  "ws-frame-ordered-names returns the persp fast-ordered list when bound."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-names-current-frame-fast-ordered)
               (lambda () '("a" "b" "c"))))
      (should (equal (zettel-workspace--ws-frame-ordered-names) '("a" "b" "c"))))))

(ert-deftest zettel-workspace-test-ws-frame-ordered-names-returns-nil-when-unbound ()
  "ws-frame-ordered-names returns nil when the persp helper is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-names-current-frame-fast-ordered) nil))
      (fmakunbound 'persp-names-current-frame-fast-ordered)
      (should-not (zettel-workspace--ws-frame-ordered-names)))))

;;;; ---- Tests: --ws-update-names-cache ----

(ert-deftest zettel-workspace-test-ws-update-names-cache-delegates-when-bound ()
  "ws-update-names-cache forwards NAMES to persp-update-names-cache."
  (zettel-workspace-test--with-clean-state
    (let (captured)
      (cl-letf (((symbol-function 'persp-update-names-cache)
                 (lambda (names) (setq captured names))))
        (zettel-workspace--ws-update-names-cache '("a" "b"))
        (should (equal captured '("a" "b")))))))

(ert-deftest zettel-workspace-test-ws-update-names-cache-noop-when-unbound ()
  "ws-update-names-cache is a no-op when persp-update-names-cache is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-update-names-cache) nil))
      (fmakunbound 'persp-update-names-cache)
      (should-not (zettel-workspace--ws-update-names-cache '("a"))))))

;;;; ---- Tests: --ws-window-conf ----

(ert-deftest zettel-workspace-test-ws-window-conf-delegates-when-bound ()
  "ws-window-conf returns the persp-window-conf result for a non-nil persp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-window-conf) (lambda (_persp) 'a-wconf)))
      (should (eq (zettel-workspace--ws-window-conf 'persp) 'a-wconf)))))

(ert-deftest zettel-workspace-test-ws-window-conf-returns-nil-for-nil-persp ()
  "ws-window-conf returns nil for a nil persp without calling persp-window-conf."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-window-conf)
               (lambda (_persp) (error "should not be called"))))
      (should-not (zettel-workspace--ws-window-conf nil)))))

(ert-deftest zettel-workspace-test-ws-window-conf-returns-nil-when-unbound ()
  "ws-window-conf returns nil when persp-window-conf is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-window-conf) nil))
      (fmakunbound 'persp-window-conf)
      (should-not (zettel-workspace--ws-window-conf 'persp)))))

;;;; ---- Tests: --ws-tab-face / --ws-tab-selected-face ----

(ert-deftest zettel-workspace-test-ws-tab-face-returns-doom-face-symbol ()
  "ws-tab-face returns the +workspace-tab-face symbol."
  (should (eq (zettel-workspace--ws-tab-face) '+workspace-tab-face)))

(ert-deftest zettel-workspace-test-ws-tab-selected-face-returns-doom-face-symbol ()
  "ws-tab-selected-face returns the +workspace-tab-selected-face symbol."
  (should (eq (zettel-workspace--ws-tab-selected-face) '+workspace-tab-selected-face)))

;;;; ---- Tests: --ws-register-project ----

(ert-deftest zettel-workspace-test-ws-register-project-delegates-when-bound ()
  "ws-register-project forwards DIR to projectile-add-known-project."
  (zettel-workspace-test--with-clean-state
    (let (captured)
      (cl-letf (((symbol-function 'projectile-add-known-project)
                 (lambda (dir) (setq captured dir))))
        (zettel-workspace--ws-register-project "/tmp/p/")
        (should (equal captured "/tmp/p/"))))))

(ert-deftest zettel-workspace-test-ws-register-project-noop-when-unbound ()
  "ws-register-project is a no-op when projectile-add-known-project is unbound."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'projectile-add-known-project) nil))
      (fmakunbound 'projectile-add-known-project)
      (should-not (zettel-workspace--ws-register-project "/tmp/p/")))))

;;;; ---- Tests: --ws-unregister-project ----

;;;; ---- Tests: --ws-switch-project ----

(ert-deftest zettel-workspace-test-ws-switch-project-delegates-when-bound ()
  "ws-switch-project forwards PROJECT to projectile-switch-project-by-name."
  (zettel-workspace-test--with-clean-state
    (let (captured)
      (cl-letf (((symbol-function 'projectile-switch-project-by-name)
                 (lambda (project) (setq captured project))))
        (zettel-workspace--ws-switch-project "/tmp/p/")
        (should (equal captured "/tmp/p/"))))))

(ert-deftest zettel-workspace-test-ws-switch-project-noop-when-unbound ()
  "ws-switch-project is a no-op when projectile-switch-project-by-name is unbound."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'projectile-switch-project-by-name) nil))
      (fmakunbound 'projectile-switch-project-by-name)
      (should-not (zettel-workspace--ws-switch-project "/tmp/p/")))))

;;;; ---- Tests: --ws-known-projects ----

;;;; ---- Tests: --ws-all-persps ----

(ert-deftest zettel-workspace-test-ws-all-persps-delegates-when-bound ()
  "ws-all-persps returns the raw persp-persps list when bound."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-persps) (lambda () '(p1 p2 nil))))
      (should (equal (zettel-workspace--ws-all-persps) '(p1 p2 nil))))))

(ert-deftest zettel-workspace-test-ws-all-persps-returns-nil-when-unbound ()
  "ws-all-persps returns nil when persp-persps is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-persps) nil))
      (fmakunbound 'persp-persps)
      (should-not (zettel-workspace--ws-all-persps)))))

;;;; ---- Tests: --ws-persp-name ----

(ert-deftest zettel-workspace-test-ws-persp-name-delegates-when-bound ()
  "ws-persp-name returns the safe-persp-name result when bound."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'safe-persp-name) (lambda (persp) (format "%s" persp))))
      (should (equal (zettel-workspace--ws-persp-name 'a-persp) "a-persp")))))

(ert-deftest zettel-workspace-test-ws-persp-name-returns-nil-when-unbound ()
  "ws-persp-name returns nil when safe-persp-name is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'safe-persp-name) nil))
      (fmakunbound 'safe-persp-name)
      (should-not (zettel-workspace--ws-persp-name 'a-persp)))))

(ert-deftest zettel-workspace-test-ws-persp-identity-is-bounded-and-opaque ()
  "Perspective diagnostics never print the recursive perspective payload."
  (let* ((secret "SECRET-PERSPECTIVE-PAYLOAD")
         (persp (list :name "ws" :window-state (list secret)))
         (identity (zettel-workspace--ws-persp-identity persp)))
    (should (equal identity (zettel-workspace--ws-persp-identity persp)))
    (should (string-match-p "\\`persp@[[:xdigit:]-]+\\'" identity))
    (should (< (string-bytes identity) 40))
    (should-not (string-match-p secret identity))))

(ert-deftest zettel-workspace-test-ws-persp-identity-rejects-nil-with-canonical-log ()
  "A missing perspective identity logs its cause before signalling."
  (let (record)
    (cl-letf (((symbol-function 'zettel-workspace--emit-log)
               (lambda (ws fmt &rest args)
                 (setq record (list ws (zettel-workspace-log-site-render fmt args))))))
      (should-error (zettel-workspace--ws-persp-identity nil) :type 'error))
    (should (zettel-workspace--central-log-scope-reason (car record)))
    (should (equal (cadr record)
                   "ws-persp-identity: rejected reason=nil-perspective"))))

;;;; ---- Tests: --ws-doom-project-name ----

(ert-deftest zettel-workspace-test-doom-project-name-answers-the-workspace-at-the-root ()
  "A project root holding a live workspace is named for that workspace."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (cl-letf (((symbol-function 'doom-project-root) (lambda (&optional _dir) "/tmp/repo/"))
              ((symbol-function 'zettel-workspace--ws-name-for-dir)
               (lambda (dir) (and (equal dir "/tmp/repo/") "main (repo)"))))
      ;; Act + Assert.
      (should (equal (zettel-workspace--ws-doom-project-name (lambda (&optional _dir) "repo") "/tmp/repo/")
                     "main (repo)")))))

(ert-deftest zettel-workspace-test-doom-project-name-defers-for-a-plain-project ()
  "A project root holding no workspace keeps the configured name."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (cl-letf (((symbol-function 'doom-project-root) (lambda (&optional _dir) "/tmp/plain/"))
              ((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_dir) nil)))
      ;; Act + Assert.
      (should (equal (zettel-workspace--ws-doom-project-name (lambda (&optional _dir) "plain") "/tmp/plain/")
                     "plain")))))

;;;; ---- Tests: --ws-switch-project-display ----

(ert-deftest zettel-workspace-test-switch-project-display-workspace-keeps-its-panel ()
  "A switch to a workspace dir opens NO magit: the panel owns that display."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let (magit-dirs)
      (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_dir) "ws-one"))
                ((symbol-function 'doom-real-buffer-list) (lambda (&optional _b) nil))
                ((symbol-function 'zettel-workspace--magit-status-same-window)
                 (lambda (dir) (push dir magit-dirs))))
        ;; Act.
        (zettel-workspace--ws-switch-project-display "/tmp/ws-one/")
        ;; Assert.
        (should-not magit-dirs)))))

(ert-deftest zettel-workspace-test-switch-project-display-empty-project-shows-magit ()
  "A plain project with nothing open still lands on magit status."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let (magit-dirs)
      (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_dir) nil))
                ((symbol-function 'doom-real-buffer-list) (lambda (&optional _b) nil))
                ((symbol-function 'zettel-workspace--magit-status-same-window)
                 (lambda (dir) (push dir magit-dirs))))
        ;; Act.
        (zettel-workspace--ws-switch-project-display "/tmp/plain/")
        ;; Assert.
        (should (equal magit-dirs '("/tmp/plain/")))))))

(ert-deftest zettel-workspace-test-switch-project-display-open-project-opens-nothing ()
  "A plain project that already has buffers open is left as it is."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let (magit-dirs)
      (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_dir) nil))
                ((symbol-function 'doom-real-buffer-list)
                 (lambda (&optional _b) (list (current-buffer))))
                ((symbol-function 'zettel-workspace--magit-status-same-window)
                 (lambda (dir) (push dir magit-dirs))))
        ;; Act.
        (zettel-workspace--ws-switch-project-display "/tmp/plain/")
        ;; Assert.
        (should-not magit-dirs)))))

;;;; ---- Tests: --ws-install-persp-policy ----

(ert-deftest zettel-workspace-test-persp-policy-never-recycles-the-workspace-being-left ()
  "A project switch always makes its own workspace, never renaming the old one.

Doom's `+workspaces-switch-to-project-h\=' recycles the workspace being
LEFT -- `+workspace-rename\=' onto the entered project's name -- whenever
`+workspaces-on-switch-project-behavior\=' is `non-empty\=' and
`+workspace-buffer-list\=' is empty.  A Zettel workspace showing its
agent IS empty by that test, because the panel is a webview buffer and
deliberately not a `doom-real-buffer-list\=' member, so the abandoned
workspace's persp left `persp-names-cache\=' under its old name while the
registry and the roster kept carrying it -- and its TAB vanished."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let ((+workspaces-on-switch-project-behavior 'non-empty)
          (+workspaces-switch-project-function nil)
          (persp-auto-resume-time nil)
          (persp-auto-save-opt nil)
          (persp-kill-foreign-buffer-behaviour nil)
          (persp-set-frame-buffer-predicate nil))
      ;; Act.
      (zettel-workspace--ws-install-persp-policy)
      ;; Assert.
      (should (eq +workspaces-on-switch-project-behavior t)))))

(ert-deftest zettel-workspace-test-persp-policy-lands-a-project-switch-on-the-panel ()
  "The policy installs Zettel's own switch-project display function."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let ((+workspaces-on-switch-project-behavior nil)
          (+workspaces-switch-project-function nil)
          (persp-auto-resume-time nil)
          (persp-auto-save-opt nil)
          (persp-kill-foreign-buffer-behaviour nil)
          (persp-set-frame-buffer-predicate nil))
      ;; Act.
      (zettel-workspace--ws-install-persp-policy)
      ;; Assert.
      (should (eq +workspaces-switch-project-function
                  #'zettel-workspace--ws-switch-project-display)))))

;;;; ---- Tests: --record-workspace-history ----

(ert-deftest zettel-workspace-test-record-workspace-history-noop-when-no-current ()
  "With no current workspace the activation stamps nothing and does not fail."
  (zettel-workspace-test--with-clean-state
    (let ((stamped nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil))
                ((symbol-function 'zettel-workspace--stamp-workspace-viewed)
                 (lambda (name) (push name stamped))))
        (zettel-workspace--record-workspace-history)
        (should-not stamped)))))

(ert-deftest zettel-workspace-test-record-workspace-history-skips-unknown-stamp ()
  "An activation of a foreign persp does not stub-create an entry."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "main")))
      (zettel-workspace--record-workspace-history)
      (should-not (zettel-workspace--ws-known-p "main")))))

(ert-deftest zettel-workspace-test-record-workspace-history-keeps-a-walk-landing-out ()
  "The workspace a recency-walk step landed on is not stamped, and the walk stands."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--recency-walk-landing "b")
          (zettel-workspace--recency-walk-origin "a"))
      (zettel-workspace--ws-put "b" :project-dir "/tmp/b")
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "b")))
        (zettel-workspace--record-workspace-history)
        (should-not (zettel-workspace--ws-get "b" :last-viewed-at))
        (should (equal zettel-workspace--recency-walk-landing "b"))
        (should (equal zettel-workspace--recency-walk-origin "a"))))))

(ert-deftest zettel-workspace-test-record-workspace-history-another-activation-ends-the-walk ()
  "Activating any other workspace ends the walk, its origin with its landing."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--recency-walk-landing "b")
          (zettel-workspace--recency-walk-origin "a"))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "c")))
        (zettel-workspace--record-workspace-history)
        (should-not zettel-workspace--recency-walk-landing)
        (should-not zettel-workspace--recency-walk-origin)))))

(ert-deftest zettel-workspace-test-the-visit-history-is-gone ()
  "Emacs keeps no recency of its own: the daemon='s interaction instant is the
order."
  (dolist (symbol '(zettel-workspace--workspace-history zettel-workspace--current-visit
                    zettel-workspace--last-ended-visit zettel-workspace-visit-dwell-seconds))
    (should-not (boundp symbol)))
  (dolist (symbol '(zettel-workspace--selection-history zettel-workspace--end-visit zettel-workspace--keep-visit
                    zettel-workspace--note-visit-prompted zettel-workspace--note-workspace-created))
    (should-not (fboundp symbol))))

(ert-deftest zettel-workspace-test-record-workspace-history-stamps-last-viewed-at ()
  "record-workspace-history stamps :last-viewed-at on the activated known
workspace."
  (zettel-workspace-test--with-clean-state
    (progn
      (zettel-workspace--ws-put "a" :project-dir "/tmp/a")
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "a"))
                ((symbol-function 'current-time) (lambda () '(25000 0))))
        (zettel-workspace--record-workspace-history)
        (should (equal (zettel-workspace--ws-get "a" :last-viewed-at) '(25000 0)))))))

(ert-deftest zettel-workspace-test-record-workspace-history-eager-open-skips-last-viewed-stamp ()
  "record-workspace-history does not stamp :last-viewed-at on the
transiently activated workspace while eager-open is in progress."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--eager-open-in-progress t))
      (zettel-workspace--ws-put "generated" :project-dir "/tmp/g")
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "generated"))
                ((symbol-function 'current-time) (lambda () '(25000 0))))
        (zettel-workspace--record-workspace-history)
        (should-not (zettel-workspace--ws-get "generated" :last-viewed-at))))))

(ert-deftest zettel-workspace-test-stamp-workspace-viewed-stamps-a-known-workspace ()
  "A known workspace is stamped viewed now."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "a" :project-dir "/tmp/a")
    (cl-letf (((symbol-function 'current-time) (lambda () '(25000 0))))
      (zettel-workspace--stamp-workspace-viewed "a")
      (should (equal (zettel-workspace--ws-get "a" :last-viewed-at) '(25000 0))))))

(ert-deftest zettel-workspace-test-stamp-workspace-viewed-leaves-an-unknown-name-unknown ()
  "An unknown name is not stub-created by the stamp."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--stamp-workspace-viewed "main")
    (should-not (zettel-workspace--ws-known-p "main"))))

(ert-deftest zettel-workspace-test-stamp-workspace-viewed-is-the-one-stamp-writer ()
  "Arrival and departure both stamp through
`zettel-workspace--stamp-workspace-viewed'."
  (zettel-workspace-test--with-clean-state
    (let ((stamped nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "a"))
                ((symbol-function 'zettel-workspace--stamp-workspace-viewed)
                 (lambda (name) (push name stamped))))
        (zettel-workspace--record-workspace-history)
        (zettel-workspace--stamp-workspace-departure)
        (should (equal stamped '("a" "a")))))))

(ert-deftest zettel-workspace-test-stamp-workspace-departure-stamps-the-departing-workspace ()
  "Leaving a known workspace restamps its `:last-viewed-at' with now."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "a" :project-dir "/tmp/a")
    (zettel-workspace--ws-put "a" :last-viewed-at '(100 0))
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "a"))
              ((symbol-function 'current-time) (lambda () '(25000 0))))
      (zettel-workspace--stamp-workspace-departure 'frame)
      (should (equal (zettel-workspace--ws-get "a" :last-viewed-at) '(25000 0))))))

(ert-deftest zettel-workspace-test-stamp-workspace-departure-skips-an-unknown-persp ()
  "Leaving a foreign persp stub-creates no workspace entry."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "main")))
      (zettel-workspace--stamp-workspace-departure)
      (should-not (zettel-workspace--ws-known-p "main")))))

(ert-deftest zettel-workspace-test-stamp-workspace-departure-skips-no-current-workspace ()
  "With no current workspace the departure stamps nothing and does not fail."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil)))
      (should-not (zettel-workspace--stamp-workspace-departure)))))

(ert-deftest zettel-workspace-test-stamp-workspace-departure-skips-an-eager-open ()
  "Leaving a workspace during an eager open stamps nothing: it was no visit."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--eager-open-in-progress t))
      (zettel-workspace--ws-put "generated" :project-dir "/tmp/g")
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "generated")))
        (zettel-workspace--stamp-workspace-departure)
        (should-not (zettel-workspace--ws-get "generated" :last-viewed-at))))))

(ert-deftest zettel-workspace-test-stamp-workspace-departure-skips-a-walk-landing ()
  "Leaving a recency-walk landing stamps nothing: its arrival recorded no visit."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--recency-walk-landing "b"))
      (zettel-workspace--ws-put "b" :project-dir "/tmp/b")
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "b")))
        (zettel-workspace--stamp-workspace-departure)
        (should-not (zettel-workspace--ws-get "b" :last-viewed-at))))))

(ert-deftest zettel-workspace-test-clear-recency-walk-clears-stamps-logs-and-returns-the-landing ()
  "Clearing a walk drops its landing, stamps it viewed, logs it, and returns it."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((zettel-workspace--recency-walk-landing "b")
          (zettel-workspace--recency-walk-origin "a")
          (stamped nil)
          (records nil))
      (cl-letf (((symbol-function 'zettel-workspace--stamp-workspace-viewed)
                 (lambda (name) (push name stamped)))
                ((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws fmt &rest args) (push (cons ws (zettel-workspace-log-site-render fmt args)) records))))
        ;; Act
        (should (equal (zettel-workspace--clear-recency-walk "c" "why") "b")))
      ;; Assert
      (should-not zettel-workspace--recency-walk-landing)
      (should-not zettel-workspace--recency-walk-origin)
      (should (equal stamped '("b")))
      (should (equal records '(("c" . "elisp.workspace.recency-walk-ended landing=b reason=why")))))))

(ert-deftest zettel-workspace-test-clear-recency-walk-without-a-walk-fails-hard ()
  "Clearing a walk that is not running is a bug, so it signals and stamps nothing."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((zettel-workspace--recency-walk-landing nil)
          (stamped nil)
          (fatals nil))
      (cl-letf (((symbol-function 'zettel-workspace--stamp-workspace-viewed)
                 (lambda (name) (push name stamped)))
                ((symbol-function 'zettel-workspace--emit-fatal)
                 (lambda (ws fmt &rest args)
                   (push (cons ws (zettel-workspace-log-site-render fmt args)) fatals)
                   (error "fatal"))))
        ;; Act
        (should-error (zettel-workspace--clear-recency-walk "c" "why")))
      ;; Assert
      (should (equal fatals '(("c" . "elisp.workspace.recency-walk-clear-without-walk reason=why"))))
      (should-not stamped))))


;;;; ---- Tests: --end-recency-walk ----

(ert-deftest zettel-workspace-test-end-recency-walk-clears-the-walk ()
  "Ending a walk clears its landing and its origin, through the one clear."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--recency-walk-landing "b")
          (zettel-workspace--recency-walk-origin "a")
          (calls nil))
      (cl-letf (((symbol-function 'zettel-workspace--stamp-workspace-viewed) #'ignore))
        (zettel-workspace--end-recency-walk "x" "activation"))
      (should-not zettel-workspace--recency-walk-landing)
      (should-not zettel-workspace--recency-walk-origin))))

(ert-deftest zettel-workspace-test-end-recency-walk-without-a-walk-changes-nothing ()
  "With no walk running, ending one does nothing and does not fail."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--recency-walk-landing nil)
          (zettel-workspace--recency-walk-origin nil))
      (should-not (zettel-workspace--end-recency-walk "x" "activation"))
      (should-not zettel-workspace--recency-walk-origin))))

;;;; ---- Tests: --ws-new ----

;;;; ---- Tests: --ws-persp-kill ----

(ert-deftest zettel-workspace-test-ws-persp-kill-delegates-when-bound ()
  "ws-persp-kill calls persp-kill with the given ws name."
  (zettel-workspace-test--with-clean-state
    (let (killed)
      (cl-letf (((symbol-function 'persp-kill) (lambda (ws) (setq killed ws))))
        (zettel-workspace--ws-persp-kill "doomed")
        (should (equal killed "doomed"))))))

(ert-deftest zettel-workspace-test-ws-persp-kill-noop-when-unbound ()
  "ws-persp-kill is a no-op when persp-kill is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-kill) nil))
      (fmakunbound 'persp-kill)
      (should-not (zettel-workspace--ws-persp-kill "doomed")))))

(ert-deftest zettel-workspace-test-ws-persp-kill-retires-the-windows-first ()
  "The persp's windows are retired BEFORE `persp-kill' walks its buffers.
persp-mode retires a removed buffer from its window with
`set-window-buffer', which a strongly dedicated agent panel window
refuses -- so a kill that reached persp-mode first aborted mid-walk and
left the workspace's tab on the bar."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((order nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
                ((symbol-function 'zettel-workspace--ws-buffers)
                 (lambda (_persp) (list (current-buffer))))
                ((symbol-function 'zettel-workspace-window--delete-buffer-windows)
                 (lambda (&rest _) (push 'retire order)))
                ((symbol-function 'persp-kill) (lambda (_ws) (push 'kill order))))
        ;; Act
        (zettel-workspace--ws-persp-kill "doomed")
        ;; Assert
        (should (equal (nreverse order) '(retire kill)))))))

;;;; ---- Tests: --ws-retire-persp-windows ----

(ert-deftest zettel-workspace-test-ws-retire-persp-windows-retires-each-live-buffer ()
  "Every live buffer of the persp has its windows retired."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((buf-a (generate-new-buffer " *retire-a*"))
          (buf-b (generate-new-buffer " *retire-b*"))
          (retired nil))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
                    ((symbol-function 'zettel-workspace--ws-buffers)
                     (lambda (_persp) (list buf-a buf-b)))
                    ((symbol-function 'zettel-workspace-window--delete-buffer-windows)
                     (lambda (buf &rest _) (push buf retired))))
            ;; Act
            (zettel-workspace--ws-retire-persp-windows "doomed")
            ;; Assert
            (should (equal (nreverse retired) (list buf-a buf-b))))
        (kill-buffer buf-a)
        (kill-buffer buf-b)))))

(ert-deftest zettel-workspace-test-ws-retire-persp-windows-skips-a-dead-buffer ()
  "A buffer persp-mode still lists but that is already killed is skipped."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((dead (generate-new-buffer " *retire-dead*"))
          (retired nil))
      (kill-buffer dead)
      (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
                ((symbol-function 'zettel-workspace--ws-buffers) (lambda (_persp) (list dead)))
                ((symbol-function 'zettel-workspace-window--delete-buffer-windows)
                 (lambda (buf &rest _) (push buf retired))))
        ;; Act
        (zettel-workspace--ws-retire-persp-windows "doomed")
        ;; Assert
        (should-not retired)))))

(ert-deftest zettel-workspace-test-ws-retire-persp-windows-noop-without-a-persp ()
  "A name with no live perspective retires nothing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((retired nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace-window--delete-buffer-windows)
                 (lambda (buf &rest _) (push buf retired))))
        ;; Act
        (zettel-workspace--ws-retire-persp-windows "doomed")
        ;; Assert
        (should-not retired)))))

(ert-deftest zettel-workspace-test-ws-retire-persp-windows-skips-a-foreign-buffer ()
  "A foreign-owned buffer drifted into the persp is not passed to window deletion."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((foreign (generate-new-buffer " *retire-foreign*"))
          (retired nil))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
                    ((symbol-function 'zettel-workspace--ws-buffers) (lambda (_persp) (list foreign)))
                    ((symbol-function 'zettel-workspace--foreign-owned-buffer-p)
                     (lambda (buf _ws) (eq buf foreign)))
                    ((symbol-function 'zettel-workspace--buffer-owner) (lambda (_buf) "neighbor"))
                    ((symbol-function 'zettel-workspace-window--delete-buffer-windows)
                     (lambda (buf &rest _) (push buf retired))))
            ;; Act
            (zettel-workspace--ws-retire-persp-windows "doomed")
            ;; Assert
            (should-not retired))
        (kill-buffer foreign)))))

(ert-deftest zettel-workspace-test-ws-retire-persp-windows-retires-an-owned-buffer ()
  "An owned buffer is passed to window deletion even when the foreign-skip check
runs."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((owned (generate-new-buffer " *retire-owned*"))
          (retired nil))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
                    ((symbol-function 'zettel-workspace--ws-buffers) (lambda (_persp) (list owned)))
                    ((symbol-function 'zettel-workspace--foreign-owned-buffer-p) (lambda (_buf _ws) nil))
                    ((symbol-function 'zettel-workspace-window--delete-buffer-windows)
                     (lambda (buf &rest _) (push buf retired))))
            ;; Act
            (zettel-workspace--ws-retire-persp-windows "doomed")
            ;; Assert
            (should (equal retired (list owned))))
        (kill-buffer owned)))))

;;;; ---- Tests: --ws-shared-unowned-buffer-p ----

(ert-deftest zettel-workspace-test-ws-shared-unowned-buffer-p-answers-t-for-a-buffer-another-persp-holds ()
  "An unowned buffer that another live persp also holds is shared."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *shared*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
                    ((symbol-function 'persp-other-persps-with-buffer-except-nil)
                     (lambda (&rest _) (list 'keeper-persp))))
            ;; Act / Assert
            (should (zettel-workspace--ws-shared-unowned-buffer-p buf "doomed")))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-ws-shared-unowned-buffer-p-answers-nil-for-a-buffer-only-this-persp-holds ()
  "An unowned buffer no other persp holds belongs to the dying workspace alone."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *solo*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
                    ((symbol-function 'persp-other-persps-with-buffer-except-nil)
                     (lambda (&rest _) nil)))
            ;; Act / Assert
            (should-not (zettel-workspace--ws-shared-unowned-buffer-p buf "doomed")))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-ws-shared-unowned-buffer-p-answers-nil-for-an-owned-buffer ()
  "A buffer a Zettel workspace owns is answered by ownership, not sharing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *owned*")))
      (unwind-protect
          (progn
            (with-current-buffer buf (setq-local zettel-workspace--owning-workspace "doomed"))
            (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
                      ((symbol-function 'persp-other-persps-with-buffer-except-nil)
                       (lambda (&rest _) (list 'keeper-persp))))
              ;; Act / Assert
              (should-not (zettel-workspace--ws-shared-unowned-buffer-p buf "doomed"))))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-ws-retire-persp-windows-skips-a-shared-buffer ()
  "An unowned buffer another persp also holds keeps its windows: they may be
the landing workspace's."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((shared (generate-new-buffer " *retire-shared*"))
          (retired nil))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
                    ((symbol-function 'zettel-workspace--ws-buffers) (lambda (_persp) (list shared)))
                    ((symbol-function 'persp-other-persps-with-buffer-except-nil)
                     (lambda (&rest _) (list 'keeper-persp)))
                    ((symbol-function 'zettel-workspace-window--delete-buffer-windows)
                     (lambda (buf &rest _) (push buf retired))))
            ;; Act
            (zettel-workspace--ws-retire-persp-windows "doomed")
            ;; Assert
            (should-not retired))
        (kill-buffer shared)))))

;;;; ---- Tests: --ws-remove-buffer ----

(ert-deftest zettel-workspace-test-ws-remove-buffer-delegates-when-bound ()
  "ws-remove-buffer calls persp-remove-buffer with the given buffer."
  (zettel-workspace-test--with-clean-state
    (let (removed)
      (cl-letf (((symbol-function 'persp-remove-buffer) (lambda (buf) (setq removed buf))))
        (zettel-workspace--ws-remove-buffer 'buf)
        (should (eq removed 'buf))))))

(ert-deftest zettel-workspace-test-ws-remove-buffer-noop-when-unbound ()
  "ws-remove-buffer is a no-op when persp-remove-buffer is not fboundp."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'persp-remove-buffer) nil))
      (fmakunbound 'persp-remove-buffer)
      (should-not (zettel-workspace--ws-remove-buffer 'buf)))))

(ert-deftest zettel-workspace-test-ws-remove-buffer-suppresses-autokill ()
  "ws-remove-buffer nils persp-autokill-buffer-on-remove for the removal.
Doom's `kill-weak' would otherwise let persp-mode kill the detached
buffer, taking the frontend webview (persp-free, xwidget-bearing) with it."
  (zettel-workspace-test--with-clean-state
    (let ((persp-autokill-buffer-on-remove 'kill-weak)
          observed)
      (cl-letf (((symbol-function 'persp-remove-buffer)
                 (lambda (_buf) (setq observed persp-autokill-buffer-on-remove))))
        (zettel-workspace--ws-remove-buffer 'buf)
        (should-not observed)))))

(ert-deftest zettel-workspace-test-ws-remove-buffer-restores-autokill ()
  "ws-remove-buffer leaves persp-autokill-buffer-on-remove untouched afterward."
  (zettel-workspace-test--with-clean-state
    (let ((persp-autokill-buffer-on-remove 'kill-weak))
      (cl-letf (((symbol-function 'persp-remove-buffer) #'ignore))
        (zettel-workspace--ws-remove-buffer 'buf)
        (should (eq persp-autokill-buffer-on-remove 'kill-weak))))))

;;;; ---- Tests: --ws-nil-name ----

;;;; ---- Tests: --ws-names-cache ----

(ert-deftest zettel-workspace-test-ws-names-cache-returns-cache-when-bound ()
  "ws-names-cache returns the persp-names-cache list when bound and non-empty."
  (zettel-workspace-test--with-clean-state
    (let ((persp-names-cache '("main" "ws-a")))
      (should (equal (zettel-workspace--ws-names-cache) '("main" "ws-a"))))))

(ert-deftest zettel-workspace-test-ws-names-cache-returns-nil-when-empty ()
  "ws-names-cache returns nil when persp-names-cache is empty."
  (zettel-workspace-test--with-clean-state
    (let ((persp-names-cache nil))
      (should-not (zettel-workspace--ws-names-cache)))))

;;;; ---- Tests: --workspace-for-buffer (moved from test-status.el) ----

;;;; ---- Tests: reorder-workspace-to-front (moved from test-status.el) ----

(ert-deftest zettel-workspace-test-reorder-to-front-moves-to-leftmost-visible ()
  "reorder-workspace-to-front moves WS to the first visible slot,
immediately after `persp-nil-name'."
  (zettel-workspace-test--with-clean-state
    (let* ((persp-nil-name "main")
           (persp-names-cache '("main" "ws-a" "ws-b" "merge-failed-ws"))
           (captured nil))
      (cl-letf (((symbol-function 'persp-update-names-cache)
                 (lambda (new-cache) (setq captured new-cache))))
        (zettel-workspace--reorder-workspace-to-front "merge-failed-ws")
        (should (equal captured '("main" "merge-failed-ws" "ws-a" "ws-b")))))))

(ert-deftest zettel-workspace-test-reorder-to-front-without-nil-name ()
  "When persp-nil-name is unset, the front-reorder places WS at index 0
of the cache (no sentinel head)."
  (zettel-workspace-test--with-clean-state
    (let* ((persp-nil-name nil)
           (persp-names-cache '("ws-a" "ws-b" "merge-failed-ws"))
           (captured nil))
      (cl-letf (((symbol-function 'persp-update-names-cache)
                 (lambda (new-cache) (setq captured new-cache))))
        (zettel-workspace--reorder-workspace-to-front "merge-failed-ws")
        (should (equal captured '("merge-failed-ws" "ws-a" "ws-b")))))))

(ert-deftest zettel-workspace-test-reorder-to-front-noop-when-not-in-cache ()
  "reorder-workspace-to-front no-ops when WS is not in `persp-names-cache'."
  (zettel-workspace-test--with-clean-state
    (let* ((persp-nil-name "main")
           (persp-names-cache '("main" "ws-a"))
           (captured nil))
      (cl-letf (((symbol-function 'persp-update-names-cache)
                 (lambda (new-cache) (setq captured new-cache))))
        (zettel-workspace--reorder-workspace-to-front "missing-ws")
        (should-not captured)))))

(ert-deftest zettel-workspace-test-reorder-to-front-logs-bail-not-in-cache ()
  "reorder-workspace-to-front emits a BAIL/not-in-cache log line when WS is
missing."
  (zettel-workspace-test--with-clean-state
    (let* ((persp-names-cache '("main" "ws-a"))
           (logs nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logs)))
        (zettel-workspace--reorder-workspace-to-front "missing-ws")
        (should (cl-find-if (lambda (l)
                              (and (string-match-p "reorder-workspace-to-front: BAIL" l)
                                   (string-match-p "reason=not-in-cache" l)))
                            logs))))))

(ert-deftest zettel-workspace-test-reorder-to-front-logs-apply-on-success ()
  "reorder-workspace-to-front emits an APPLY log line on the success path."
  (zettel-workspace-test--with-clean-state
    (let* ((persp-nil-name "main")
           (persp-names-cache '("main" "ws-a" "merge-failed-ws"))
           (logs nil))
      (cl-letf (((symbol-function 'persp-update-names-cache) (lambda (_) nil))
                ((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logs)))
        (zettel-workspace--reorder-workspace-to-front "merge-failed-ws")
        (should (cl-find-if (lambda (l)
                              (string-match-p "reorder-workspace-to-front: APPLY" l))
                            logs))))))

(ert-deftest zettel-workspace-test-reorder-to-front-preserves-nil-persp-position ()
  "reorder-workspace-to-front keeps persp-nil-name at the head of the cache."
  (zettel-workspace-test--with-clean-state
    (let* ((persp-nil-name "main")
           (persp-names-cache '("main" "ws-a" "merge-failed-ws"))
           (captured nil))
      (cl-letf (((symbol-function 'persp-update-names-cache)
                 (lambda (new-cache) (setq captured new-cache))))
        (zettel-workspace--reorder-workspace-to-front "merge-failed-ws")
        (should (equal (car captured) "main"))))))

(ert-deftest zettel-workspace-test-reorder-to-front-preserves-cache-string-identity ()
  "After reorder, the WS slot in `persp-names-cache' is `eq' to the
canonical string already in the cache, NOT to the (potentially fresh)
WS argument.  Same guarantee as `reorder-workspace-by-priority' — see
workspace.el for the persp-mode identity rationale."
  (zettel-workspace-test--with-clean-state
    (let* ((canonical (copy-sequence "merge-failed-ws"))
           (fresh (copy-sequence "merge-failed-ws"))
           (persp-nil-name "main")
           (persp-names-cache (list "main" "ws-a" canonical))
           (captured nil))
      (should-not (eq canonical fresh))
      (cl-letf (((symbol-function 'persp-update-names-cache)
                 (lambda (new-cache) (setq captured new-cache))))
        (zettel-workspace--reorder-workspace-to-front fresh)
        (let ((injected (car (member "merge-failed-ws" captured))))
          (should injected)
          (should (eq injected canonical))
          (should-not (eq injected fresh)))))))

(ert-deftest zettel-workspace-test-reorder-to-front-idempotent-when-already-front ()
  "Reordering a WS that is already at the visible front leaves the cache
in the same shape (still leftmost, nil-name still at head)."
  (zettel-workspace-test--with-clean-state
    (let* ((persp-nil-name "main")
           (persp-names-cache '("main" "merge-failed-ws" "ws-a" "ws-b"))
           (captured nil))
      (cl-letf (((symbol-function 'persp-update-names-cache)
                 (lambda (new-cache) (setq captured new-cache))))
        (zettel-workspace--reorder-workspace-to-front "merge-failed-ws")
        (should (equal captured '("main" "merge-failed-ws" "ws-a" "ws-b")))))))

;;;; ---- Tests: repo grouping + folding ----------------------------------

(ert-deftest zettel-workspace-test-ws-repo-key-uses-cached-group-key ()
  "`--ws-repo-key' short-circuits on the cached `:group-key' (no git)."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :project-dir "/tmp/ws/")
    (zettel-workspace--ws-put "ws" :group-key "/repos/doom/.git")
    (should (equal (zettel-workspace--ws-repo-key "ws") "/repos/doom/.git"))))

;;;; ---- Tests: zettel-workspace--main-worktree-for-dir ----

(ert-deftest zettel-workspace-test-main-worktree-for-dir-from-linked-worktree ()
  "`--main-worktree-for-dir' names the main checkout from a linked worktree."
  (cl-letf (((symbol-function 'zettel-workspace--git-string-quiet)
             (lambda (&rest _) "/repos/doom/.git")))
    (should (equal (zettel-workspace--main-worktree-for-dir "/repos/doom-worktrees/feat/")
                   (zettel-workspace--path-canonical "/repos/doom")))))

(ert-deftest zettel-workspace-test-main-worktree-for-dir-from-main-checkout ()
  "`--main-worktree-for-dir' names the main checkout from the main checkout itself."
  (cl-letf (((symbol-function 'zettel-workspace--git-string-quiet)
             (lambda (&rest _) ".git")))
    (should (equal (zettel-workspace--main-worktree-for-dir "/repos/doom/")
                   (zettel-workspace--path-canonical "/repos/doom")))))

(ert-deftest zettel-workspace-test-main-worktree-for-dir-not-a-repository ()
  "`--main-worktree-for-dir' answers nil when DIR is in no git repository."
  (cl-letf (((symbol-function 'zettel-workspace--git-string-quiet)
             (lambda (&rest _) "fatal: not a git repository")))
    (should (null (zettel-workspace--main-worktree-for-dir "/tmp/nowhere/")))))

(ert-deftest zettel-workspace-test-main-worktree-for-dir-nil-dir ()
  "`--main-worktree-for-dir' answers nil for a nil DIR without shelling out."
  (cl-letf (((symbol-function 'zettel-workspace--git-string-quiet)
             (lambda (&rest _) (error "must not shell out for nil dir"))))
    (should (null (zettel-workspace--main-worktree-for-dir nil)))))

(ert-deftest zettel-workspace-test-repo-key-for-dir-nil-dir ()
  "`--repo-key-for-dir' returns nil for a nil DIR without shelling out."
  (cl-letf (((symbol-function 'zettel-workspace--git-string-quiet)
             (lambda (&rest _) (error "must not shell out for nil dir"))))
    (should (null (zettel-workspace--repo-key-for-dir nil)))))

(ert-deftest zettel-workspace-test-repo-key-for-dir-absolute-output ()
  "`--repo-key-for-dir' canonicalizes an absolute git common-dir."
  (cl-letf (((symbol-function 'zettel-workspace--git-string-quiet)
             (lambda (&rest _) "/repos/doom/.git")))
    (should (equal (zettel-workspace--repo-key-for-dir "/tmp/ws/")
                   (zettel-workspace--path-canonical "/repos/doom/.git")))))

(ert-deftest zettel-workspace-test-repo-key-for-dir-relative-output ()
  "`--repo-key-for-dir' expands a relative common-dir against DIR."
  (cl-letf (((symbol-function 'zettel-workspace--git-string-quiet)
             (lambda (&rest _) ".git")))
    (should (equal (zettel-workspace--repo-key-for-dir "/repos/doom/")
                   (zettel-workspace--path-canonical "/repos/doom/.git")))))

(ert-deftest zettel-workspace-test-repo-key-for-dir-fatal-output ()
  "`--repo-key-for-dir' maps a git \"fatal...\" answer onto nil."
  (cl-letf (((symbol-function 'zettel-workspace--git-string-quiet)
             (lambda (&rest _) "fatal: not a git repository")))
    (should (null (zettel-workspace--repo-key-for-dir "/tmp/nowhere/")))))

(ert-deftest zettel-workspace-test-repo-key-for-dir-empty-output ()
  "`--repo-key-for-dir' maps an empty git answer onto nil."
  (cl-letf (((symbol-function 'zettel-workspace--git-string-quiet)
             (lambda (&rest _) "")))
    (should (null (zettel-workspace--repo-key-for-dir "/tmp/ws/")))))

(ert-deftest zettel-workspace-test-ws-repo-key-derives-and-caches-group-key ()
  "`--ws-repo-key' derives via `--repo-key-for-dir' and caches `:group-key'."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :project-dir "/tmp/ws/")
    (cl-letf (((symbol-function 'zettel-workspace--ws-dir)
               (lambda (_ws) "/tmp/ws/"))
              ((symbol-function 'zettel-workspace--git-string-quiet)
               (lambda (&rest _) "/repos/doom/.git")))
      (let ((key (zettel-workspace--ws-repo-key "ws")))
        (should (equal key (zettel-workspace--path-canonical "/repos/doom/.git")))
        (should (equal (zettel-workspace--ws-get "ws" :group-key) key))))))

(ert-deftest zettel-workspace-test-ws-repo-group-falls-back-to-unknown-sentinel ()
  "`--ws-repo-group' maps an unresolvable repo onto the `(no repo)' sentinel."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :project-dir "/tmp/ws/")
    (cl-letf (((symbol-function 'zettel-workspace--git-string-quiet)
               (lambda (&rest _) "")))
      (should (equal (zettel-workspace--ws-repo-group "ws")
                     zettel-workspace--repo-key-unknown)))))

(ert-deftest zettel-workspace-test-toggle-repo-fold-folds ()
  "`--toggle-repo-fold' on an unfolded repo folds it."
  (zettel-workspace-test--with-clean-state
    (should (zettel-workspace--toggle-repo-fold "/repos/doom/.git"))
    (should (zettel-workspace--repo-folded-p "/repos/doom/.git"))))

(ert-deftest zettel-workspace-test-toggle-repo-fold-unfolds ()
  "`--toggle-repo-fold' on a folded repo unfolds it."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--toggle-repo-fold "/repos/doom/.git")
    (should-not (zettel-workspace--toggle-repo-fold "/repos/doom/.git"))
    (should-not (zettel-workspace--repo-folded-p "/repos/doom/.git"))))

(ert-deftest zettel-workspace-test-toggle-repo-fold-errors-on-nil-group ()
  "`--toggle-repo-fold' fails hard on a nil repo group rather than folding nothing."
  (zettel-workspace-test--with-clean-state
    (should-error (zettel-workspace--toggle-repo-fold nil))))

(ert-deftest zettel-workspace-test-repo-folded-p-false-for-untouched-repo ()
  "`--repo-folded-p' is nil for a repo that was never folded."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--repo-folded-p "/repos/doom/.git"))))

;;;; ---- The two context cuts --------------------------------------------

(ert-deftest zettel-workspace-test-ws-state-icon-question ()
  ":question wears the gate's glyph in `zettel-workspace-ws-state-icons', as
:permission does."
  ;; Act / Assert
  (should (equal (alist-get :question zettel-workspace-ws-state-icons)
                 (alist-get :permission zettel-workspace-ws-state-icons))))

(ert-deftest zettel-workspace-test-ws-state-icon-clearing ()
  ":clearing has a glyph of its own in `zettel-workspace-ws-state-icons'."
  ;; Act / Assert
  (should (equal (alist-get :clearing zettel-workspace-ws-state-icons) "🧹")))

(ert-deftest zettel-workspace-test-ws-state-icon-awaiting-response ()
  ":awaiting-response has a glyph of its own in `zettel-workspace-ws-state-icons'."
  ;; Act / Assert
  (should (equal (alist-get :awaiting-response zettel-workspace-ws-state-icons) "📡")))

(ert-deftest zettel-workspace-test-ws-state-icon-compacting ()
  ":compacting has a glyph of its own in `zettel-workspace-ws-state-icons'."
  ;; Act / Assert
  (should (equal (alist-get :compacting zettel-workspace-ws-state-icons) "🗜")))

(ert-deftest zettel-workspace-test-ws-state-icon-turn-died ()
  ":turn-died has a glyph in `zettel-workspace-ws-state-icons'."
  (should (equal (alist-get :turn-died zettel-workspace-ws-state-icons) "❌")))

(ert-deftest zettel-workspace-test-ws-state-icon-no-async-merging ()
  "An async merge is no status, so `zettel-workspace-ws-state-icons' has no glyph
for it."
  ;; Act / Assert
  (should-not (assq :async-merging zettel-workspace-ws-state-icons)))

(ert-deftest zettel-workspace-test-ws-state-icon-turn-failed ()
  ":turn-failed has a glyph of its own in `zettel-workspace-ws-state-icons'."
  ;; Act / Assert
  (should (equal (alist-get :turn-failed zettel-workspace-ws-state-icons) "⚠")))

(ert-deftest zettel-workspace-test-ws-severed-takes-a-glyph-of-its-own ()
  "`:severed\=' gets its OWN glyph, never a sleep one.
Color and glyph are the only two things a tab carries, so a nap glyph on
a broken substrate would read as something deliberate."
  ;; Act / Assert
  (let ((severed (alist-get :severed zettel-workspace-ws-state-icons)))
    (should (stringp severed))
    (should-not (equal severed "💤"))))

(ert-deftest zettel-workspace-test-ws-state-icons-draw-no-hibernated-state ()
  "No tab state is hibernated: a parked workspace draws as the idle
session it stands in for (the one park)."
  ;; Act / Assert
  (should-not (assq :hibernated zettel-workspace-ws-state-icons))
  (should-not (rassoc "💤" zettel-workspace-ws-state-icons)))

;;;; ---- Tests: log-scoped current-workspace resolution ----

(ert-deftest zettel-workspace-test-ws-current-log-name-rejects-persp-placeholder ()
  "Outside any workspace the current perspective owns no log sink."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "none")))
      (should-not (zettel-workspace--ws-current-log-name)))))

(ert-deftest zettel-workspace-test-ws-current-log-name-returns-registered-workspace ()
  "Inside a registered workspace the current name is returned unchanged."
  (zettel-workspace-test--with-clean-state
    (let ((project (make-temp-file "zettel-workspace-current-log-name-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "live-ws" :project-dir project)
            (cl-letf (((symbol-function '+workspace-current-name)
                       (lambda () "live-ws")))
              (should (equal (zettel-workspace--ws-current-log-name) "live-ws"))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-ws-current-log-name-leaves-behavioral-name-untouched ()
  "The unscreened persp identity boundary still reports the placeholder.
The 130 behavioral callers that switch, compare, and resolve directories
must keep seeing what persp-mode actually says."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "none")))
      (should (equal (zettel-workspace--ws-current-name) "none")))))

;;;; ---- Tests: the unfinished-merge teardown guard ----
;;
;; The ONE merge responsibility Emacs still carries.  Killing a workspace
;; mid-merge kills the session the daemon's merge lease drives conflict
;; resolution through, so the primitive refuses before it touches anything.

(ert-deftest zettel-workspace-test-merge-unfinished-p-nil-when-merged ()
  "`:merged' is terminal, so the workspace is free to be torn down."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :pushed-render-state :merged)
    (should-not (zettel-workspace--ws-merge-unfinished-p "ws"))))

(ert-deftest zettel-workspace-test-merge-unfinished-p-nil-when-merge-failed ()
  "`:merge-failed' is terminal too: the daemon reached a verdict."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :pushed-render-state :merge-failed)
    (should-not (zettel-workspace--ws-merge-unfinished-p "ws"))))

(ert-deftest zettel-workspace-test-merge-unfinished-p-nil-for-non-merge-state ()
  "An ordinary render state is not a merge at all."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :pushed-render-state :thinking)
    (should-not (zettel-workspace--ws-merge-unfinished-p "ws"))))

(ert-deftest zettel-workspace-test-merge-unfinished-p-nil-when-nothing-pushed ()
  "A workspace with no pushed state has no merge to be unfinished."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :project-dir "/tmp/ws")
    (should-not (zettel-workspace--ws-merge-unfinished-p "ws"))))

(ert-deftest zettel-workspace-test-teardown-guard-passes-on-terminal-merge ()
  "The assertion returns quietly once the merge has a verdict."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :pushed-render-state :merged)
    (should-not (zettel-workspace--assert-mergeable-teardown "ws"))))

;;;; ---- ws-log-name screens a caller-supplied name ----

(ert-deftest zettel-workspace-test-workspace-ws-log-name-demotes-a-persp-placeholder ()
  "A persp-mode placeholder name resolves to the global sink.
\"main\" and \"none\" are real perspectives that are not Zettel
workspaces, so they own no `:project-dir' and no durable log sink."
  (zettel-workspace-test--with-clean-state
    ;; Arrange / Act
    (let ((resolved (zettel-workspace--ws-log-name "main")))
      ;; Assert
      (should (null resolved)))))

(ert-deftest zettel-workspace-test-workspace-ws-log-name-keeps-a-registered-workspace ()
  "A workspace that owns a sink is returned unchanged.
The screen must only demote names that could not be routed at all."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-log-name-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws1" :project-dir project)
            ;; Act
            (let ((resolved (zettel-workspace--ws-log-name "ws1")))
              ;; Assert
              (should (equal resolved "ws1"))))
        (delete-directory project t)))))


;;;; ---- The ref id is the identity ---------------------------------------

(ert-deftest zettel-workspace-test-ws-by-ref-id-finds-the-workspace ()
  "A workspace is found by the daemon-minted id it echoes."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :ref '(:id "ws-1" :dir "/w/1"))
    ;; Act / Assert
    (should (equal (zettel-workspace--ws-by-ref-id "ws-1") "alpha"))))

(ert-deftest zettel-workspace-test-ws-by-ref-id-answers-nil-for-an-unknown-id ()
  "An id no workspace carries resolves to nothing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :ref '(:id "ws-1" :dir "/w/1"))
    ;; Act / Assert
    (should (null (zettel-workspace--ws-by-ref-id "ws-2")))))

(ert-deftest zettel-workspace-test-ws-by-ref-id-ignores-a-tombstone ()
  "A tombstone has no tab, so answering with one would resurrect it."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :ref '(:id "ws-1" :dir "/w/1"))
    (zettel-workspace--ws-put "alpha" :killed-at (current-time))
    ;; Act / Assert
    (should (null (zettel-workspace--ws-by-ref-id "ws-1")))))

(ert-deftest zettel-workspace-test-ws-ref-id-table-maps-each-live-id-to-its-name ()
  "Every live workspace with a ref id answers by its id."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :ref '(:id "ws-1" :dir "/w/1"))
    (zettel-workspace--ws-put "beta" :ref '(:id "ws-2" :dir "/w/2"))
    ;; Act
    (let ((table (zettel-workspace--ws-ref-id-table)))
      ;; Assert
      (should (equal (list (gethash "ws-1" table) (gethash "ws-2" table)
                           (hash-table-count table))
                     '("alpha" "beta" 2))))))

(ert-deftest zettel-workspace-test-ws-ref-id-table-leaves-out-a-tombstone ()
  "A tombstone has no tab, as `zettel-workspace--ws-by-ref-id' answers."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :ref '(:id "ws-1" :dir "/w/1"))
    (zettel-workspace--ws-put "alpha" :killed-at (current-time))
    ;; Act / Assert
    (should (zerop (hash-table-count (zettel-workspace--ws-ref-id-table))))))

(ert-deftest zettel-workspace-test-ws-ref-id-table-leaves-out-a-workspace-with-no-ref ()
  "A workspace with no ref id answers to no id, nil included."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :project-dir "/tmp")
    ;; Act / Assert
    (should (zerop (hash-table-count (zettel-workspace--ws-ref-id-table))))))

(ert-deftest zettel-workspace-test-ws-live-ref-id ()
  "A live entry answers its ref id; a tombstone and an entry with no ref none."
  (dolist (case '(((:ref (:id "ws-1")) . "ws-1")
                  ((:ref (:id "ws-1") :killed-at (0 0)) . nil)
                  ((:project-dir "/tmp") . nil)))
    ;; Act / Assert
    (should (equal (zettel-workspace--ws-live-ref-id (car case)) (cdr case)))))

(ert-deftest zettel-workspace-test-ws-ref-id-table-answers-a-shared-id-as-the-lookup-does ()
  "Two live workspaces carrying one id answer as `zettel-workspace--ws-by-ref-id'."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :ref '(:id "ws-1" :dir "/w/1"))
    (zettel-workspace--ws-put "beta" :ref '(:id "ws-1" :dir "/w/2"))
    ;; Act / Assert
    (should (equal (gethash "ws-1" (zettel-workspace--ws-ref-id-table))
                   (zettel-workspace--ws-by-ref-id "ws-1")))))

(ert-deftest zettel-workspace-test-ws-by-ref-id-does-not-match-on-the-dir ()
  "The dir is display, never a key: paths have many spellings."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :ref '(:id "ws-1" :dir "/w/1"))
    ;; Act / Assert
    (should (null (zettel-workspace--ws-by-ref-id "/w/1")))))

;;;; ---- Render status is the roster's arm --------------------------------

(ert-deftest zettel-workspace-test-ws-render-status-answers-a-merge-failed-arm ()
  "The status renderers read is the roster row's status arm, verbatim."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :project-dir "/w/1")
    (cl-letf (((symbol-function 'zettel-workspace-status-tab-state)
               (lambda (_ws) :merge-failed)))
      ;; Act / Assert
      (should (eq (zettel-workspace--ws-render-status "alpha") :merge-failed)))))

(ert-deftest zettel-workspace-test-ws-render-status-is-nil-before-the-first-push ()
  "A workspace the roster has not spoken about draws no colour."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :project-dir "/w/1")
    (cl-letf (((symbol-function 'zettel-workspace-status-tab-state) (lambda (_ws) nil)))
      ;; Act / Assert
      (should (null (zettel-workspace--ws-render-status "alpha"))))))

(ert-deftest zettel-workspace-test-ws-render-status-is-nil-for-a-tombstone ()
  "A workspace closed locally has no state to draw."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "alpha" :project-dir "/w/1")
    (zettel-workspace--ws-put "alpha" :killed-at (current-time))
    (cl-letf (((symbol-function 'zettel-workspace-status-tab-state) (lambda (_ws) :ready)))
      ;; Act / Assert
      (should (null (zettel-workspace--ws-render-status "alpha"))))))

(ert-deftest zettel-workspace-test-ws-render-status-refuses-an-unknown-workspace ()
  "An unregistered name is a caller bug, not a default state."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    ;; Act / Assert
    (should-error (zettel-workspace--ws-render-status "never-registered")
                  :type 'user-error)))

;;;; ---- The tab bar follows the roster -----------------------------------

(ert-deftest zettel-workspace-test-ws-tabline-names-follow-the-roster-order ()
  "Tab order is the roster's walk order strictly."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-roster-drawn-tab-order)
               (lambda () '("two" "one")))
              ((symbol-function 'zettel-workspace--ws-list-names)
               (lambda () '("one" "two"))))
      ;; Act / Assert
      (should (equal (zettel-workspace--ws-tabline-names) '("two" "one"))))))

(ert-deftest zettel-workspace-test-ws-tabline-names-drop-a-name-with-no-perspective ()
  "The tab bar can only render tabs that exist."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-roster-drawn-tab-order)
               (lambda () '("one" "ghost")))
              ((symbol-function 'zettel-workspace--ws-list-names)
               (lambda () '("one"))))
      ;; Act / Assert
      (should (equal (zettel-workspace--ws-tabline-names) '("one"))))))

(ert-deftest zettel-workspace-test-ws-tabline-names-fall-back-before-the-first-push ()
  "Before the roster speaks, the workspaces Emacs knows are drawn as they are."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-roster-drawn-tab-order) (lambda () nil))
              ((symbol-function 'zettel-workspace--ws-list-names)
               (lambda () '("one" "two"))))
      ;; Act / Assert
      (should (equal (zettel-workspace--ws-tabline-names) '("one" "two"))))))

(ert-deftest zettel-workspace-test-ws-tabline-names-draw-nothing-while-the-startup-holds-every-tab ()
  "Once a roster has arrived its empty order is the bar's: workspaces the
startup pre-created but has not opened are not drawn."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-roster-view '(:repository nil)))
      (cl-letf (((symbol-function 'zettel-workspace-roster-drawn-tab-order) (lambda () nil))
                ((symbol-function 'zettel-workspace--ws-list-names)
                 (lambda () '("one" "two"))))
        ;; Act / Assert
        (should (null (zettel-workspace--ws-tabline-names)))))))

;;;; ---- The merge teardown guard -----------------------------------------

(ert-deftest zettel-workspace-test-ws-merge-unfinished-p-is-true-while-merging ()
  "A merge with no verdict yet is unfinished."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-status-tab-state) (lambda (_ws) :merging)))
      ;; Act / Assert
      (should (zettel-workspace--ws-merge-unfinished-p "alpha")))))

(ert-deftest zettel-workspace-test-ws-merge-unfinished-p-is-false-once-merged ()
  "A settled merge is finished and the workspace is free to tear down."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-status-tab-state) (lambda (_ws) :merged)))
      ;; Act / Assert
      (should-not (zettel-workspace--ws-merge-unfinished-p "alpha")))))

(ert-deftest zettel-workspace-test-ws-teardown-guard-refuses-a-queued-merge ()
  "Tearing down a workspace whose merge is queued loses the merge."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-status-tab-state) (lambda (_ws) :merge-queued)))
      ;; Act / Assert
      (should-error (zettel-workspace--assert-mergeable-teardown "alpha")
                    :type 'user-error))))

(ert-deftest zettel-workspace-test-ws-teardown-guard-refuses-a-running-merge ()
  "Tearing a merging workspace down kills the session the merge is driving."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-status-tab-state) (lambda (_ws) :merging)))
      ;; Act / Assert
      (should-error (zettel-workspace--assert-mergeable-teardown "alpha")
                    :type 'user-error))))

(ert-deftest zettel-workspace-test-ws-teardown-guard-allows-a-settled-workspace ()
  "A workspace with no merge in flight tears down normally."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-status-tab-state) (lambda (_ws) :ready)))
      ;; Act / Assert
      (should (null (zettel-workspace--assert-mergeable-teardown "alpha"))))))



;;;; ---- Tests: the one teardown order -- land first, then kill ----

(defvar zettel-workspace-test-ws--events nil
  "Boundary calls a teardown test observed, most recent first.")

(defvar zettel-workspace-test-ws--current nil
  "The perspective a teardown test's fake frame is standing on.")

(defvar zettel-workspace-test-ws--departure nil
  "The landing the roster names for the departing workspace in a teardown test.")

(defmacro zettel-workspace-test-ws--with-teardown (current names &rest body)
  "Run BODY on a faked persp-mode: standing on CURRENT with NAMES live.
NAMES serves as both the Zettel workspace list and the full persp
list.  `zettel-workspace--ws-switch' and `zettel-workspace--ws-persp-kill' are
mocked
and recorded, in call order, into `zettel-workspace-test-ws--events'; the kill
records which perspective was current when it ran."
  (declare (indent 2))
  (let ((names-var (make-symbol "names")))
    `(let ((,names-var ,names)
           (zettel-workspace-test-ws--events nil)
           (zettel-workspace-test-ws--current ,current))
       (cl-letf (((symbol-function 'zettel-workspace--ws-system-available-p) (lambda () t))
                 ;; THE LANDING is the one `zettel-workspace-test-ws--departure'
                 ;; names, as the roster states it for the departing workspace.
                 ((symbol-function 'zettel-workspace-roster-departure-landing)
                  (lambda (_ws) zettel-workspace-test-ws--departure))
                 ((symbol-function 'zettel-workspace--ws-current-name)
                  (lambda () zettel-workspace-test-ws--current))
                 ((symbol-function 'zettel-workspace--ws-all-names) (lambda () ,names-var))
                 ((symbol-function 'zettel-workspace--ws-list-names) (lambda () ,names-var))
                 ((symbol-function 'zettel-workspace--ws-persp-exists-p)
                  (lambda (ws) (and (member ws ,names-var) t)))
                 ((symbol-function 'zettel-workspace--ws-switch)
                  (lambda (ws &rest _)
                    (push (list :switch ws) zettel-workspace-test-ws--events)
                    (setq zettel-workspace-test-ws--current ws)))
                 ((symbol-function 'zettel-workspace--ws-persp-kill)
                  (lambda (ws)
                    (push (list :kill ws :current zettel-workspace-test-ws--current)
                          zettel-workspace-test-ws--events)
                    t)))
         ,@body))))

(defun zettel-workspace-test-ws--recorder ()
  "Return (FN . CELL): FN records rendered log lines into CELL's car.
FN takes the arguments `zettel-workspace--emit-info' and
`zettel-workspace--emit-warn'
take; the lines are kept most recent first."
  (let ((cell (list nil)))
    (cons (zettel-workspace-test--record-into (car cell))
          cell)))

;;; --- The landing target rule

(ert-deftest zettel-workspace-test-teardown-landing-target-prefers-an-zettel-workspace ()
  "A surviving Zettel workspace is chosen over a persp Zettel does not own."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-list-names) (lambda () '("keeper")))
              ((symbol-function 'zettel-workspace--ws-all-names) (lambda () '("foreign" "keeper"))))
      ;; Act / Assert
      (should (equal (zettel-workspace--teardown-landing-target "gone") "keeper")))))

(ert-deftest zettel-workspace-test-teardown-landing-target-falls-back-to-a-real-persp ()
  "With no Zettel workspace left, the first non-built-in persp is chosen."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((persp-nil-name "none"))
      (cl-letf (((symbol-function 'zettel-workspace--ws-main-name) (lambda () "main"))
                ((symbol-function 'zettel-workspace--ws-list-names) (lambda () nil))
                ((symbol-function 'zettel-workspace--ws-all-names)
                 (lambda () '("none" "main" "foreign"))))
        ;; Act / Assert
        (should (equal (zettel-workspace--teardown-landing-target "gone") "foreign"))))))

(ert-deftest zettel-workspace-test-teardown-landing-target-never-names-the-departing-workspace ()
  "The workspace being torn down is never its own landing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-list-names) (lambda () '("gone")))
              ((symbol-function 'zettel-workspace--ws-all-names) (lambda () '("gone"))))
      ;; Act / Assert
      (should-not (zettel-workspace--teardown-landing-target "gone")))))

;;; --- The landing target is the daemon's departure landing

(ert-deftest zettel-workspace-test-teardown-landing-target-is-the-rosters-departure-landing ()
  "Closing the workspace the user stands on lands on the one the roster
names as its departure landing, not the first tab (owner request, 2026-11-24)."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-test-ws--departure "second"))
      (zettel-workspace-test-ws--with-teardown "gone" '("first" "second" "gone")
        ;; Act / Assert
        (should (equal (zettel-workspace--teardown-landing-target "gone") "second"))))))

(ert-deftest zettel-workspace-test-teardown-landing-target-skips-a-departure-landing-with-no-tab ()
  "A departure landing with no live tab here is no landing: the first open
tab is."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-test-ws--departure "closed-earlier"))
      (zettel-workspace-test-ws--with-teardown "gone" '("first" "gone" "third")
        ;; Act / Assert
        (should (equal (zettel-workspace--teardown-landing-target "gone") "first"))))))

(ert-deftest zettel-workspace-test-teardown-landing-target-skips-a-built-in-departure-landing ()
  "A built-in perspective is never a landing, whatever the roster names."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((persp-nil-name "none")
          (zettel-workspace-test-ws--departure "main"))
      (cl-letf (((symbol-function 'zettel-workspace--ws-main-name) (lambda () "main")))
        (zettel-workspace-test-ws--with-teardown "gone" '("main" "first" "second" "gone")
          ;; Act / Assert
          (should (equal (zettel-workspace--teardown-landing-target "gone") "first")))))))

(ert-deftest zettel-workspace-test-teardown-landing-target-falls-back-to-tab-order-without-a-departure-landing ()
  "With no departure landing -- no roster yet, or its selection is another
workspace -- the first open workspace in tab order is the landing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-test-ws--departure nil))
      (zettel-workspace-test-ws--with-teardown "gone" '("first" "second" "gone")
        ;; Act / Assert
        (should (equal (zettel-workspace--teardown-landing-target "gone") "first"))))))

(ert-deftest zettel-workspace-test-teardown-landing-target-records-a-roster-decision-at-info ()
  "Which source chose the landing is recorded at INFO: here, the roster."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-test-ws--departure "second")
          (info (zettel-workspace-test-ws--recorder)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (car info)))
        (zettel-workspace-test-ws--with-teardown "gone" '("first" "second" "gone")
          ;; Act
          (zettel-workspace--teardown-landing-target "gone")
          ;; Assert
          (should (seq-some
                   (lambda (l)
                     (string-match-p
                      "teardown-landing-target: ws=gone target=second source=roster departure=second" l))
                   (cadr info))))))))

(ert-deftest zettel-workspace-test-teardown-landing-target-records-a-tab-order-fallback-at-info ()
  "Which source chose the landing is recorded at INFO: here, the tab order."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-test-ws--departure nil)
          (info (zettel-workspace-test-ws--recorder)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (car info)))
        (zettel-workspace-test-ws--with-teardown "gone" '("first" "gone")
          ;; Act
          (zettel-workspace--teardown-landing-target "gone")
          ;; Assert
          (should (seq-some
                   (lambda (l)
                     (string-match-p
                      "teardown-landing-target: ws=gone target=first source=tab-order" l))
                   (cadr info))))))))

(ert-deftest zettel-workspace-test-teardown-landing-target-records-a-foreign-persp-fallback-at-info ()
  "Which source chose the landing is recorded at INFO: here, a foreign persp."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-test-ws--departure nil)
          (info (zettel-workspace-test-ws--recorder)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (car info))
                ((symbol-function 'zettel-workspace--ws-list-names) (lambda () nil))
                ((symbol-function 'zettel-workspace--ws-all-names) (lambda () '("foreign"))))
        ;; Act
        (zettel-workspace--teardown-landing-target "gone")
        ;; Assert
        (should (seq-some
                 (lambda (l)
                   (string-match-p
                    "teardown-landing-target: ws=gone target=foreign source=foreign-persp" l))
                 (cadr info)))))))

(ert-deftest zettel-workspace-test-land-before-teardown-lands-on-the-departure-landing ()
  "Standing on the departing workspace, the user lands where the roster says."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-test-ws--departure "second"))
      (zettel-workspace-test-ws--with-teardown "gone" '("first" "second" "gone")
        ;; Act
        (should (equal (zettel-workspace--land-before-teardown "gone") "second"))
        ;; Assert
        (should (equal zettel-workspace-test-ws--events '((:switch "second"))))))))

(ert-deftest zettel-workspace-test-land-before-teardown-ignores-the-landing-when-standing-elsewhere ()
  "Closing a workspace the user is NOT on moves nothing, whatever the roster names."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-test-ws--departure "first"))
      (zettel-workspace-test-ws--with-teardown "mine" '("first" "mine" "other")
        ;; Act
        (should-not (zettel-workspace--land-before-teardown "other"))
        ;; Assert
        (should-not zettel-workspace-test-ws--events)))))

;;; --- Landing before the kill

(ert-deftest zettel-workspace-test-land-before-teardown-switches-off-the-departing-workspace ()
  "Standing on the workspace being torn down, the user lands on a survivor."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
      ;; Act
      (should (equal (zettel-workspace--land-before-teardown "gone") "keeper"))
      ;; Assert
      (should (equal zettel-workspace-test-ws--events '((:switch "keeper")))))))

(ert-deftest zettel-workspace-test-land-before-teardown-is-an-automatic-switch ()
  "Leaving a workspace being torn down is Emacs's move, never the user's switch."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
      (let (automatic)
        (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                   (lambda (&rest _) (setq automatic zettel-workspace-host-automatic-switch))))
          ;; Act
          (zettel-workspace--land-before-teardown "gone"))
        ;; Assert
        (should automatic)))))

(ert-deftest zettel-workspace-test-land-before-teardown-skips-a-built-in-perspective ()
  "Doom's startup `main' is not a landing: the user goes to a REAL workspace.
`main' is auto-vivified into the registry by a persp hook, so it can lead
`zettel-workspace--ws-list-names' and be picked ahead of every workspace this
module owns -- and it has no panels, so the frame came up on the
fallback buffer."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((persp-nil-name "none"))
      (cl-letf (((symbol-function 'zettel-workspace--ws-main-name) (lambda () "main")))
        (zettel-workspace-test-ws--with-teardown "gone" '("main" "gone" "keeper")
          ;; Act
          (zettel-workspace--land-before-teardown "gone")
          ;; Assert
          (should (equal zettel-workspace-test-ws--events '((:switch "keeper")))))))))

(ert-deftest zettel-workspace-test-land-before-teardown-warns-when-only-built-ins-survive ()
  "Built-in perspectives alone are NO survivor: there is nowhere to land, and
that is reported rather than taken for a landing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((persp-nil-name "none")
          (warn (zettel-workspace-test-ws--recorder)))
      (cl-letf (((symbol-function 'zettel-workspace--ws-main-name) (lambda () "main"))
                ((symbol-function 'zettel-workspace--emit-warn) (car warn)))
        (zettel-workspace-test-ws--with-teardown "gone" '("none" "main" "gone")
          ;; Act
          (should-not (zettel-workspace--land-before-teardown "gone"))
          ;; Assert
          (should-not zettel-workspace-test-ws--events)
          (should (seq-some (lambda (text)
                              (string-search "NO surviving workspace to land in" text))
                            (cadr warn))))))))

(ert-deftest zettel-workspace-test-land-before-teardown-does-not-count-a-built-in-as-standing-somewhere ()
  "Standing in `main' is standing in no workspace: the landing is still owed."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((persp-nil-name "none"))
      (cl-letf (((symbol-function 'zettel-workspace--ws-main-name) (lambda () "main")))
        (zettel-workspace-test-ws--with-teardown "main" '("main" "gone" "keeper")
          ;; Act
          (zettel-workspace--land-before-teardown "gone")
          ;; Assert
          (should (equal zettel-workspace-test-ws--events '((:switch "keeper")))))))))

(ert-deftest zettel-workspace-test-land-before-teardown-arms-nothing-on-the-landing ()
  "The landing workspace is reached by the plain user switch and is NOT armed.
Arrival re-shows panels by default; arming would force them open over an
explicit close, and tearing one workspace down must change nothing about
another."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
      ;; Act
      (zettel-workspace--land-before-teardown "gone")
      ;; Assert
      (should-not (zettel-workspace--ws-get "keeper" :pending-show-panels)))))

(ert-deftest zettel-workspace-test-land-before-teardown-leaves-a-live-persp-alone ()
  "A teardown of some OTHER workspace does not move the user off theirs."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-ws--with-teardown "mine" '("mine" "other")
      ;; Act
      (should-not (zettel-workspace--land-before-teardown "other"))
      ;; Assert
      (should-not zettel-workspace-test-ws--events))))

(ert-deftest zettel-workspace-test-land-before-teardown-switches-off-a-vanished-persp ()
  "A current perspective no longer in the tab bar is landed off as well."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-ws--with-teardown "stale" '("gone" "keeper")
      ;; Act
      (zettel-workspace--land-before-teardown "gone")
      ;; Assert
      (should (equal zettel-workspace-test-ws--events '((:switch "keeper")))))))

(ert-deftest zettel-workspace-test-land-before-teardown-warns-when-nothing-survives ()
  "With no surviving workspace the absence of a landing is surfaced, not hidden."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((warn (zettel-workspace-test-ws--recorder)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (car warn)))
        (zettel-workspace-test-ws--with-teardown "gone" '("gone")
          ;; Act
          (should-not (zettel-workspace--land-before-teardown "gone"))
          ;; Assert
          (should (seq-some (lambda (l) (string-match-p "NO surviving workspace" l))
                            (cadr warn))))))))

(ert-deftest zettel-workspace-test-land-before-teardown-signals-a-failed-switch ()
  "A switch that signals propagates: a landing that did not happen must not
read as one that did, and the caller must not go on to kill the workspace
the user still stands on."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
      (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (&rest _) (error "persp gone"))))
        ;; Act / Assert
        (should-error (zettel-workspace--land-before-teardown "gone"))))))

(ert-deftest zettel-workspace-test-land-before-teardown-is-a-noop-without-persp-mode ()
  "With no workspace system there is no perspective to land in."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
      (cl-letf (((symbol-function 'zettel-workspace--ws-system-available-p) (lambda () nil)))
        ;; Act
        (should-not (zettel-workspace--land-before-teardown "gone"))
        ;; Assert
        (should-not zettel-workspace-test-ws--events)))))

(ert-deftest zettel-workspace-test-land-before-teardown-records-the-target-at-info ()
  "Where a teardown lands the user is recorded at INFO, visible by default."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((info (zettel-workspace-test-ws--recorder)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (car info)))
        (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
          ;; Act
          (zettel-workspace--land-before-teardown "gone")
          ;; Assert
          (should (seq-some
                   (lambda (l)
                     (string-match-p
                      "elisp\\.workspace\\.teardown-landing: ws=gone decision=land current=gone target=keeper"
                      l))
                   (cadr info))))))))

(ert-deftest zettel-workspace-test-land-before-teardown-records-a-landing-not-owed-at-info ()
  "A teardown that owes no landing says so at INFO rather than staying silent."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((info (zettel-workspace-test-ws--recorder)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (car info)))
        (zettel-workspace-test-ws--with-teardown "mine" '("mine" "other")
          ;; Act
          (zettel-workspace--land-before-teardown "other")
          ;; Assert
          (should (seq-some
                   (lambda (l)
                     (string-match-p "teardown-landing: ws=other decision=not-owed current=mine" l))
                   (cadr info))))))))

;;; --- Refusals

(ert-deftest zettel-workspace-test-ws-persp-kill-refusal-allows-an-ordinary-workspace ()
  "A perspective neither protected nor shown in another frame may be killed."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace--protected-p) (lambda (_ws) nil))
              ((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
              ((symbol-function 'persp-frames-with-persp)
               (lambda (&optional _persp) (list (selected-frame)))))
      ;; Act / Assert
      (should-not (zettel-workspace--ws-persp-kill-refusal "gone")))))

;;; --- Land, then kill

(ert-deftest zettel-workspace-test-land-then-kill-lands-before-it-kills-the-current-workspace ()
  "Tearing down the CURRENT workspace switches to the landing, THEN kills."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
      ;; Act
      (zettel-workspace--ws-land-then-kill "gone")
      ;; Assert
      (should (equal (mapcar #'car (reverse zettel-workspace-test-ws--events))
                     '(:switch :kill))))))

(ert-deftest zettel-workspace-test-land-then-kill-kills-a-workspace-that-is-no-longer-current ()
  "By the time the kill runs the landing workspace is current, so persp-mode
never drops the frame into its nil perspective and Doom never lays a
fallback buffer into the landing workspace's window."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
      ;; Act
      (zettel-workspace--ws-land-then-kill "gone")
      ;; Assert
      (should (equal (car zettel-workspace-test-ws--events)
                     '(:kill "gone" :current "keeper"))))))

(ert-deftest zettel-workspace-test-land-then-kill-displays-no-fallback-buffer ()
  "No fallback buffer is ever put on screen by a teardown."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let (fallback-asked switched-to)
      (cl-letf (((symbol-function 'doom-fallback-buffer)
                 (lambda () (setq fallback-asked t) (get-buffer-create " *test-fallback*")))
                ((symbol-function 'switch-to-buffer)
                 (lambda (buf &rest _) (setq switched-to buf))))
        (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
          ;; Act
          (zettel-workspace--ws-land-then-kill "gone")
          ;; Assert
          (should-not fallback-asked)
          (should-not switched-to))))))

(ert-deftest zettel-workspace-test-land-then-kill-never-touches-the-landing-panel-window ()
  "The landing workspace's panel window survives the real persp kill, still
showing its panel, even when persp-mode drifted that panel into the dying
persp; the dying workspace's own window is the one retired."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((real-persp-kill (symbol-function 'zettel-workspace--ws-persp-kill))
          (keeper-panel (generate-new-buffer "*agent-panel-input-keeper*"))
          (gone-file (generate-new-buffer "gone-file")))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (with-current-buffer keeper-panel
              (setq-local zettel-workspace--owning-workspace "keeper"))
            (let ((keeper-win (selected-window))
                  (gone-win (split-window)))
              (set-window-buffer keeper-win keeper-panel)
              (set-window-buffer gone-win gone-file)
              (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
                (cl-letf (((symbol-function 'zettel-workspace--ws-persp-kill) real-persp-kill)
                          ((symbol-function 'persp-kill) (lambda (_ws) t))
                          ((symbol-function 'zettel-workspace--ws-resolve-persp)
                           (lambda (_ws) 'persp))
                          ((symbol-function 'zettel-workspace--ws-buffers)
                           (lambda (_persp) (list keeper-panel gone-file)))
                          ((symbol-function 'zettel-workspace--ws-repaint-sidebar) #'ignore))
                  ;; Act
                  (zettel-workspace--ws-land-then-kill "gone")))
              ;; Assert
              (should (eq (window-buffer keeper-win) keeper-panel))))
        (kill-buffer keeper-panel)
        (kill-buffer gone-file)))))

(ert-deftest zettel-workspace-test-land-then-kill-does-not-switch-for-a-non-current-workspace ()
  "Tearing down a workspace the user is NOT standing on switches nothing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-ws--with-teardown "mine" '("mine" "other")
      ;; Act
      (zettel-workspace--ws-land-then-kill "other")
      ;; Assert
      (should (equal zettel-workspace-test-ws--events '((:kill "other" :current "mine")))))))

(ert-deftest zettel-workspace-test-land-then-kill-skips-a-nonexistent-workspace ()
  "A workspace already gone -- the merge flow's second close -- is not killed,
and the skip is recorded at INFO."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((info (zettel-workspace-test-ws--recorder)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (car info)))
        (zettel-workspace-test-ws--with-teardown "mine" '("mine")
          ;; Act
          (should-not (zettel-workspace--ws-land-then-kill "gone"))
          ;; Assert
          (should-not zettel-workspace-test-ws--events)
          (should (seq-some
                   (lambda (l)
                     (string-match-p
                      "teardown-kill: ws=gone decision=skip reason=not-a-workspace" l))
                   (cadr info))))))))

(ert-deftest zettel-workspace-test-land-then-kill-refuses-a-workspace-visible-in-another-frame ()
  "A perspective shown in another frame is refused -- logged and signalled --
before anything moves."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((info (zettel-workspace-test-ws--recorder))
          (other-frame 'other-frame))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (car info))
                ((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
                ((symbol-function 'persp-frames-with-persp)
                 (lambda (&optional _persp) (list (selected-frame) other-frame))))
        (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
          ;; Act
          (should-error (zettel-workspace--ws-land-then-kill "gone") :type 'user-error)
          ;; Assert
          (should-not zettel-workspace-test-ws--events)
          (should (seq-some
                   (lambda (l)
                     (string-match-p
                      "teardown-refused: ws=gone reason=it is visible in another frame" l))
                   (cadr info))))))))

(ert-deftest zettel-workspace-test-land-then-kill-refuses-the-protected-perspective ()
  "persp-mode's protected nil perspective is refused -- logged and signalled."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((info (zettel-workspace-test-ws--recorder)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (car info))
                ((symbol-function '+workspace--protected-p)
                 (lambda (ws) (equal ws "none"))))
        (zettel-workspace-test-ws--with-teardown "keeper" '("none" "keeper")
          ;; Act
          (should-error (zettel-workspace--ws-land-then-kill "none") :type 'user-error)
          ;; Assert
          (should-not zettel-workspace-test-ws--events)
          (should (seq-some
                   (lambda (l)
                     (string-match-p
                      "teardown-refused: ws=none reason=it is persp-mode's protected nil perspective"
                      l))
                   (cadr info))))))))

(ert-deftest zettel-workspace-test-land-then-kill-still-kills-when-nothing-survives ()
  "With nowhere to land, the absence is recorded at WARN and the kill still
runs, leaving the frame as persp-mode arranges it."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((warn (zettel-workspace-test-ws--recorder)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (car warn)))
        (zettel-workspace-test-ws--with-teardown "gone" '("gone")
          ;; Act
          (zettel-workspace--ws-land-then-kill "gone")
          ;; Assert
          (should (equal zettel-workspace-test-ws--events '((:kill "gone" :current "gone"))))
          (should (seq-some (lambda (l) (string-match-p "NO surviving workspace" l))
                            (cadr warn))))))))

(ert-deftest zettel-workspace-test-land-then-kill-does-not-kill-after-a-failed-landing ()
  "A landing that signals aborts the kill: the user still stands on the
workspace, and killing it now is exactly the hazard the order exists for."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-ws--with-teardown "gone" '("gone" "keeper")
      (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (&rest _) (error "persp gone"))))
        ;; Act
        (should-error (zettel-workspace--ws-land-then-kill "gone"))
        ;; Assert
        (should-not zettel-workspace-test-ws--events)))))

(ert-deftest zettel-workspace-test-land-then-kill-records-the-kill-at-info ()
  "The kill is recorded at INFO, visible by default."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((info (zettel-workspace-test-ws--recorder)))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (car info)))
        (zettel-workspace-test-ws--with-teardown "mine" '("mine" "other")
          ;; Act
          (zettel-workspace--ws-land-then-kill "other")
          ;; Assert
          (should (seq-some
                   (lambda (l)
                     (string-match-p "teardown-kill: ws=other decision=kill current=mine" l))
                   (cadr info))))))))

;;; --- kill-one-workspace goes through the one order

(ert-deftest zettel-workspace-test-kill-one-workspace-tears-the-persp-down-through-land-then-kill ()
  "Tearing a workspace down ends in the one teardown order."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :project-dir "/tmp/ws")
    (let (torn-down)
      (cl-letf (((symbol-function 'zettel-workspace--state-save) #'ignore)
                ((symbol-function 'zettel-workspace--kill-workspace-buffers) #'ignore)
                ((symbol-function 'zettel-workspace--ws-repaint-sidebar) #'ignore)
                ((symbol-function 'zettel-workspace--ws-land-then-kill)
                 (lambda (ws) (setq torn-down ws))))
        ;; Act
        (zettel-workspace--kill-one-workspace "ws")
        ;; Assert
        (should (equal torn-down "ws"))))))

(ert-deftest zettel-workspace-test-kill-one-workspace-forgets-the-open-before-the-frontend-kill ()
  "Tearing a workspace down forgets its open before any step can drop its page."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :project-dir "/tmp/ws")
    (let (events)
      (cl-letf (((symbol-function 'zettel-workspace--state-save) #'ignore)
                ((symbol-function 'zettel-workspace--kill-workspace-buffers) #'ignore)
                ((symbol-function 'zettel-workspace--ws-repaint-sidebar) #'ignore)
                ((symbol-function 'zettel-workspace--ws-land-then-kill) #'ignore)
                ((symbol-function 'zettel-workspace-open-tabs-forget)
                 (lambda (ws) (push (list :forget ws) events)))
                ((symbol-function 'zettel-workspace--ws-frontend)
                 (lambda (_ws)
                   (zettel-workspace-frontend-create
                    :name 'stub
                    :kill-fn (lambda (ws) (push (list :kill ws) events))))))
        ;; Act
        (zettel-workspace--kill-one-workspace "ws")
        ;; Assert
        (should (equal (reverse events) '((:forget "ws") (:kill "ws"))))))))

(ert-deftest zettel-workspace-test-kill-one-workspace-of-the-current-lands-on-the-departure-landing ()
  "An EXPLICIT close, kill or nuke tears the tab down through
`zettel-workspace--kill-one-workspace', and closing the workspace the user
stands
on lands them on the roster's departure landing, not the first tab."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :project-dir "/tmp/ws")
    (let ((zettel-workspace-test-ws--departure "second"))
      (zettel-workspace-test-ws--with-teardown "ws" '("first" "second" "ws")
        (cl-letf (((symbol-function 'zettel-workspace--state-save) #'ignore)
                  ((symbol-function 'zettel-workspace--kill-workspace-buffers) #'ignore)
                  ((symbol-function 'zettel-workspace--ws-repaint-sidebar) #'ignore)
                  ((symbol-function 'zettel-workspace--ws-persp-kill-refusal) #'ignore))
          ;; Act
          (zettel-workspace--kill-one-workspace "ws")
          ;; Assert
          (should (equal (car (last zettel-workspace-test-ws--events)) '(:switch "second"))))))))

(ert-deftest zettel-workspace-test-kill-one-workspace-declares-the-departure ()
  "A teardown under way is what explains its own workspace's missing sink."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal)))
      (zettel-workspace--ws-put "ws" :project-dir "/tmp/ws")
      (cl-letf (((symbol-function 'zettel-workspace--state-save) #'ignore)
                ((symbol-function 'zettel-workspace--kill-workspace-buffers) #'ignore)
                ((symbol-function 'zettel-workspace--ws-repaint-sidebar) #'ignore)
                ((symbol-function 'zettel-workspace--ws-land-then-kill) #'ignore))
        ;; Act
        (zettel-workspace--kill-one-workspace "ws")
        ;; Assert
        (should (zettel-workspace--log-workspace-departing-p "ws"))))))

(ert-deftest zettel-workspace-test-a-refused-teardown-declares-no-departure ()
  "A teardown refused before it began leaves the workspace standing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal)))
      (zettel-workspace--ws-put "ws" :project-dir "/tmp/ws")
      (cl-letf (((symbol-function 'zettel-workspace--assert-mergeable-teardown)
                 (lambda (_ws) (error "merge not finished"))))
        ;; Act
        (should-error (zettel-workspace--kill-one-workspace "ws"))
        ;; Assert
        (should-not (zettel-workspace--log-workspace-departing-p "ws"))))))

(ert-deftest zettel-workspace-test-kill-one-workspace-refuses-an-unkillable-persp-before-teardown ()
  "A perspective the kill would refuse is refused BEFORE any teardown step,
so no half-torn-down workspace is left behind its surviving tab."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :project-dir "/tmp/ws")
    (let (saved)
      (cl-letf (((symbol-function 'zettel-workspace--ws-persp-kill-refusal)
                 (lambda (_ws) "it is visible in another frame"))
                ((symbol-function 'zettel-workspace--state-save)
                 (lambda (_ws) (setq saved t))))
        ;; Act
        (should-error (zettel-workspace--kill-one-workspace "ws") :type 'user-error)
        ;; Assert
        (should-not saved)))))

(ert-deftest zettel-workspace-test-kill-one-workspace-survives-a-failing-land-then-kill ()
  "A land-then-kill that signals is warned about and never aborts the teardown."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :project-dir "/tmp/ws")
    (let (warned repainted)
      (cl-letf (((symbol-function 'zettel-workspace--state-save) #'ignore)
                ((symbol-function 'zettel-workspace--kill-workspace-buffers) #'ignore)
                ((symbol-function 'zettel-workspace--ws-repaint-sidebar)
                 (lambda (&rest _) (setq repainted t)))
                ((symbol-function 'zettel-workspace--ws-land-then-kill)
                 (lambda (_ws) (error "no frame")))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        ;; Act
        (zettel-workspace--kill-one-workspace "ws")
        ;; Assert — the failure is surfaced and the teardown still finishes.
        (should (seq-find (lambda (l) (string-match-p "land-then-kill error" l))
                          warned))
        (should repainted)))))

;;; --- No Zettel source calls Doom's kill

;;;; ---- Tests: a persp built-in may never claim a workspace directory ----

(ert-deftest zettel-workspace-test-ws-put-refuses-project-dir-on-pseudo-perspective ()
  "\"main\" and \"none\" are persp-mode's own; the write never commits.
Measured 2026-08-11: the live registry held `main' -> a real worktree, which
made the perspective log-routable and gave it that workspace's durable sink."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((+workspaces-main "main"))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore))
        ;; Act
        (zettel-workspace--ws-put "main" :project-dir "/tmp/some-real-worktree")
        ;; Assert
        (should-not (zettel-workspace--ws-get "main" :project-dir))))))

(ert-deftest zettel-workspace-test-ws-put-refusal-is-announced ()
  "The refusal is loud: a producer bug must not be silently absorbed."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((+workspaces-main "main")
          (log-calls nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws site &rest values)
                   (push (list ws (zettel-workspace-log-site-render site values) values)
                         log-calls))))
        ;; Act
        (zettel-workspace--ws-put "main" :project-dir "/tmp/some-real-worktree"))
      ;; Assert
      (should (= 1 (length log-calls)))
      (should (string-match-p "REFUSED :project-dir" (nth 1 (car log-calls)))))))

(ert-deftest zettel-workspace-test-ws-put-allows-non-project-dir-keys-on-pseudo ()
  "Only `:project-dir' is refused; a pseudo entry is otherwise untouched."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((+workspaces-main "main"))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore))
        ;; Act
        (zettel-workspace--ws-put "main" :priority "p1")
        ;; Assert
        (should (equal "p1" (zettel-workspace--ws-get "main" :priority)))))))

(ert-deftest zettel-workspace-test-ws-put-still-writes-project-dir-for-a-real-workspace ()
  "The refusal is scoped to the pseudo names and nothing else."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((+workspaces-main "main"))
      ;; Act
      (zettel-workspace--ws-put "real-ws" :project-dir "/tmp/real-ws")
      ;; Assert
      (should (equal "/tmp/real-ws" (zettel-workspace--ws-get "real-ws" :project-dir))))))

(ert-deftest zettel-workspace-test-ws-forget-log-target-tolerates-a-deleted-worktree ()
  "A workspace whose worktree is gone must not make the teardown signal.
`zettel-workspace--ws-del' runs this, and a diagnostic sink may never abort a
teardown — so the sweep matches on the registered directory rather than
resolving an identity that would raise."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (zettel-workspace--ws-put "gone-ws" :project-dir "/no/such/worktree/at/all")
      ;; Act / Assert
      (cl-letf (((symbol-function 'zettel-workspace--emit-log) (lambda (&rest _) nil)))
        (should-not (zettel-workspace--ws-forget-emacs-log-target "gone-ws" "probe"))))))

(ert-deftest zettel-workspace-test-ws-forget-log-target-drops-every-name-for-the-dir ()
  "One directory's target is forgotten once, however many names reached it."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-forget-shared-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "shared-a" :project-dir project)
            (puthash "shared-b" (gethash "shared-a" zettel-workspace--workspaces)
                     zettel-workspace--workspaces)
            (zettel-workspace--workspace-emacs-log-target "shared-a")
            ;; Act
            (cl-letf (((symbol-function 'zettel-workspace--emit-log) (lambda (&rest _) nil)))
              (zettel-workspace--ws-forget-emacs-log-target "shared-b" "probe"))
            ;; Assert — forgetting through EITHER name clears the one entry.
            (should (= 0 (hash-table-count zettel-workspace--workspace-log-targets))))
        (delete-directory project t)))))

;;;; ---- R-LOGFORGET: the teardown forgets its sink LAST ----
;;
;; `zettel-workspace--ws-del' used to forget WS's owned log target FIRST, then go
;; on logging the teardown it was in the middle of: the `ws-del-hook'
;; records, every runtime-key clear, and the closing `ws-del:' line.  The
;; first of those minted a FRESH durable target and re-pointed the canonical
;; `<ws>/.claude/emacs/emacs.log' symlink at it, so the path every reader
;; follows no longer reached one line of that workspace's history.  The
;; forget is now the last act of the teardown.

(ert-deftest zettel-workspace-test-ws-del-leaves-the-canonical-link-on-the-old-target ()
  "After a teardown the canonical link still names the pre-teardown target."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-del-link-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
           (zettel-workspace-log-to-file t))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "del-link-ws" :project-dir project)
            (let ((target (zettel-workspace--workspace-emacs-log-target "del-link-ws")))
              ;; Act
              (zettel-workspace--ws-del "del-link-ws")
              ;; Assert
              (should (equal target
                             (file-symlink-p
                              (zettel-workspace--workspace-emacs-log-path project))))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-ws-del-writes-its-own-record-into-the-old-target ()
  "The teardown's own closing record lands in the pre-teardown target."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-del-record-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
           (zettel-workspace-log-to-file t))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "del-record-ws" :project-dir project)
            (let ((target (zettel-workspace--workspace-emacs-log-target "del-record-ws")))
              ;; Act
              (zettel-workspace--ws-del "del-record-ws")
              ;; Assert
              (should (string-match-p
                       "ws-del: ws=del-record-ws"
                       (with-temp-buffer
                         (insert-file-contents target)
                         (buffer-string))))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-a-record-after-ws-del-rejoins-the-standing-target ()
  "Ownership is released and re-resolved, and re-resolving REJOINS the file.
The assertion inverted on 2026-09-11 because the contract it tests did.
This test used to require a fresh target after a teardown; the
standing-target rule says a runtime APPENDS to the target the canonical
link names, precisely so a workspace\='s history is not split into a new
file every time ownership is re-resolved.  What the teardown must still do
-- drop the registry entry so the sink is resolved again rather than served
from memory -- is what this now pins, plus the rejoin that follows it."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-del-fresh-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
           (zettel-workspace-log-to-file t))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "del-fresh-ws" :project-dir project)
            (let ((target (zettel-workspace--workspace-emacs-log-target "del-fresh-ws")))
              (zettel-workspace--ws-del "del-fresh-ws")
              (should-not (zettel-workspace--workspace-log-target-entry "del-fresh-ws"))
              (zettel-workspace--ws-put "del-fresh-ws" :project-dir project)
              ;; Act
              (let ((next (zettel-workspace--workspace-emacs-log-target "del-fresh-ws")))
                ;; Assert
                (should (equal target next)))))
        (delete-directory project t)))))

;;;; ---- The minibuffer hold (zettel-workspace--when-minibuffer-free) ----

(defmacro zettel-workspace-test-ws--with-hold (active &rest body)
  "Run BODY with an empty hold and a minibuffer ACTIVE or not.
ACTIVE is an expression re-read on every ask, so BODY may close the
minibuffer by setting a variable it names.  Every `zettel-workspace--info' and
`zettel-workspace--error' record is pushed onto `infos' and `errors' as its
formatted line, and every `run-at-time' onto `timers' as its function."
  (declare (indent 1))
  `(let ((zettel-workspace--minibuffer-held nil)
         (zettel-workspace--minibuffer-release-armed nil)
         (infos nil)
         (errors nil)
         (timers nil))
     (cl-letf (((symbol-function 'zettel-workspace--minibuffer-active-p) (lambda () ,active))
               ((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-into infos))
               ((symbol-function 'zettel-workspace--emit-error)
                (zettel-workspace-test--record-into errors))
               ((symbol-function 'run-at-time)
                (lambda (_time _repeat fn &rest _) (push fn timers) nil)))
       ,@body)))

(defun zettel-workspace-test-ws--logged-p (lines prefix)
  "Non-nil when one of LINES starts with PREFIX."
  (cl-find-if (lambda (line) (string-prefix-p prefix line)) lines))

(ert-deftest zettel-workspace-test-minibuffer-free-runs-at-once-without-a-minibuffer ()
  "With no minibuffer the work runs now, unreleased, and its value is returned."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold nil
      (let ((seen 'unset))
        ;; Act
        (let ((value (zettel-workspace--when-minibuffer-free
                      "ws" "work" nil (lambda (released) (setq seen released) 'done))))
          ;; Assert
          (should (eq value 'done))
          (should (null seen))
          (should (null zettel-workspace--minibuffer-held)))))))

(ert-deftest zettel-workspace-test-minibuffer-free-holds-while-a-minibuffer-is-active ()
  "An active minibuffer holds the work: it does not run, and `:held' is returned."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold t
      (let ((ran nil))
        ;; Act
        (let ((value (zettel-workspace--when-minibuffer-free
                      "ws" "work" nil (lambda (_) (setq ran t)))))
          ;; Assert
          (should (eq value :held))
          (should-not ran)
          (should (= (length zettel-workspace--minibuffer-held) 1)))))))

(ert-deftest zettel-workspace-test-minibuffer-free-records-the-hold-at-info ()
  "A held work is said, with its label, so a frame that did not move is visible."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold t
      ;; Act
      (zettel-workspace--when-minibuffer-free "ws" "roster-follow" 'k #'ignore)
      ;; Assert
      (should (zettel-workspace-test-ws--logged-p
               infos "elisp.workspace.minibuffer-held label=roster-follow key=k held=1")))))

(ert-deftest zettel-workspace-test-minibuffer-free-a-newer-hold-replaces-one-under-its-key ()
  "Under one KEY only the newest hold waits: it re-reads what it acts on."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold t
      (zettel-workspace--when-minibuffer-free "ws" "old" 'k #'ignore)
      ;; Act
      (zettel-workspace--when-minibuffer-free "ws" "new" 'k #'ignore)
      ;; Assert
      (should (equal (mapcar #'caddr zettel-workspace--minibuffer-held) '("new"))))))

(ert-deftest zettel-workspace-test-minibuffer-free-unkeyed-holds-all-wait-in-order ()
  "Holds with no KEY never replace one another and keep their arrival order."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold t
      (zettel-workspace--when-minibuffer-free "ws" "first" nil #'ignore)
      ;; Act
      (zettel-workspace--when-minibuffer-free "ws" "second" nil #'ignore)
      ;; Assert
      (should (equal (mapcar #'caddr zettel-workspace--minibuffer-held) '("first" "second"))))))

(ert-deftest zettel-workspace-test-minibuffer-active-p-ignores-an-inactive-minibuffer-buffer ()
  "Only an ACTIVE minibuffer holds: an inactive one has no exit to release on."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (with-current-buffer (window-buffer (minibuffer-window))
      ;; Act / Assert
      (should-not (zettel-workspace--minibuffer-active-p)))))

(ert-deftest zettel-workspace-test-minibuffer-release-is-armed-on-the-exit-hook ()
  "The release is keyed on the minibuffer's exit, never on a delay."
  ;; Arrange / Act / Assert
  (should (memq #'zettel-workspace--minibuffer-release-arm minibuffer-exit-hook)))

(ert-deftest zettel-workspace-test-minibuffer-release-arm-schedules-one-release ()
  "An exit with work held schedules exactly one release, however often it fires."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold t
      (zettel-workspace--when-minibuffer-free "ws" "work" nil #'ignore)
      ;; Act
      (zettel-workspace--minibuffer-release-arm)
      (zettel-workspace--minibuffer-release-arm)
      ;; Assert
      (should (equal timers (list #'zettel-workspace--minibuffer-release))))))

(ert-deftest zettel-workspace-test-minibuffer-release-arm-with-nothing-held-schedules-nothing ()
  "An exit with nothing held costs nothing."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold nil
      ;; Act
      (zettel-workspace--minibuffer-release-arm)
      ;; Assert
      (should (null timers))
      (should-not zettel-workspace--minibuffer-release-armed))))

(ert-deftest zettel-workspace-test-minibuffer-release-keeps-work-held-while-still-active ()
  "A command that reads twice is still typing: the work stays held and the
next exit arms the release again."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold t
      (let ((ran nil))
        (zettel-workspace--when-minibuffer-free "ws" "work" nil (lambda (_) (setq ran t)))
        (zettel-workspace--minibuffer-release-arm)
        ;; Act
        (zettel-workspace--minibuffer-release)
        ;; Assert
        (should-not ran)
        (should (= (length zettel-workspace--minibuffer-held) 1))
        (should-not zettel-workspace--minibuffer-release-armed)
        (should (zettel-workspace-test-ws--logged-p
                 infos "elisp.workspace.minibuffer-release decision=still-active held=1"))))))

(ert-deftest zettel-workspace-test-minibuffer-release-runs-held-work-in-order-as-released ()
  "Once the minibuffer is gone every held work runs, oldest first, released."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((active t))
      (zettel-workspace-test-ws--with-hold active
        (let ((ran nil))
          (zettel-workspace--when-minibuffer-free "ws" "a" nil (lambda (r) (push (list 'a r) ran)))
          (zettel-workspace--when-minibuffer-free "ws" "b" nil (lambda (r) (push (list 'b r) ran)))
          (setq active nil)
          ;; Act
          (zettel-workspace--minibuffer-release)
          ;; Assert
          (should (equal (nreverse ran) '((a t) (b t))))
          (should (null zettel-workspace--minibuffer-held))
          (should (zettel-workspace-test-ws--logged-p
                   infos "elisp.workspace.minibuffer-released label=a")))))))

(ert-deftest zettel-workspace-test-minibuffer-release-runs-past-a-failure-and-resignals-it ()
  "A failing work is recorded at ERROR, the rest still run, and the first
failure is re-signalled rather than swallowed."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((active t))
      (zettel-workspace-test-ws--with-hold active
        (let ((ran nil))
          (zettel-workspace--when-minibuffer-free "ws" "bad" nil (lambda (_) (error "boom")))
          (zettel-workspace--when-minibuffer-free "ws" "good" nil (lambda (_) (setq ran t)))
          (setq active nil)
          ;; Act
          (let ((err (should-error (zettel-workspace--minibuffer-release))))
            ;; Assert
            (should (equal (cadr err) "boom"))
            (should ran)
            (should (null zettel-workspace--minibuffer-held))
            (should (zettel-workspace-test-ws--logged-p
                     errors "elisp.workspace.minibuffer-release-failed label=bad key=nil err=(error \"boom\")"))))))))

(ert-deftest zettel-workspace-test-call-in-background-is-held-while-a-minibuffer-is-active ()
  "A background build never switches perspectives under an open minibuffer."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold t
      (let ((switches 0) (ran nil))
        (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "caller-ws"))
                  ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) (cl-incf switches)))
                  ((symbol-function 'zettel-workspace--clean-frame-foreign-windows) #'ignore))
          ;; Act
          (let ((value (zettel-workspace--call-in-background-workspace
                        "target-ws" (lambda () (setq ran t)))))
            ;; Assert
            (should (eq value :held))
            (should-not ran)
            (should (zerop switches))))))))

(ert-deftest zettel-workspace-test-call-in-background-held-build-runs-on-release ()
  "A held build runs in its workspace once the minibuffer has exited."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((active t) (current "caller-ws") (seen nil))
      (zettel-workspace-test-ws--with-hold active
        (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () current))
                  ((symbol-function 'zettel-workspace--ws-all-names) (lambda () '("caller-ws" "target-ws")))
                  ((symbol-function 'zettel-workspace--ws-switch) (lambda (ws &rest _) (setq current ws)))
                  ((symbol-function 'zettel-workspace--clean-frame-foreign-windows) #'ignore))
          (zettel-workspace--call-in-background-workspace "target-ws" (lambda () (setq seen current)))
          (setq active nil)
          ;; Act
          (zettel-workspace--minibuffer-release)
          ;; Assert
          (should (equal seen "target-ws"))
          (should (equal current "caller-ws")))))))

(ert-deftest zettel-workspace-test-call-in-background-held-build-of-a-closed-workspace-is-dropped ()
  "A workspace closed while the user typed is not switched to: the drop is
recorded."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((active t) (switches 0) (ran nil))
      (zettel-workspace-test-ws--with-hold active
        (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "caller-ws"))
                  ((symbol-function 'zettel-workspace--ws-all-names) (lambda () '("caller-ws")))
                  ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) (cl-incf switches)))
                  ((symbol-function 'zettel-workspace--clean-frame-foreign-windows) #'ignore))
          (zettel-workspace--call-in-background-workspace "target-ws" (lambda () (setq ran t)))
          (setq active nil)
          ;; Act
          (zettel-workspace--minibuffer-release)
          ;; Assert
          (should-not ran)
          (should (zerop switches))
          (should (zettel-workspace-test-ws--logged-p
                   infos "elisp.workspace.background-build-dropped ws=target-ws reason=workspace-gone")))))))

;;;; ---- zettel-workspace--open-requested-prompt ----

(ert-deftest zettel-workspace-test-open-requested-prompt-runs-the-command-off-the-filter ()
  "The command runs from a timer, never inside the process filter that relayed it."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold nil
      (let (ran)
        (cl-letf (((symbol-function 'call-interactively) (lambda (command) (push command ran))))
          ;; Act
          (zettel-workspace--open-requested-prompt "ws" "picker" 'picker #'ignore)
          ;; Assert
          (should-not ran)
          (funcall (car timers))
          (should (equal ran '(ignore))))))))

(ert-deftest zettel-workspace-test-open-requested-prompt-waits-for-a-minibuffer ()
  "A prompt asked for while the user types is held until the minibuffer exits."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold t
      (let (ran)
        (cl-letf (((symbol-function 'call-interactively) (lambda (command) (push command ran))))
          ;; Act
          (zettel-workspace--open-requested-prompt "ws" "picker" 'picker #'ignore)
          (funcall (car timers))
          ;; Assert
          (should-not ran)
          (should (equal (mapcar #'car zettel-workspace--minibuffer-held) '(picker))))))))

(ert-deftest zettel-workspace-test-open-requested-prompt-records-the-request ()
  "The request is recorded with its label and command, so the log shows the click."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace-test-ws--with-hold nil
      ;; Act
      (zettel-workspace--open-requested-prompt "ws" "picker" 'picker #'ignore)
      ;; Assert
      (should (zettel-workspace-test-ws--logged-p
               infos "elisp.workspace.prompt-requested label=picker command=ignore")))))

;;;; ---- zettel-workspace--call-in-background-workspace ----

(ert-deftest zettel-workspace-test-call-in-background-switches-in-before-fn-runs ()
  "FN runs with the target workspace activated, not the caller's."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((current "caller-ws")
          (seen nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () current))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (ws &rest _) (setq current ws)))
                ((symbol-function 'zettel-workspace--clean-frame-foreign-windows) #'ignore))
        ;; Act
        (zettel-workspace--call-in-background-workspace
         "target-ws" (lambda () (setq seen current)))
        ;; Assert
        (should (equal seen "target-ws"))))))

(ert-deftest zettel-workspace-test-call-in-background-restores-the-callers-workspace ()
  "The caller's workspace is selected again once FN returns."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((current "caller-ws"))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () current))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (ws &rest _) (setq current ws)))
                ((symbol-function 'zettel-workspace--clean-frame-foreign-windows) #'ignore))
        ;; Act
        (zettel-workspace--call-in-background-workspace "target-ws" #'ignore)
        ;; Assert
        (should (equal current "caller-ws"))))))

(ert-deftest zettel-workspace-test-call-in-background-restores-focus-when-fn-signals ()
  "A signalling FN still leaves the caller's workspace selected."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((current "caller-ws"))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () current))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (ws &rest _) (setq current ws)))
                ((symbol-function 'zettel-workspace--clean-frame-foreign-windows) #'ignore))
        ;; Act
        (should-error (zettel-workspace--call-in-background-workspace
                       "target-ws" (lambda () (error "boom"))))
        ;; Assert
        (should (equal current "caller-ws"))))))

(ert-deftest zettel-workspace-test-call-in-background-skips-the-switch-when-already-current ()
  "No perspective traffic at all when the target is already the current workspace."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((switches 0))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "target-ws"))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (&rest _) (cl-incf switches)))
                ((symbol-function 'zettel-workspace--clean-frame-foreign-windows) #'ignore))
        ;; Act
        (zettel-workspace--call-in-background-workspace "target-ws" #'ignore)
        ;; Assert
        (should (zerop switches))))))

(ert-deftest zettel-workspace-test-call-in-background-cleans-foreign-windows-before-fn ()
  "The frame is cleared of other workspaces' windows before FN builds into it."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((order nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "target-ws"))
                ((symbol-function 'zettel-workspace--ws-switch) #'ignore)
                ((symbol-function 'zettel-workspace--clean-frame-foreign-windows)
                 (lambda (_ws) (push 'clean order))))
        ;; Act
        (zettel-workspace--call-in-background-workspace
         "target-ws" (lambda () (push 'fn order)))
        ;; Assert
        (should (equal (nreverse order) '(clean fn)))))))

(ert-deftest zettel-workspace-test-call-in-background-binds-the-eager-open-flag ()
  "The activation-reactive hooks are suppressed for the duration of FN."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((seen nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "target-ws"))
                ((symbol-function 'zettel-workspace--ws-switch) #'ignore)
                ((symbol-function 'zettel-workspace--clean-frame-foreign-windows) #'ignore))
        ;; Act
        (zettel-workspace--call-in-background-workspace
         "target-ws" (lambda () (setq seen zettel-workspace--eager-open-in-progress)))
        ;; Assert
        (should seen)
        (should-not zettel-workspace--eager-open-in-progress)))))

(ert-deftest zettel-workspace-test-restore-focus-reselects-the-original-window ()
  "A live original window is selected again even when the body moved away."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((conf (current-window-configuration)))
      (unwind-protect
          (let (orig other)
            (delete-other-windows)
            (setq orig (selected-window))
            (setq other (split-window orig))
            (select-window other)
            ;; Act
            (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil)))
              (zettel-workspace--restore-focus nil orig (window-buffer orig)))
            ;; Assert
            (should (eq (selected-window) orig)))
        (set-window-configuration conf)))))

(ert-deftest zettel-workspace-test-restore-focus-survives-a-failing-switch-back ()
  "A switch-back that signals is recorded, not re-signaled."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let (warned)
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "elsewhere"))
                ((symbol-function 'zettel-workspace--ws-open-p) (lambda (_) t))
                ((symbol-function 'zettel-workspace--emit-warn) (lambda (&rest _) (setq warned t)))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (&rest _) (error "Switch failed"))))
        ;; Act / Assert
        (should-not (zettel-workspace--restore-focus "caller-ws" nil nil))
        (should warned)))))

(ert-deftest zettel-workspace-test-restore-focus-from-a-killed-perspective-is-no-warning ()
  "A perspective the body killed cannot be switched to, and nothing warns."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let (warned)
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "elsewhere"))
                ((symbol-function 'zettel-workspace--ws-open-p) (lambda (_) nil))
                ((symbol-function 'zettel-workspace--emit-warn) (lambda (&rest _) (setq warned t)))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (&rest _) (error "main is not an available workspace"))))
        ;; Act
        (zettel-workspace--restore-focus "main" nil nil)
        ;; Assert
        (should-not warned)))))

;;;; ---- Tests: --pseudo-perspective-killable-p ----

(ert-deftest zettel-workspace-test-pseudo-killable-main-is-killable ()
  "Doom's initial \"main\" is a normal perspective and IS killable."
  (zettel-workspace-test--with-clean-state
    (let ((persp-nil-name "none")
          (+workspaces-main "main"))
      (should (zettel-workspace--pseudo-perspective-killable-p "main")))))

(ert-deftest zettel-workspace-test-pseudo-killable-none-is-not-killable ()
  "persp-mode's nil perspective \"none\" is NOT killable."
  (zettel-workspace-test--with-clean-state
    (let ((persp-nil-name "none")
          (+workspaces-main "main"))
      (should-not (zettel-workspace--pseudo-perspective-killable-p "none")))))

(ert-deftest zettel-workspace-test-pseudo-killable-real-workspace-is-not-a-pseudo ()
  "A real workspace name is not a pseudo, so it is not a kill candidate here."
  (zettel-workspace-test--with-clean-state
    (let ((persp-nil-name "none")
          (+workspaces-main "main"))
      (should-not (zettel-workspace--pseudo-perspective-killable-p "doom")))))

;;;; ---- Tests: --delete-pseudo-perspectives ----

(ert-deftest zettel-workspace-test-delete-pseudos-kills-main-once-a-real-exists ()
  "With a real workspace present, the killable pseudo \"main\" is killed."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((persp-mode t)
          (persp-nil-name "none")
          (+workspaces-main "main")
          (persp-names-cache '("none" "main" "doom"))
          (zettel-workspace--pseudo-perspectives-deleted nil)
          (killed nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "doom"))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (&rest _) (error "should not switch: already in a real ws")))
                ((symbol-function 'zettel-workspace--ws-persp-kill)
                 (lambda (ws) (push ws killed)))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--delete-pseudo-perspectives)
        ;; Assert
        (should (equal killed '("main")))))))

(ert-deftest zettel-workspace-test-delete-pseudos-vacates-as-an-automatic-switch ()
  "Moving the frame off a retiring placeholder is not the user's switch."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((persp-mode t)
          (persp-nil-name "none")
          (+workspaces-main "main")
          (persp-names-cache '("none" "main" "doom"))
          (zettel-workspace--pseudo-perspectives-deleted nil)
          (automatic nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "main"))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (&rest _) (setq automatic zettel-workspace-host-automatic-switch)))
                ((symbol-function 'zettel-workspace--ws-persp-kill) #'ignore)
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--delete-pseudo-perspectives)
        ;; Assert
        (should automatic)))))

(ert-deftest zettel-workspace-test-delete-pseudos-waits-while-the-startup-is-choosing ()
  "Standing in \"main\" while the startup has not chosen: nothing moves, nothing
dies, the one-shot stays."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((persp-mode t)
          (persp-nil-name "none")
          (+workspaces-main "main")
          (persp-names-cache '("none" "main" "definitions"))
          (zettel-workspace--pseudo-perspectives-deleted nil)
          (switched nil)
          (killed nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "main"))
                ((symbol-function 'zettel-workspace-open-tabs-choosing-p) (lambda () t))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (ws &rest _) (push ws switched)))
                ((symbol-function 'zettel-workspace--ws-persp-kill) (lambda (ws) (push ws killed)))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--delete-pseudo-perspectives)
        ;; Assert
        (should (equal (list switched killed zettel-workspace--pseudo-perspectives-deleted)
                       '(nil nil nil)))))))

(ert-deftest zettel-workspace-test-delete-pseudos-proceeds-once-the-startup-chose ()
  "The startup's selection landed: the frame is off \"main\", which is killed without
a vacate."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((persp-mode t)
          (persp-nil-name "none")
          (+workspaces-main "main")
          (persp-names-cache '("none" "main" "definitions" "doom"))
          (zettel-workspace--pseudo-perspectives-deleted nil)
          (killed nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "doom"))
                ((symbol-function 'zettel-workspace-open-tabs-choosing-p) (lambda () t))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (&rest _) (error "should not switch: already in a real ws")))
                ((symbol-function 'zettel-workspace--ws-persp-kill) (lambda (ws) (push ws killed)))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--delete-pseudo-perspectives)
        ;; Assert
        (should (equal killed '("main")))))))

(ert-deftest zettel-workspace-test-a-deferred-pseudo-deletion-runs-once-the-frame-is-on-a-real-workspace ()
  "The activation onto a real workspace schedules the deletion the startup
deferred."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((zettel-workspace--pseudo-perspectives-deferred t)
          (zettel-workspace--pseudo-perspectives-deleted nil)
          (scheduled nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "doom"))
                ((symbol-function 'run-at-time) (lambda (_time _repeat fn &rest _) (push fn scheduled) nil)))
        ;; Act
        (zettel-workspace--delete-pseudos-on-activation)
        ;; Assert
        (should (equal (list scheduled zettel-workspace--pseudo-perspectives-deferred)
                       (list (list #'zettel-workspace--delete-pseudo-perspectives) nil)))))))

(ert-deftest zettel-workspace-test-a-deferred-pseudo-deletion-waits-while-the-frame-is-on-a-pseudo ()
  "An activation that leaves the frame on \"main\" schedules nothing."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((zettel-workspace--pseudo-perspectives-deferred t)
          (zettel-workspace--pseudo-perspectives-deleted nil)
          (+workspaces-main "main")
          (scheduled nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "main"))
                ((symbol-function 'run-at-time) (lambda (&rest args) (push args scheduled) nil)))
        ;; Act
        (zettel-workspace--delete-pseudos-on-activation)
        ;; Assert
        (should (equal (list scheduled zettel-workspace--pseudo-perspectives-deferred) '(nil t)))))))

(ert-deftest zettel-workspace-test-no-deferred-pseudo-deletion-schedules-nothing ()
  "An ordinary activation with nothing deferred schedules nothing."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((zettel-workspace--pseudo-perspectives-deferred nil)
          (scheduled nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "doom"))
                ((symbol-function 'run-at-time) (lambda (&rest args) (push args scheduled) nil)))
        ;; Act
        (zettel-workspace--delete-pseudos-on-activation)
        ;; Assert
        (should-not scheduled)))))

(ert-deftest zettel-workspace-test-a-suppressed-history-record-on-a-pseudo-has-a-scope ()
  "The history record suppressed during an eager open on \"main\" names an explicit
scope."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((zettel-workspace--eager-open-in-progress t)
          (scopes nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
                ((symbol-function 'zettel-workspace--emit-log) (lambda (scope &rest _) (push scope scopes))))
        ;; Act
        (zettel-workspace--record-workspace-history)
        ;; Assert
        (should (equal scopes '((:zettel-workspace-context "perspective activation can name no agent workspace"))))))))

(ert-deftest zettel-workspace-test-delete-pseudos-never-kills-none ()
  "persp-nil \"none\" is skipped, never handed to the kill wrapper."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((persp-mode t)
          (persp-nil-name "none")
          (+workspaces-main "main")
          (persp-names-cache '("none" "main" "doom"))
          (zettel-workspace--pseudo-perspectives-deleted nil)
          (killed nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "doom"))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--ws-persp-kill)
                 (lambda (ws) (push ws killed)))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--delete-pseudo-perspectives)
        ;; Assert
        (should-not (member "none" killed))))))

(ert-deftest zettel-workspace-test-delete-pseudos-noop-when-no-real-workspace ()
  "It does NOT fire before a real workspace perspective exists."
  (zettel-workspace-test--with-clean-state
    ;; Arrange -- only the pseudos are in the cache
    (let ((persp-mode t)
          (persp-nil-name "none")
          (+workspaces-main "main")
          (persp-names-cache '("none" "main"))
          (zettel-workspace--pseudo-perspectives-deleted nil)
          (killed nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "main"))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--ws-persp-kill)
                 (lambda (ws) (push ws killed)))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--delete-pseudo-perspectives)
        ;; Assert -- nothing killed, one-shot not consumed
        (should-not killed)
        (should-not zettel-workspace--pseudo-perspectives-deleted)))))

(ert-deftest zettel-workspace-test-delete-pseudos-is-idempotent ()
  "It does not fire twice: a set one-shot flag suppresses the kill."
  (zettel-workspace-test--with-clean-state
    ;; Arrange -- flag already set from a prior pass
    (let ((persp-mode t)
          (persp-nil-name "none")
          (+workspaces-main "main")
          (persp-names-cache '("none" "main" "doom"))
          (zettel-workspace--pseudo-perspectives-deleted t)
          (killed nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "doom"))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--ws-persp-kill)
                 (lambda (ws) (push ws killed)))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--delete-pseudo-perspectives)
        ;; Assert
        (should-not killed)))))

(ert-deftest zettel-workspace-test-delete-pseudos-sets-the-one-shot-flag ()
  "A successful deletion consumes the one-shot so a later pass is a no-op."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((persp-mode t)
          (persp-nil-name "none")
          (+workspaces-main "main")
          (persp-names-cache '("none" "main" "doom"))
          (zettel-workspace--pseudo-perspectives-deleted nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "doom"))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--ws-persp-kill) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--delete-pseudo-perspectives)
        ;; Assert
        (should zettel-workspace--pseudo-perspectives-deleted)))))

(ert-deftest zettel-workspace-test-delete-pseudos-vacates-a-pseudo-current-first ()
  "Standing IN a pseudo, the frame is switched to a real workspace first."
  (zettel-workspace-test--with-clean-state
    ;; Arrange -- current is the pseudo "main"
    (let ((persp-mode t)
          (persp-nil-name "none")
          (+workspaces-main "main")
          (persp-names-cache '("none" "main" "doom"))
          (zettel-workspace--pseudo-perspectives-deleted nil)
          (events nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "main"))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (ws &rest _) (push (cons :switch ws) events)))
                ((symbol-function 'zettel-workspace--ws-persp-kill)
                 (lambda (ws) (push (cons :kill ws) events)))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--delete-pseudo-perspectives)
        ;; Assert -- switch to the real "doom" precedes any kill
        (setq events (nreverse events))
        (should (equal (car events) '(:switch . "doom")))
        (should (member '(:kill . "main") events))))))

(ert-deftest zettel-workspace-test-delete-pseudos-noop-when-persp-mode-off ()
  "With persp-mode unavailable the deletion never touches the kill wrapper."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((persp-mode nil)
          (persp-nil-name "none")
          (+workspaces-main "main")
          (persp-names-cache '("none" "main" "doom"))
          (zettel-workspace--pseudo-perspectives-deleted nil)
          (killed nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "doom"))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--ws-persp-kill)
                 (lambda (ws) (push ws killed)))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--delete-pseudo-perspectives)
        ;; Assert
        (should-not killed)))))

;;;; ---- Tests: --delete-pseudos-on-bringup (the seam) ----

(ert-deftest zettel-workspace-test-delete-pseudos-on-bringup-fires-on-finished ()
  "A finished pass that opened a tab drives the deletion."
  (zettel-workspace-test--with-clean-state
    (let ((called nil))
      (cl-letf (((symbol-function 'zettel-workspace--delete-pseudo-perspectives)
                 (lambda () (setq called t))))
        ;; Act -- finished pass, one tab opened
        (zettel-workspace--delete-pseudos-on-bringup 1 1 t)
        ;; Assert
        (should called)))))

(ert-deftest zettel-workspace-test-delete-pseudos-on-bringup-skips-unfinished ()
  "A mid-pass (FINISHED nil) call does not drive the deletion."
  (zettel-workspace-test--with-clean-state
    (let ((called nil))
      (cl-letf (((symbol-function 'zettel-workspace--delete-pseudo-perspectives)
                 (lambda () (setq called t))))
        ;; Act -- not finished
        (zettel-workspace--delete-pseudos-on-bringup 1 2 nil)
        ;; Assert
        (should-not called)))))

(ert-deftest zettel-workspace-test-delete-pseudos-on-bringup-skips-zero-opened ()
  "A finished pass that opened no tab does not drive the deletion."
  (zettel-workspace-test--with-clean-state
    (let ((called nil))
      (cl-letf (((symbol-function 'zettel-workspace--delete-pseudo-perspectives)
                 (lambda () (setq called t))))
        ;; Act -- finished but opened=0
        (zettel-workspace--delete-pseudos-on-bringup 0 0 t)
        ;; Assert
        (should-not called)))))

(ert-deftest zettel-workspace-test-ws-tabline-names-leave-out-a-collapsed-repositorys-tabs ()
  "The bar draws only the drawn order, which leaves a collapsed repository out."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-roster--tab-order '("one" "hidden" "two"))
          (zettel-workspace-roster--hidden-tabs '("hidden")))
      (cl-letf (((symbol-function 'zettel-workspace--ws-list-names)
                 (lambda () '("one" "hidden" "two"))))
        ;; Act / Assert
        (should (equal (zettel-workspace--ws-tabline-names) '("one" "two")))))))

;;;; ---- Tests: --ws-log-scope ----

(ert-deftest zettel-workspace-test-ws-log-scope-placeholder-is-central ()
  "A placeholder perspective's records go to the global scope."
  (zettel-workspace-test--with-clean-state
    (should (eq (zettel-workspace--ws-log-scope "none") zettel-workspace--global-log-scope))))

(ert-deftest zettel-workspace-test-ws-log-scope-workspace-keeps-attribution ()
  "A real workspace's records stay attributed to that workspace."
  (zettel-workspace-test--with-clean-state
    (let ((project (make-temp-file "zettel-workspace-ws-log-scope-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws1" :project-dir project)
            (should (equal (zettel-workspace--ws-log-scope "ws1") "ws1")))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-ws-log-scope-nil-is-central ()
  "No workspace at all is the global scope, never nil."
  (zettel-workspace-test--with-clean-state
    (should (eq (zettel-workspace--ws-log-scope nil) zettel-workspace--global-log-scope))))

(ert-deftest zettel-workspace-test-ws-log-scope-sinkless-workspace-names-itself ()
  "A held workspace owning no sink (its directory gone) is scoped to its name.
The ladder files it centrally as its `unroutable_workspace'."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace--ws-put "gone-ws" :project-dir "/nonexistent/zettel-workspace-gone-ws")
    ;; Act / Assert
    (should (equal (zettel-workspace--ws-log-scope "gone-ws") "gone-ws"))))

(ert-deftest zettel-workspace-test-ws-log-scope-unheld-name-is-central ()
  "A name Zettel holds no workspace under is the global scope."
  (zettel-workspace-test--with-clean-state
    (should (eq (zettel-workspace--ws-log-scope "never-registered") zettel-workspace--global-log-scope))))

;;;; ---- Tests: persp-mode's restore-collapse boundary ----

(ert-deftest zettel-workspace-test-ws-install-before-collapse-runs-fn-first ()
  "An installed FN runs before persp-mode's collapse itself."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let* ((calls nil)
           (fn (lambda (&rest _) (push 'fn calls))))
      (cl-letf (((symbol-function 'persp-delete-other-windows)
                 (lambda () (push 'collapse calls))))
        (unwind-protect
            (progn
              (zettel-workspace--ws-install-before-collapse fn)
              ;; Act.
              (persp-delete-other-windows))
          (advice-remove 'persp-delete-other-windows fn)))
      ;; Assert.
      (should (equal (nreverse calls) '(fn collapse))))))

(ert-deftest zettel-workspace-test-ws-install-before-collapse-without-persp-records-error ()
  "A persp-mode without the collapse function is recorded at ERROR, nothing
installed."
  (skip-unless (not (fboundp 'persp-delete-other-windows)))
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let ((errors nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (lambda (_ws fmt &rest _) (push (zettel-workspace-log-site-template fmt) errors))))
        ;; Act.
        (zettel-workspace--ws-install-before-collapse #'ignore))
      ;; Assert.
      (should (string-prefix-p "elisp.workspace.before-collapse-unavailable" (car errors)))
      (should-not (fboundp 'persp-delete-other-windows)))))

(provide 'test-workspace)
;;; test-workspace.el ends here
