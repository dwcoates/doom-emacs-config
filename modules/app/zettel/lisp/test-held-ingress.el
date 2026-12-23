;;; test-held-ingress.el --- ERT tests for Zettel held-ingress.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   bin/background.sh emacs -batch -Q -l ert -l lisp/test-held-ingress.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; Every test runs against a private `ZETTEL_STATE_DIR' under
;; `temporary-file-directory', so the ingress directory is real and the
;; writes, names and counts are the ones production makes.  Nothing here
;; talks to a daemon: ingestion is the daemon's, pinned by its own suites
;; (daemon/internal/heldingress, daemon/integration/heldingress_test.go).

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Fixtures ----

(defmacro zettel-workspace-test-hi--with (&rest body)
  "Run BODY with a private state dir and two workspaces, ws-one and ws-two.
Each has a project directory; ws-one has a live composer buffer."
  (declare (indent 0))
  `(zettel-workspace-test--with-clean-state
     (let* ((state (make-temp-file "zettel-workspace-hi-state-" t))
            (hi--one (make-temp-file "hi-one-" t))
            (hi--two (make-temp-file "hi-two-" t))
            (process-environment (cons (concat "ZETTEL_STATE_DIR=" state)
                                       process-environment))
            (composer (generate-new-buffer " *hi-composer*")))
       (unwind-protect
           (progn
             (zettel-workspace--ws-put "ws-one" :project-dir hi--one)
             (zettel-workspace--ws-put "ws-two" :project-dir hi--two)
             (zettel-workspace--ws-put "ws-one" :input-buffer composer)
             ,@body)
         (when (buffer-live-p composer) (kill-buffer composer))
         (delete-directory hi--one t)
         (delete-directory hi--two t)
         (delete-directory state t)))))

(defun zettel-workspace-test-hi--files ()
  "Return every file name in the ingress directory, dot files included."
  (let ((dir (zettel-workspace-held-ingress-dir)))
    (and (file-directory-p dir)
         (directory-files dir nil "\\`[^.]\\|\\`\\.[^.]"))))

(defun zettel-workspace-test-hi--shown (ws)
  "Return the waiting line WS's composer shows."
  (zettel-workspace--input-waiting ws))

;;;; ---- Writing ----

(ert-deftest zettel-workspace-held-ingress-write-names-the-entry-by-time-hash-and-key ()
  "The entry is named held_<UTC stamp>_<dir hash>_<key>.json."
  (zettel-workspace-test-hi--with
    ;; Act
    (let ((path (zettel-workspace-held-ingress-write
                 "ws-one" (zettel-workspace-test--user-said "hi") :user-sent "k-1")))
      ;; Assert
      (should (string-match-p
               (format "\\`held_[0-9]\\{8\\}T[0-9]\\{6\\}\\.[0-9]\\{9\\}_%s_k-1\\.json\\'"
                       (zettel-workspace--ws-dir-hash-cached "ws-one"))
               (file-name-nondirectory path))))))

(ert-deftest zettel-workspace-held-ingress-write-lands-under-the-state-root ()
  "The entry lands in `$ZETTEL_STATE_DIR/held-prompts/'."
  (zettel-workspace-test-hi--with
    ;; Act
    (let ((path (zettel-workspace-held-ingress-write
                 "ws-one" (zettel-workspace-test--user-said "hi") :user-sent "k-1")))
      ;; Assert
      (should (equal (file-name-directory path)
                     (file-name-as-directory
                      (expand-file-name "held-prompts" (getenv "ZETTEL_STATE_DIR"))))))))

(ert-deftest zettel-workspace-held-ingress-write-carries-the-daemon-format ()
  "The body is the format the daemon's ingress reads, field for field."
  (zettel-workspace-test-hi--with
    ;; Act
    (let* ((path (zettel-workspace-held-ingress-write
                  "ws-one" (zettel-workspace-test--user-said "hello") :deferred-prompt "k-1"))
           (body (with-temp-buffer
                   (insert-file-contents path)
                   (json-parse-buffer :object-type 'alist))))
      ;; Assert
      (should (equal (alist-get 'version body) 1))
      (should (equal (alist-get 'project_dir body)
                     (directory-file-name
                      (expand-file-name (zettel-workspace--ws-get "ws-one" :project-dir)))))
      (should (equal (alist-get 'idempotency_key body) "k-1"))
      (should (equal (alist-get 'origin body) "PROMPT_ORIGIN_DEFERRED_PROMPT"))
      (should (stringp (alist-get 'queued_at body)))
      (should (equal (alist-get 'text (alist-get 'text (aref (alist-get 'blocks (alist-get 'content (alist-get 'said body))) 0)))
                     "hello")))))

(defun zettel-workspace-test-hi--body-delivery (delivery)
  "Write one entry under DELIVERY and return its body's `delivery' member.
Answers the symbol `absent' when the body carries no such member."
  (let* ((path (zettel-workspace-held-ingress-write
                "ws-one" (zettel-workspace-test--user-said "hi") :deferred-prompt "k-1" delivery))
         (body (with-temp-buffer
                 (insert-file-contents path)
                 (json-parse-buffer :object-type 'alist))))
    (if (assq 'delivery body) (alist-get 'delivery body) 'absent)))

(ert-deftest zettel-workspace-held-ingress-write-omits-an-ordinary-delivery ()
  "An ordinary prompt's entry carries no `delivery': absence is the fact."
  (zettel-workspace-test-hi--with
    ;; Act / Assert
    (should (eq (zettel-workspace-test-hi--body-delivery nil) 'absent))))

(ert-deftest zettel-workspace-held-ingress-write-carries-a-deferred-delivery ()
  "A deferred prompt's entry names its delivery, so the daemon keeps it deferred."
  (zettel-workspace-test-hi--with
    ;; Act / Assert
    (should (equal (zettel-workspace-test-hi--body-delivery :deferred)
                   "SUBMIT_PROMPT_DELIVERY_DEFERRED"))))

(ert-deftest zettel-workspace-held-ingress-body-records-one-encode-per-encoded-field ()
  "Each encoded field of the entry is one top-level encode, recorded once."
  (zettel-workspace-test-hi--with
    ;; Arrange
    (let (messages)
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (lambda (_ws fmt &rest args)
                   (when (string-prefix-p "elisp.wire.encoded" (zettel-workspace-log-site-template fmt))
                     (push (symbol-name (nth 2 args)) messages)))))
        ;; Act
        (zettel-workspace-held-ingress--body "ws-one" (zettel-workspace-test--user-said "hi")
                                       :deferred-prompt "k-1" :deferred))
      ;; Assert
      (should (equal (sort messages #'string<)
                     '("zettel-workspace-wire-encode-prompt-origin"
                       "zettel-workspace-wire-encode-submit-prompt-delivery"
                       "zettel-workspace-wire-encode-user-said"))))))

(ert-deftest zettel-workspace-held-ingress-write-keeps-non-ascii-words-intact ()
  "The file is UTF-8, so words outside ASCII reach the daemon unchanged."
  (zettel-workspace-test-hi--with
    ;; Act
    (let* ((path (zettel-workspace-held-ingress-write
                  "ws-one" (zettel-workspace-test--user-said "héllo ✓ 日本") :user-sent "k-1"))
           (body (with-temp-buffer
                   (let ((coding-system-for-read 'utf-8))
                     (insert-file-contents path))
                   (json-parse-buffer :object-type 'alist))))
      ;; Assert
      (should (equal (alist-get 'text (alist-get 'text (aref (alist-get 'blocks (alist-get 'content (alist-get 'said body))) 0)))
                     "héllo ✓ 日本")))))

(ert-deftest zettel-workspace-held-ingress-write-leaves-no-temporary-file ()
  "The body is renamed into place, so no dot-prefixed temp file remains."
  (zettel-workspace-test-hi--with
    ;; Act
    (zettel-workspace-held-ingress-write "ws-one" (zettel-workspace-test--user-said "hi") :user-sent "k-1")
    ;; Assert
    (should (equal (length (zettel-workspace-test-hi--files)) 1))
    (should-not (seq-some (lambda (f) (string-prefix-p "." f)) (zettel-workspace-test-hi--files)))))

(ert-deftest zettel-workspace-held-ingress-write-of-a-key-already-written-keeps-one-entry ()
  "One attempt is one prompt, however many failure paths report it."
  (zettel-workspace-test-hi--with
    ;; Arrange
    (let ((first (zettel-workspace-held-ingress-write
                  "ws-one" (zettel-workspace-test--user-said "hi") :user-sent "k-1")))
      ;; Act
      (let ((second (zettel-workspace-held-ingress-write
                     "ws-one" (zettel-workspace-test--user-said "hi") :user-sent "k-1")))
        ;; Assert
        (should (equal second first))
        (should (equal (zettel-workspace-held-ingress-waiting "ws-one") 1))))))

(ert-deftest zettel-workspace-held-ingress-write-refuses-a-key-that-cannot-name-a-file ()
  "A key outside the UUID alphabet is refused, never escaped."
  (zettel-workspace-test-hi--with
    ;; Act, Assert
    (should-error (zettel-workspace-held-ingress-write
                   "ws-one" (zettel-workspace-test--user-said "hi") :user-sent "../k"))))

(ert-deftest zettel-workspace-held-ingress-write-refuses-a-workspace-with-no-directory ()
  "An entry must name its workspace, so one with no directory signals."
  (zettel-workspace-test-hi--with
    ;; Act, Assert
    (should-error (zettel-workspace-held-ingress-write
                   "ws-nowhere" (zettel-workspace-test--user-said "hi") :user-sent "k-1"))))

(ert-deftest zettel-workspace-held-ingress-write-refuses-an-unknown-origin ()
  "The origin vocabulary is closed; an unknown one is refused before writing."
  (zettel-workspace-test-hi--with
    ;; Act, Assert
    (should-error (zettel-workspace-held-ingress-write
                   "ws-one" (zettel-workspace-test--user-said "hi") :no-such-origin "k-1"))
    (should-not (zettel-workspace-test-hi--files))))

(ert-deftest zettel-workspace-held-ingress-write-draws-the-waiting-line ()
  "A written entry shows at once in the composer's waiting line."
  (zettel-workspace-test-hi--with
    ;; Act
    (zettel-workspace-held-ingress-write "ws-one" (zettel-workspace-test--user-said "hi") :user-sent "k-1")
    ;; Assert
    (should (equal (zettel-workspace-test-hi--shown "ws-one") "1 prompt waiting for the daemon"))))

;;;; ---- Counting ----

(ert-deftest zettel-workspace-held-ingress-entries-are-in-write-order ()
  "Entries come back oldest first, the order the daemon ingests them in."
  (zettel-workspace-test-hi--with
    ;; Arrange
    (let ((first (zettel-workspace-held-ingress-write
                  "ws-one" (zettel-workspace-test--user-said "a") :user-sent "k-b"))
          (second (zettel-workspace-held-ingress-write
                   "ws-one" (zettel-workspace-test--user-said "b") :user-sent "k-a")))
      ;; Act, Assert
      (should (equal (zettel-workspace-held-ingress-entries "ws-one") (list first second))))))

(ert-deftest zettel-workspace-held-ingress-waiting-counts-only-its-own-workspace ()
  "Another workspace's entries are not this one's waiting prompts."
  (zettel-workspace-test-hi--with
    ;; Arrange
    (zettel-workspace-held-ingress-write "ws-two" (zettel-workspace-test--user-said "a") :user-sent "k-1")
    ;; Act, Assert
    (should (equal (zettel-workspace-held-ingress-waiting "ws-one") 0))))

(ert-deftest zettel-workspace-held-ingress-waiting-is-zero-with-no-ingress-directory ()
  "No directory yet is no waiting prompt, not an error."
  (zettel-workspace-test-hi--with
    ;; Act, Assert
    (should (equal (zettel-workspace-held-ingress-waiting "ws-one") 0))))

(ert-deftest zettel-workspace-held-ingress-waiting-text-by-count ()
  "The waiting line's words for each count."
  (dolist (case '((0 . nil)
                  (1 . "1 prompt waiting for the daemon")
                  (3 . "3 prompts waiting for the daemon")))
    ;; Act, Assert
    (should (equal (zettel-workspace-held-ingress--waiting-text (car case)) (cdr case)))))

;;;; ---- Surviving a restart ----

(ert-deftest zettel-workspace-held-ingress-a-restarted-emacs-shows-the-waiting-line-from-disk ()
  "After an Emacs restart, re-reading the ingress shows the waiting line.
Everything in memory is gone -- the workspace's cached hash, the composer
and its line -- and only the files remain."
  (zettel-workspace-test-hi--with
    ;; Arrange: two prompts held by the Emacs that is about to die.
    (zettel-workspace-held-ingress-write "ws-one" (zettel-workspace-test--user-said "a") :user-sent "k-1")
    (zettel-workspace-held-ingress-write "ws-one" (zettel-workspace-test--user-said "b") :user-sent "k-2")
    (let ((dir (zettel-workspace--ws-get "ws-one" :project-dir))
          (reborn (generate-new-buffer " *hi-reborn*")))
      (unwind-protect
          (let ((zettel-workspace--workspaces (make-hash-table :test 'equal)))
            (zettel-workspace--ws-put "ws-one" :project-dir dir)
            (zettel-workspace--ws-put "ws-one" :input-buffer reborn)
            ;; Act
            (zettel-workspace-held-ingress-refresh "ws-one")
            ;; Assert
            (should (equal (zettel-workspace-test-hi--shown "ws-one")
                           "2 prompts waiting for the daemon")))
        (kill-buffer reborn)))))

;;;; ---- Clearing on the daemon's push ----

(ert-deftest zettel-workspace-held-ingress-host-push-clears-the-line-once-the-daemon-ingested ()
  "The daemon removes the entry, then pushes; that push clears the line."
  (zettel-workspace-test-hi--with
    ;; Arrange
    (let ((path (zettel-workspace-held-ingress-write
                 "ws-one" (zettel-workspace-test--user-said "hi") :user-sent "k-1")))
      (delete-file path)
      ;; Act
      (run-hook-with-args 'zettel-workspace-host-update-functions "ws-one" nil)
      ;; Assert
      (should-not (zettel-workspace-test-hi--shown "ws-one")))))

(ert-deftest zettel-workspace-held-ingress-host-push-with-no-line-shown-lists-nothing ()
  "With no line standing, a host push never lists the directory."
  (zettel-workspace-test-hi--with
    ;; Arrange
    (cl-letf (((symbol-function 'directory-files)
               (lambda (&rest _) (error "the directory was listed"))))
      ;; Act, Assert
      (zettel-workspace-held-ingress--on-host-update "ws-one" nil))))

(ert-deftest zettel-workspace-held-ingress-registers-on-the-host-update-hook ()
  "The clearing edge is wired at load time."
  (should (memq #'zettel-workspace-held-ingress--on-host-update zettel-workspace-host-update-functions)))

;;;; ---- The page's list ----

(defmacro zettel-workspace-test-hi--with-page (&rest body)
  "Run BODY in `zettel-workspace-test-hi--with', the page's pushes recorded in
PUSHED.
PUSHED holds (WS . ENTRIES) per push, newest first."
  (declare (indent 0))
  `(zettel-workspace-test-hi--with
     (let ((pushed nil))
       (cl-letf (((symbol-function 'zettel-workspace-webhost-set-held-ingress)
                  (lambda (ws entries) (push (cons ws entries) pushed))))
         ,@body))))

(defun zettel-workspace-test-hi--keys (entries)
  "Return the `key' of each view in ENTRIES."
  (mapcar (lambda (view) (gethash "key" view)) entries))

(ert-deftest zettel-workspace-held-ingress-write-hands-the-page-the-entry ()
  "A written entry reaches the page as its key, its instant and its said."
  (zettel-workspace-test-hi--with-page
    ;; Act
    (zettel-workspace-held-ingress-write "ws-one" (zettel-workspace-test--user-said "sent offline") :user-sent "k-1")
    ;; Assert
    (let ((view (aref (cdar pushed) 0)))
      (should (equal (caar pushed) "ws-one"))
      (should (equal (gethash "key" view) "k-1"))
      (should (stringp (gethash "queuedAt" view)))
      (should (equal (gethash "text" (gethash "text" (aref (gethash "blocks" (gethash "content" (gethash "said" view))) 0)))
                     "sent offline")))))

(ert-deftest zettel-workspace-held-ingress-the-page-is-handed-every-entry-in-write-order ()
  "A second entry hands the page both, oldest first."
  (zettel-workspace-test-hi--with-page
    ;; Arrange
    (zettel-workspace-held-ingress-write "ws-one" (zettel-workspace-test--user-said "a") :user-sent "k-1")
    ;; Act
    (zettel-workspace-held-ingress-write "ws-one" (zettel-workspace-test--user-said "b") :user-sent "k-2")
    ;; Assert
    (should (equal (zettel-workspace-test-hi--keys (cdar pushed)) '("k-1" "k-2")))))

(ert-deftest zettel-workspace-held-ingress-an-unchanged-list-is-not-handed-again ()
  "A re-count that finds the same keys hands the page nothing."
  (zettel-workspace-test-hi--with-page
    ;; Arrange
    (zettel-workspace-held-ingress-write "ws-one" (zettel-workspace-test--user-said "a") :user-sent "k-1")
    ;; Act
    (zettel-workspace-held-ingress-refresh "ws-one")
    ;; Assert
    (should (= (length pushed) 1))))

(ert-deftest zettel-workspace-held-ingress-host-push-hands-the-page-the-empty-list ()
  "The daemon removes the entry, then pushes; the page is handed none."
  (zettel-workspace-test-hi--with-page
    ;; Arrange
    (let ((path (zettel-workspace-held-ingress-write "ws-one" (zettel-workspace-test--user-said "a") :user-sent "k-1")))
      (delete-file path)
      ;; Act
      (run-hook-with-args 'zettel-workspace-host-update-functions "ws-one" nil)
      ;; Assert
      (should (equal (cdar pushed) [])))))

(ert-deftest zettel-workspace-held-ingress-host-push-clears-a-page-with-no-composer ()
  "A workspace whose page was handed entries is re-counted with no composer."
  (zettel-workspace-test-hi--with-page
    ;; Arrange
    (let ((path (zettel-workspace-held-ingress-write "ws-two" (zettel-workspace-test--user-said "a") :user-sent "k-1")))
      (delete-file path)
      ;; Act
      (run-hook-with-args 'zettel-workspace-host-update-functions "ws-two" nil)
      ;; Assert
      (should (equal (car pushed) (cons "ws-two" []))))))

(ert-deftest zettel-workspace-held-ingress-an-unreadable-entry-is-an-error-and-left-out ()
  "An entry that is not JSON is recorded as an ERROR naming it, and not handed."
  (zettel-workspace-test-hi--with-page
    ;; Arrange
    (let ((path (zettel-workspace-held-ingress-write "ws-one" (zettel-workspace-test--user-said "a") :user-sent "k-1"))
          (errors nil))
      (with-temp-file path (insert "not json"))
      (clrhash zettel-workspace--held-ingress-pushed)
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace-held-ingress-refresh "ws-one"))
      ;; Assert
      (should (equal (cdar pushed) []))
      (should (string-match-p "elisp.held-ingress.entry-unreadable ws=ws-one file=.*k-1" (car errors))))))

(ert-deftest zettel-workspace-held-ingress-an-entry-gone-before-it-is-read-is-no-error ()
  "An entry the daemon took between the listing and the read is skipped quietly."
  (zettel-workspace-test-hi--with
    ;; Arrange
    (let ((errors nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (let ((view (zettel-workspace-held-ingress--entry-view
                     "ws-one" (expand-file-name "held_20261020T151802.1_abc_k-9.json" (zettel-workspace-held-ingress-dir)))))
          ;; Assert
          (should-not view)
          (should-not errors))))))

(ert-deftest zettel-workspace-held-ingress-entry-key-reads-the-name ()
  "The key is the last part of an entry's name."
  (should (equal (zettel-workspace-held-ingress--entry-key "/d/held_20261020T151802.227_738017fe_bfe304a8-ef.json")
                 "bfe304a8-ef"))
  (should-error (zettel-workspace-held-ingress--entry-key "/d/notes.txt")))

(ert-deftest zettel-workspace-held-ingress-fixture-removes-its-project-directories ()
  "The fixture's two project directories are gone once it exits."
  ;; Arrange
  (let (dirs)
    ;; Act
    (zettel-workspace-test-hi--with
      (setq dirs (list (zettel-workspace--ws-get "ws-one" :project-dir)
                       (zettel-workspace--ws-get "ws-two" :project-dir))))
    ;; Assert
    (should (equal (mapcar #'file-exists-p dirs) '(nil nil)))))

(provide 'test-held-ingress)

;;; test-held-ingress.el ends here
