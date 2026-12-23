;;; test-integration-composer.el --- Integration: input.el against the fake daemon -*- lexical-binding: t; -*-

;;; Commentary:

;; Scenario 12 of elisp-fanout.md §14, plus the two REQUIRED request facts
;; landing 2 and the origin increment added: every Emacs submit carries its
;; own `workspace' ref and its send site's `PromptOrigin', and pasted images
;; travel as `ImageBlock{path}'.
;;
;; The ROOT composer is HOST-NATIVE (R7): the webview runs composer-less, so
;; this is the one place a root prompt is authored, and PROMPT COMPOSITION IS
;; FREE — the metaprompt prepend and the prefix/postfix variants happen BEFORE
;; submission.  "Verbatim" means no post-submission rewriting.

;;; Code:

(require 'ert)
(require 'cl-lib)

(load (expand-file-name "test-integration-helpers.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

;; Production names this suite depends on (input.el and prompt-queue.el, §10;
;; host.el, §7).
(declare-function zettel-workspace--send "input")
(declare-function zettel-workspace--prepare-input "input")
(declare-function zettel-workspace--meta-wrap "prompts")
(declare-function zettel-workspace-queue-deferred-prompt "prompt-queue")
;; NAME NOT IN THE SPEC (surfaced to the teamlead): §10 says clipboard-image.el
;; "registers the file as an attached ImageBlock{path, media_type} on the input
;; buffer" but names no function for it.  The suite calls it by this name.
(declare-function zettel-workspace-input-attach-image "clipboard-image")
(declare-function zettel-workspace-host-register "host")
(declare-function zettel-workspace-host-subscribe "host")
(declare-function zettel-workspace-host-unsubscribe "host")
(declare-function zettel-workspace-host-composer-gate "host")
(declare-function zettel-workspace-host-ref "host")
(declare-function zettel-workspace-host-forget "host")
(declare-function zettel-workspace-connect-open "connect")
(declare-function zettel-workspace-connect-close "connect")
(declare-function zettel-workspace--ws-put "workspace")
(declare-function zettel-workspace-input-mode "input")
(declare-function zettel-workspace-input-attachments "input")
(declare-function zettel-workspace-send-with-postfix "input")
(declare-function zettel-workspace-send-with-prefix "input")
(declare-function zettel-workspace--input-waiting "input")
(declare-function zettel-workspace-link-up-p "daemon-link")
(defvar zettel-workspace-send-posthooks)
(defvar zettel-workspace-host-update-functions)
(defvar zettel-workspace-send-postfix)
(defvar zettel-workspace-send-prefix)
(declare-function zettel-workspace--read-input-buffer "input")
(defvar zettel-workspace--image-marker-text)

;;;; ---- Fixtures ----

(defconst zettel-workspace-itest-composer--ws "itest-composer-ws"
  "The Doom workspace name this suite composes into.")

(defconst zettel-workspace-itest-composer--dir
  (zettel-workspace-itest--fixture-dir "composer-ws")
  "The workspace directory registered for the composer's workspace.")

(defun zettel-workspace-itest-composer--live (composer)
  "Return a HostWorkspace alist whose live session carries COMPOSER's arm."
  `((existing . ((id . ((value . "host-session-1")))
                 (live . ((generation . ((value . "gen-1")))
                          (shimAttached . t)
                          (claude . ((sessionId . "vendor-1")
                                     (configDir . "/home/itest/.claude")))
                          (backfill . ((done . ())))
                          (,composer . ())))))
    (naming . ()) (composerEntries . ())))

(defconst zettel-workspace-itest-composer--gate-keywords
  '((open . :open) (merging . :merging) (draining . :draining)
    (restarting . :restarting))
  "Map a composer arm's protojson key symbol to its gate keyword.
The wire spellings a scenario passes to
`zettel-workspace-itest-composer--with-composer' are the same protojson keys
`zettel-workspace-itest-composer--live' embeds.")

(defmacro zettel-workspace-itest-composer--with-composer (daemon gate ref &rest body)
  "Register, subscribe and gate the composer's workspace on DAEMON, run BODY.
GATE is the composer arm's protojson key symbol; REF is bound to the
minted WorkspaceRef.  The host push is what sets the gate — the RESOLVED
ARM IS THE GATE, so a test never sets one directly.

The fixture workspace name is a single constant shared by every test in
this suite, and `zettel-workspace-host--by-name' is a global table this macro
does not own, so it forgets any prior entry first and then waits for the
SPECIFIC gate this push asked for (not merely \"no longer :unknown\") --
otherwise a stale non-:unknown gate left by an earlier test could satisfy
the wait before this scenario's own push has actually been delivered."
  (declare (indent 3) (debug (form form symbolp body)))
  `(let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address ,daemon)))
         (zettel-workspace-send-posthooks nil))
     (unwind-protect
         (let ((,ref nil))
           (zettel-workspace--ws-put zettel-workspace-itest-composer--ws
                               :project-dir zettel-workspace-itest-composer--dir)
           (ignore-errors (zettel-workspace-host-forget zettel-workspace-itest-composer--ws))
           (zettel-workspace-host-register
            conn zettel-workspace-itest-composer--dir
            (lambda (minted) (setq ,ref minted)))
           (zettel-workspace-itest--wait-until (lambda () ,ref) nil
                                         "RegisterWorkspace to answer")
           (zettel-workspace-host-subscribe conn zettel-workspace-itest-composer--ws ,ref)
           (zettel-workspace-itest--await-subscriber ,daemon "host" (plist-get ,ref :id))
           (zettel-workspace-itest--push
            ,daemon "host"
            `((host . ,(zettel-workspace-itest-composer--live ,gate)))
            (plist-get ,ref :id))
           (zettel-workspace-itest--wait-until
            (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-composer--ws)
                           (cdr (assq ,gate zettel-workspace-itest-composer--gate-keywords))))
            nil (format "the %s composer gate" ,gate))
           ,@body)
       (ignore-errors (zettel-workspace-host-unsubscribe zettel-workspace-itest-composer--ws))
       (zettel-workspace-connect-close conn))))

(defun zettel-workspace-itest-composer--submit-body (daemon &optional index)
  "Return DAEMON's recorded SubmitPrompt body at INDEX (default 0)."
  (nth (or index 0) (zettel-workspace-itest--call-bodies daemon "SubmitPrompt")))

(defun zettel-workspace-itest-composer--text-blocks (body)
  "Return the TextBlock texts of a recorded SubmitPrompt BODY, in order."
  (let ((blocks (zettel-workspace-itest--body-field body 'said 'content 'blocks)))
    (delq nil (mapcar (lambda (block)
                        (zettel-workspace-itest--body-field block 'text 'text))
                      blocks))))

(defun zettel-workspace-itest-composer--image-paths (body)
  "Return the ImageBlock paths of a recorded SubmitPrompt BODY, in order."
  (let ((blocks (zettel-workspace-itest--body-field body 'said 'content 'blocks)))
    (delq nil (mapcar (lambda (block)
                        (zettel-workspace-itest--body-field block 'image 'path 'path))
                      blocks))))

(defun zettel-workspace-itest-composer--image (name)
  "Write a pasted image NAME into the fixture workspace and return its path.
A real file: the composer refuses to send an image whose file is gone."
  (let ((path (expand-file-name (concat ".claude/emacs/images/" name)
                                zettel-workspace-itest-composer--dir)))
    (make-directory (file-name-directory path) t)
    (with-temp-file path (insert "image-bytes"))
    path))

(defun zettel-workspace-itest-composer--make-buffer (ws text)
  "Create a live `zettel-workspace-input-mode' buffer for WS containing TEXT.
Registers it as WS's `:input-buffer' and returns it; the caller kills it
and clears the registration on the way out."
  (let ((buf (generate-new-buffer (format " *zettel-workspace-itest-composer-%s*" ws))))
    (with-current-buffer buf
      (setq-local zettel-workspace--owning-workspace ws)
      (zettel-workspace-input-mode)
      (insert text))
    (zettel-workspace--ws-put ws :input-buffer buf)
    buf))

(defun zettel-workspace-itest-composer--kill-buffer (ws buf)
  "Unregister WS's `:input-buffer' and kill BUF."
  (zettel-workspace--ws-put ws :input-buffer nil)
  (when (buffer-live-p buf) (kill-buffer buf)))

(defun zettel-workspace-itest-composer--restart-on-same-dir (daemon)
  "Stop DAEMON, keeping its state dir, and start a fresh instance there.
Mirrors a real daemon restart: the same `ZETTEL_STATE_DIR' gets a new
`daemon.addr', which is what a link's own reconnect follows in production."
  (let ((dir (zettel-workspace-itest-daemon-state-dir daemon)))
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--start-daemon dir)))

(defun zettel-workspace-itest-composer--reattach (successor)
  "Re-register and re-subscribe the fixture workspace on SUCCESSOR.
Returns (CONN . REF).  RegisterWorkspace is idempotent by dir, so REF's id
is the one the original daemon minted -- the real reconnect path host.el
drives on link-up.  Pushes no host state; the caller decides the gate."
  (let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address successor)))
        (ref nil))
    (zettel-workspace-host-register conn zettel-workspace-itest-composer--dir
                              (lambda (minted) (setq ref minted)))
    (zettel-workspace-itest--wait-until (lambda () ref) nil
                                  "RegisterWorkspace on the successor to answer")
    (zettel-workspace-host-subscribe conn zettel-workspace-itest-composer--ws ref)
    (zettel-workspace-itest--await-subscriber successor "host" (plist-get ref :id))
    (cons conn ref)))

;;;; ---- The durable held-prompt ingress ----

(declare-function zettel-workspace-held-ingress-entries "held-ingress" (ws))

(defun zettel-workspace-itest-composer--held-entries (ws)
  "Return WS's held-prompt ingress entries as parsed alists, oldest first.
The files are read from the scenario's own `ZETTEL_STATE_DIR', exactly
where the daemon's ingress sweeps them."
  (mapcar (lambda (path)
            (with-temp-buffer
              (let ((coding-system-for-read 'utf-8))
                (insert-file-contents path))
              (json-parse-buffer :object-type 'alist)))
          (zettel-workspace-held-ingress-entries ws)))

(defun zettel-workspace-itest-composer--held-text (entry)
  "Return the first text block of ENTRY's said."
  (alist-get 'text (alist-get 'text (aref (alist-get 'blocks (alist-get 'content (alist-get 'said entry))) 0))))

;;;; ---- Reading the fixture workspace's OWN log ----
;;
;; Once the fixture workspace has a registered `:project-dir', input.el and
;; host.el's WS-scoped records route to that workspace's OWN sink
;; (`zettel-workspace--workspace-emacs-log-target', a target file symlinked at
;; `<project-dir>/.claude/emacs/emacs.log') rather than to the daemon's
;; global JSONL `zettel-workspace-itest--log-records' reads.  A log assertion
;; about one of THIS suite's send sites must therefore read both.

(defun zettel-workspace-itest-composer--workspace-log-path ()
  "Absolute path of the fixture workspace's own log symlink."
  (expand-file-name ".claude/emacs/emacs.log" zettel-workspace-itest-composer--dir))

(defun zettel-workspace-itest-composer--workspace-log-records ()
  "Return the parsed JSONL records from the fixture workspace's own log.
A malformed final line is skipped, exactly like
`zettel-workspace-itest--log-records'."
  (let ((path (zettel-workspace-itest-composer--workspace-log-path))
        (records nil))
    (when (file-exists-p path)
      (with-temp-buffer
        (insert-file-contents path)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (string-trim (buffer-substring (line-beginning-position)
                                                      (line-end-position)))))
            (unless (string-empty-p line)
              (condition-case nil
                  (push (json-parse-string line :object-type 'alist :array-type 'list
                                           :null-object :null :false-object :false)
                        records)
                (error nil))))
          (forward-line 1))))
    (nreverse records)))

(defun zettel-workspace-itest-composer--log-entries (daemon operation &optional level)
  "Return every OPERATION (at LEVEL) record for the fixture ws, either sink."
  (append (zettel-workspace-itest--log-entries daemon operation level)
          (seq-filter
           (lambda (record)
             (and (zettel-workspace-itest--operation-matches-p
                   (or (alist-get 'operation record) "") operation)
                  (or (null level) (equal (alist-get 'level record) level))))
           (zettel-workspace-itest-composer--workspace-log-records))))

(defun zettel-workspace-itest-composer--logged-p (daemon operation &optional level)
  "Return non-nil when OPERATION (at LEVEL) was logged, either sink."
  (consp (zettel-workspace-itest-composer--log-entries daemon operation level)))

(defun zettel-workspace-itest-composer--await-log (daemon operation &optional level)
  "Block until OPERATION (at LEVEL) is logged, in either sink the fixture ws uses."
  (zettel-workspace-itest--wait-until
   (lambda () (zettel-workspace-itest-composer--logged-p daemon operation level))
   nil (format "the production log to carry %s%s" operation
               (if level (format " at %s" level) ""))))

(defun zettel-workspace-itest-composer--log-names-arm-p (daemon operation arm-string &optional level)
  "Return non-nil when DAEMON's OPERATION log entry's context names ARM-STRING.
LEVEL is the entry's level, \"info\" when nil.  The context holds each of
the record's named values under its own name, so any string value naming
ARM-STRING answers."
  (seq-some (lambda (value) (string-match-p (regexp-quote arm-string) value))
            (zettel-workspace-itest--context-strings
             (zettel-workspace-itest-composer--log-entries daemon operation (or level "info")))))

;;;; ---- The three REQUIRED request facts ----

(ert-deftest zettel-workspace-itest-composer-submit-carries-the-workspace-ref ()
  "Every Emacs submit carries `workspace', echoed from registration.
SubmitPromptRequest.workspace is REQUIRED (landing 2); the ref is the
daemon-minted echo token, never built from a path."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      ;; Act.
      (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
      (zettel-workspace-itest--await-call daemon "SubmitPrompt")
      ;; Assert.
      (let ((body (zettel-workspace-itest-composer--submit-body daemon)))
        (should (equal (zettel-workspace-itest--body-field body 'workspace 'id)
                       (plist-get ref :id)))
        (should (equal (zettel-workspace-itest--body-field body 'workspace 'dir)
                       (plist-get ref :dir)))))))

(ert-deftest zettel-workspace-itest-composer-submit-omits-the-feed ()
  "The ROOT composer leaves `feed' unset.
`feed' is optional and names a SUB-feed; per-bubble composers stay in the
webapp (R7), so a host submit must carry no feed at all."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; Act.
      (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
      (zettel-workspace-itest--await-call daemon "SubmitPrompt")
      ;; Assert: absence, not an empty value — PRESENCE, NEVER SENTINELS.
      (let ((body (zettel-workspace-itest-composer--submit-body daemon)))
        (should (null (assq 'feed body)))))))

(defconst zettel-workspace-itest-composer--uuid-v4-regexp
  "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'"
  "Exact shape of an RFC 4122 v4 UUID as `zettel-workspace--uuid' mints it.")

(ert-deftest zettel-workspace-itest-composer-submit-carries-a-fresh-idempotency-key ()
  "Each submit mints its own idempotency key, shaped as an RFC 4122 v4 UUID.
Two submits sharing a key would let the daemon collapse them into one; a
key of the wrong SHAPE (finding 65) would mean `zettel-workspace--uuid' stopped
setting the version/variant nibbles it documents."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; Act.
      (zettel-workspace--send :user-sent "first" zettel-workspace-itest-composer--ws)
      (zettel-workspace-itest--await-call daemon "SubmitPrompt" 1)
      (zettel-workspace--send :user-sent "second" zettel-workspace-itest-composer--ws)
      (zettel-workspace-itest--await-call daemon "SubmitPrompt" 2)
      ;; Assert.
      (let ((first (zettel-workspace-itest--body-field
                    (zettel-workspace-itest-composer--submit-body daemon 0) 'idempotencyKey))
            (second (zettel-workspace-itest--body-field
                     (zettel-workspace-itest-composer--submit-body daemon 1) 'idempotencyKey)))
        (should first)
        (should-not (equal first second))
        ;; "`(zettel-workspace--uuid)' (RFC 4122 v4 from `random')" -- shape, not
        ;; just inequality.
        (should (string-match-p zettel-workspace-itest-composer--uuid-v4-regexp first))
        (should (string-match-p zettel-workspace-itest-composer--uuid-v4-regexp second))))))

(ert-deftest zettel-workspace-itest-composer-submit-carries-its-send-sites-origin ()
  "Each send site sends its OWN PromptOrigin, and never UNSPECIFIED.
SubmitPromptRequest.origin is REQUIRED (E1 resolved); the fake refuses
UNSPECIFIED, so a site that forgot its origin cannot pass."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; Act.
      (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
      (zettel-workspace-itest--await-call daemon "SubmitPrompt")
      ;; Assert.
      (let ((origin (zettel-workspace-itest--body-field
                     (zettel-workspace-itest-composer--submit-body daemon) 'origin)))
        (should (equal origin "PROMPT_ORIGIN_USER_SENT"))))))

(ert-deftest zettel-workspace-itest-composer-metaprompt-site-sends-its-own-origin ()
  "The metaprompt variant sends PROMPT_ORIGIN_USER_SENT_WITH_METAPROMPT.
The origins exist so the daemon can tell WHICH send site authored a
prompt; a shared origin across sites would erase that."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; Act.
      (zettel-workspace--send :user-sent-with-metaprompt "run the tests"
                        zettel-workspace-itest-composer--ws)
      (zettel-workspace-itest--await-call daemon "SubmitPrompt")
      ;; Assert.
      (let ((origin (zettel-workspace-itest--body-field
                     (zettel-workspace-itest-composer--submit-body daemon) 'origin)))
        (should (equal origin "PROMPT_ORIGIN_USER_SENT_WITH_METAPROMPT"))))))

(ert-deftest zettel-workspace-itest-composer-deferred-drain-sends-its-own-origin ()
  "A drained deferred prompt sends PROMPT_ORIGIN_DEFERRED_PROMPT.
The drain is a distinct send site: the user's intent was authored earlier
and delivered now, and the daemon is told so."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; Act.
      (zettel-workspace--send :deferred-prompt "run the tests"
                        zettel-workspace-itest-composer--ws)
      (zettel-workspace-itest--await-call daemon "SubmitPrompt")
      ;; Assert.
      (let ((origin (zettel-workspace-itest--body-field
                     (zettel-workspace-itest-composer--submit-body daemon) 'origin)))
        (should (equal origin "PROMPT_ORIGIN_DEFERRED_PROMPT"))))))

;;;; ---- Finding 56: every remaining send site's own origin ----
;;
;; §10 "Sites: user-sent, user-sent-and-hide, user-sent-with-metaprompt,
;; user-sent-with-postfix, user-sent-with-prefix, metaprompt-read,
;; command-diff-analysis, command-explain-context, command-explain-prompt,
;; command-update-pr, command-rebase, command-create-or-update-pr,
;; deferred-prompt."  user-sent, user-sent-with-metaprompt and
;; deferred-prompt are pinned above; every other site is table-driven here,
;; one deftest per site (the suite does not already thread a dolist through
;; a single deftest, so each row stays its own test).

(defmacro zettel-workspace-itest-composer--deftest-origin (name origin-keyword wire-string)
  "Define a deftest NAME asserting ORIGIN-KEYWORD encodes as WIRE-STRING."
  (declare (indent 2))
  `(ert-deftest ,name ()
     ,(format "The %S send site sends %s.
Every Emacs send site has EXACTLY ONE production origin; a site that sent
the wrong value would silently mismark a stored turn's editor situation."
              origin-keyword wire-string)
     ;; Arrange.
     (zettel-workspace-itest--with-fake-daemon daemon
       (zettel-workspace-itest-composer--with-composer daemon 'open ref
         (ignore ref)
         ;; Act.
         (zettel-workspace--send ,origin-keyword "run the tests" zettel-workspace-itest-composer--ws)
         (zettel-workspace-itest--await-call daemon "SubmitPrompt")
         ;; Assert.
         (let ((origin (zettel-workspace-itest--body-field
                        (zettel-workspace-itest-composer--submit-body daemon) 'origin)))
           (should (equal origin ,wire-string)))))))

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-user-sent-and-hide-site-sends-its-own-origin
  :user-sent-and-hide "PROMPT_ORIGIN_USER_SENT_AND_HIDE")

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-user-sent-with-postfix-site-sends-its-own-origin
  :user-sent-with-postfix "PROMPT_ORIGIN_USER_SENT_WITH_POSTFIX")

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-user-sent-with-prefix-site-sends-its-own-origin
  :user-sent-with-prefix "PROMPT_ORIGIN_USER_SENT_WITH_PREFIX")

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-metaprompt-read-site-sends-its-own-origin
  :metaprompt-read "PROMPT_ORIGIN_METAPROMPT_READ")

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-command-diff-analysis-site-sends-its-own-origin
  :command-diff-analysis "PROMPT_ORIGIN_COMMAND_DIFF_ANALYSIS")

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-command-explain-context-site-sends-its-own-origin
  :command-explain-context "PROMPT_ORIGIN_COMMAND_EXPLAIN_CONTEXT")

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-command-explain-prompt-site-sends-its-own-origin
  :command-explain-prompt "PROMPT_ORIGIN_COMMAND_EXPLAIN_PROMPT")

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-command-thread-background-site-sends-its-own-origin
  :command-thread-background "PROMPT_ORIGIN_COMMAND_THREAD_BACKGROUND")

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-command-terminal-output-site-sends-its-own-origin
  :command-terminal-output "PROMPT_ORIGIN_COMMAND_TERMINAL_OUTPUT")

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-command-update-pr-site-sends-its-own-origin
  :command-update-pr "PROMPT_ORIGIN_COMMAND_UPDATE_PR")

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-command-rebase-site-sends-its-own-origin
  :command-rebase "PROMPT_ORIGIN_COMMAND_REBASE")

(zettel-workspace-itest-composer--deftest-origin
    zettel-workspace-itest-composer-command-create-or-update-pr-site-sends-its-own-origin
  :command-create-or-update-pr "PROMPT_ORIGIN_COMMAND_CREATE_OR_UPDATE_PR")

;;;; ---- Scenario 12: composition and outcomes ----

(ert-deftest zettel-workspace-itest-composer-text-becomes-a-user-said-text-block ()
  "The composer's text crosses as UserSaid content with one TextBlock.
UserSaid → UserContent → UserContentBlock{text} is the whole shape; the
daemon strips the sentinel-marked metaprompt spans from the DRAWN row,
never from what was submitted."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; Act.
      (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
      (zettel-workspace-itest--await-call daemon "SubmitPrompt")
      ;; Assert.
      (let ((texts (zettel-workspace-itest-composer--text-blocks
                    (zettel-workspace-itest-composer--submit-body daemon))))
        (should (equal 1 (length texts)))
        (should (string-match-p "run the tests" (car texts)))))))

(ert-deftest zettel-workspace-itest-composer-metaprompt-markers-ride-the-text ()
  "The metaprompt prepend is submitted as part of the text, markers and all.
PROMPT COMPOSITION IS FREE before submission; the sentinel markers are
how the daemon knows which span to hide when it DRAWS the row."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((prepared (zettel-workspace--prepare-input
                       zettel-workspace-itest-composer--ws "run the tests" t)))
        ;; Act.
        (zettel-workspace--send :user-sent-with-metaprompt prepared
                          zettel-workspace-itest-composer--ws)
        (zettel-workspace-itest--await-call daemon "SubmitPrompt")
        ;; Assert: what is submitted is what was composed, unrewritten.
        (let ((texts (zettel-workspace-itest-composer--text-blocks
                      (zettel-workspace-itest-composer--submit-body daemon))))
          (should (equal (car texts) prepared)))))))

(ert-deftest zettel-workspace-itest-composer-postfix-site-sends-composed-text-and-origin ()
  "`zettel-workspace-send-with-postfix' submits raw+postfix under its own origin.
Scenario 12 \"prefix/postfix\": PROMPT COMPOSITION IS FREE, so what is
submitted is the raw text with `zettel-workspace-send-postfix' appended -- and
`zettel-workspace-send-with-postfix' is the ONE production site for
PROMPT_ORIGIN_USER_SENT_WITH_POSTFIX."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "run the tests")))
        (unwind-protect
            (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                       (lambda () zettel-workspace-itest-composer--ws))
                      ((symbol-function 'zettel-workspace--ws-current-log-name)
                       (lambda () zettel-workspace-itest-composer--ws)))
              ;; Act.
              (zettel-workspace-send-with-postfix)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (let* ((body (zettel-workspace-itest-composer--submit-body daemon))
                     (texts (zettel-workspace-itest-composer--text-blocks body)))
                (should (equal (car texts)
                               (concat "run the tests" zettel-workspace-send-postfix)))
                (should (equal (zettel-workspace-itest--body-field body 'origin)
                               "PROMPT_ORIGIN_USER_SENT_WITH_POSTFIX"))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-prefix-site-sends-composed-text-and-origin ()
  "`zettel-workspace-send-with-prefix' submits prefix+raw under its own origin.
Scenario 12 \"prefix/postfix\": the composed text is
`zettel-workspace-send-prefix'
prepended to the raw input, submitted verbatim, under
PROMPT_ORIGIN_USER_SENT_WITH_PREFIX -- its ONE production site."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "run the tests")))
        (unwind-protect
            (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                       (lambda () zettel-workspace-itest-composer--ws))
                      ((symbol-function 'zettel-workspace--ws-current-log-name)
                       (lambda () zettel-workspace-itest-composer--ws)))
              ;; Act.
              (zettel-workspace-send-with-prefix)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (let* ((body (zettel-workspace-itest-composer--submit-body daemon))
                     (texts (zettel-workspace-itest-composer--text-blocks body)))
                (should (equal (car texts)
                               (concat zettel-workspace-send-prefix "run the tests")))
                (should (equal (zettel-workspace-itest--body-field body 'origin)
                               "PROMPT_ORIGIN_USER_SENT_WITH_PREFIX"))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-attached-image-travels-as-a-path-block ()
  "A pasted image travels as `ImageBlock{path}' beside the text.
Ruled at kickoff: pasted images travel as ImageBlock{path}; the composer
holds each one as a character of its own text."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((image (zettel-workspace-itest-composer--image "pasted.png"))
            (buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "look at this")))
        (unwind-protect
            (progn
              ;; Act.
              (with-current-buffer buf (zettel-workspace-input-attach-image image "image/png"))
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (let ((body (zettel-workspace-itest-composer--submit-body daemon)))
                (should (equal (zettel-workspace-itest-composer--image-paths body) (list image)))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-attached-image-carries-its-media-type ()
  "An ImageBlock carries its `media_type' beside the location oneof.
`media_type' is a sibling of the oneof, not part of it: the location says
WHERE the bytes are, the media type says WHAT they are."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((image (zettel-workspace-itest-composer--image "pasted.png"))
            (buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "look at this")))
        (unwind-protect
            (progn
              ;; Act.
              (with-current-buffer buf (zettel-workspace-input-attach-image image "image/png"))
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (let* ((body (zettel-workspace-itest-composer--submit-body daemon))
                     (blocks (zettel-workspace-itest--body-field body 'said 'content 'blocks))
                     (image-block (seq-find (lambda (block) (assq 'image block)) blocks)))
                (should (equal (zettel-workspace-itest--body-field image-block 'image 'mediaType)
                               "image/png"))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-attachments-clear-after-a-successful-turn-send ()
  "Images clear with the composer on a `turn' send: the NEXT send has none.
A second submit that still carried the first image would resend it twice."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((image (zettel-workspace-itest-composer--image "pasted.png"))
            (buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "look at this")))
        (unwind-protect
            (progn
              ;; Act: first send, with the attachment.
              (with-current-buffer buf (zettel-workspace-input-attach-image image "image/png"))
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt" 1)
              (should (equal (zettel-workspace-itest-composer--image-paths
                              (zettel-workspace-itest-composer--submit-body daemon 0))
                             (list image)))
              ;; The wait is for the observable consequence -- the composer
              ;; holding no image -- not for the request landing.
              (zettel-workspace-itest--wait-until
               (lambda () (null (zettel-workspace-input-attachments zettel-workspace-itest-composer--ws)))
               nil "the first send's images to clear")
              ;; Act: second send, nothing newly attached.
              (with-current-buffer buf (insert "and this"))
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt" 2)
              ;; Assert: no image block travels a second time.
              (should (null (zettel-workspace-itest-composer--image-paths
                             (zettel-workspace-itest-composer--submit-body daemon 1)))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-attachments-survive-a-merging-refusal ()
  "A `merging' refusal must not lose the image: it was never delivered.
A refused submission that dropped the image would silently lose it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "SubmitPrompt" '((error . ((merging . ())))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((image (zettel-workspace-itest-composer--image "pasted.png"))
            (buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "look at this")))
        (unwind-protect
            (progn
              ;; Act.
              (with-current-buffer buf (zettel-workspace-input-attach-image image "image/png"))
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              (zettel-workspace-itest-composer--await-log daemon "elisp.input.refused-merging" "warn")
              ;; Assert: the attachment SURVIVES the refusal.
              (should (equal (zettel-workspace-input-attachments zettel-workspace-itest-composer--ws)
                             (list (list :path image :media-type "image/png")))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-two-images-travel-text-first-then-images-in-order ()
  "Two attached images travel as the text block, then each image in order.
§10: blocks are \"the text block(s) plus one ... image block per image\",
in the order the person composed them -- attach order, not reverse."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let* ((first (zettel-workspace-itest-composer--image "first.png"))
             (second (zettel-workspace-itest-composer--image "second.jpg"))
             (buf (zettel-workspace-itest-composer--make-buffer
                   zettel-workspace-itest-composer--ws "compare these")))
        (unwind-protect
            (progn
              ;; Act.
              (with-current-buffer buf
                (zettel-workspace-input-attach-image first "image/png")
                (zettel-workspace-input-attach-image second "image/jpeg"))
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert: block order is text, then image, then image.
              (let* ((body (zettel-workspace-itest-composer--submit-body daemon))
                     (blocks (zettel-workspace-itest--body-field body 'said 'content 'blocks)))
                (should (equal (mapcar #'caar blocks) '(text image image)))
                (should (equal (zettel-workspace-itest--body-field (nth 1 blocks) 'image 'path 'path)
                               first))
                (should (equal (zettel-workspace-itest--body-field (nth 1 blocks) 'image 'mediaType)
                               "image/png"))
                (should (equal (zettel-workspace-itest--body-field (nth 2 blocks) 'image 'path 'path)
                               second))
                (should (equal (zettel-workspace-itest--body-field (nth 2 blocks) 'image 'mediaType)
                               "image/jpeg"))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-images-travel-in-their-place-among-the-words ()
  "Images pasted between words reach the daemon in their places among them."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let* ((first (zettel-workspace-itest-composer--image "first.png"))
             (second (zettel-workspace-itest-composer--image "second.png"))
             (buf (zettel-workspace-itest-composer--make-buffer
                   zettel-workspace-itest-composer--ws "this ")))
        (unwind-protect
            (progn
              ;; Act.
              (with-current-buffer buf
                (zettel-workspace-input-attach-image first "image/png")
                (insert " versus ")
                (zettel-workspace-input-attach-image second "image/png")
                (insert " which is better?"))
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (let* ((body (zettel-workspace-itest-composer--submit-body daemon))
                     (blocks (zettel-workspace-itest--body-field body 'said 'content 'blocks)))
                (should (equal (mapcar #'caar blocks) '(text image text image text)))
                (should (equal (zettel-workspace-itest-composer--text-blocks body)
                               '("this " " versus " " which is better?")))
                (should (equal (zettel-workspace-itest-composer--image-paths body)
                               (list first second)))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-success-turn-runs-the-send-posthooks ()
  "A `turn' outcome clears the input, pushes history, and runs the posthooks.
§10: success `:turn' -> \"clear the input, push history, run
`zettel-workspace-send-posthooks'\"; `turn' is the only outcome that means
\"something to await\"."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((ran nil)
            (buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "run the tests")))
        (unwind-protect
            (progn
              (setq zettel-workspace-send-posthooks
                    (list (cons "" (lambda (_ws _raw) (push t ran)))))
              ;; Act.
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              ;; Assert.
              (zettel-workspace-itest--wait-until (lambda () ran) nil "the send posthooks")
              (should ran)
              ;; Assert: the input is EMPTY, not merely different.
              (should (equal (with-current-buffer buf (buffer-string)) ""))
              ;; Assert: history's newest entry is the sent text.
              (should (equal (car (buffer-local-value 'zettel-workspace--input-history buf))
                             "run the tests")))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-command-refused-is-answered-not-awaited ()
  "`command_refused' means \"answered, nothing to await\": input clears, logged.
Both non-turn success arms mean that; the webapp draws the refusal card,
and Emacs clears the input and logs the arm."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script
     daemon "SubmitPrompt"
     '((success . ((commandRefused . ((command . "/agents")))))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "/agents")))
        (unwind-protect
            (progn
              ;; Act.
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (zettel-workspace-itest-composer--await-log daemon "elisp.input.command-answered" "info")
              (should (zettel-workspace-itest-composer--logged-p daemon "elisp.input.command-answered" "info"))
              ;; Assert: the input is cleared.
              (zettel-workspace-itest--wait-until
               (lambda () (equal (with-current-buffer buf (buffer-string)) ""))
               nil "the composer to clear")
              (should (equal (with-current-buffer buf (buffer-string)) ""))
              ;; Assert: the log context names the answered ARM.
              (should (zettel-workspace-itest-composer--log-names-arm-p
                       daemon "elisp.input.command-answered" ":command-refused")))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-command-panel-is-answered-not-awaited ()
  "`command_panel' is the other \"answered, nothing to await\" arm.
Q3 stands unruled, so Emacs IGNORES the panel payload itself and only
clears the input; the webapp draws panels from its own dev composer."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script
     daemon "SubmitPrompt"
     '((success . ((commandPanel . ((status . ())))))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "/status")))
        (unwind-protect
            (progn
              ;; Act.
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (zettel-workspace-itest-composer--await-log daemon "elisp.input.command-answered" "info")
              (should (zettel-workspace-itest-composer--logged-p daemon "elisp.input.command-answered" "info"))
              ;; Assert: the input is cleared.
              (zettel-workspace-itest--wait-until
               (lambda () (equal (with-current-buffer buf (buffer-string)) ""))
               nil "the composer to clear")
              (should (equal (with-current-buffer buf (buffer-string)) ""))
              ;; Assert: the log context names the answered ARM.
              (should (zettel-workspace-itest-composer--log-names-arm-p
                       daemon "elisp.input.command-answered" ":command-panel")))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-command-acted-is-answered-not-awaited ()
  "`command_acted' is the third \"answered, nothing to await\" arm.
The daemon recognized a session-acting command and queued the act; the
visible effect arrives on the component streams, so Emacs's whole reaction
is to clear the input and log which arm answered."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script
     daemon "SubmitPrompt"
     '((success . ((commandActed . ())))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "/model opus")))
        (unwind-protect
            (progn
              ;; Act.
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (zettel-workspace-itest-composer--await-log daemon "elisp.input.command-answered" "info")
              (should (zettel-workspace-itest-composer--logged-p daemon "elisp.input.command-answered" "info"))
              ;; Assert: the input is cleared.
              (zettel-workspace-itest--wait-until
               (lambda () (equal (with-current-buffer buf (buffer-string)) ""))
               nil "the composer to clear")
              (should (equal (with-current-buffer buf (buffer-string)) ""))
              ;; Assert: the log context names the answered ARM.
              (should (zettel-workspace-itest-composer--log-names-arm-p
                       daemon "elisp.input.command-answered" ":command-acted")))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-ask-answered-is-answered-not-awaited ()
  "`ask_answered' says the send was a standing ask's typed answer.
No turn was minted, so Emacs clears the input and records the answer."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script
     daemon "SubmitPrompt"
     '((success . ((askAnswered . ())))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "use OAuth")))
        (unwind-protect
            (progn
              ;; Act.
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (zettel-workspace-itest-composer--await-log daemon "elisp.input.ask-answered" "info")
              (zettel-workspace-itest--wait-until
               (lambda () (equal (with-current-buffer buf (buffer-string)) ""))
               nil "the composer to clear")
              (should (equal (with-current-buffer buf (buffer-string)) "")))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-duplicate-submission-keeps-the-text ()
  "`duplicate_submission' says the key was already accepted: nothing landed
twice and nothing is owed a resend, so the text stays and the queue is
untouched."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "SubmitPrompt"
                              '((error . ((duplicateSubmission . ())))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((messages nil)
            (buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "run the tests")))
        (unwind-protect
            (progn
              (cl-letf (((symbol-function 'message)
                         (lambda (fmt &rest args)
                           (push (if args (apply #'format fmt args) fmt) messages)
                           nil)))
                ;; Act.
                (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
                (zettel-workspace-itest--await-call daemon "SubmitPrompt")
                (zettel-workspace-itest--wait-until
                 (lambda ()
                   (seq-some (lambda (text) (string-match-p "already accepted" text))
                             messages))
                 nil "the duplicate-key message")
                ;; Assert: the user is told plainly.
                (should (seq-some (lambda (text) (string-match-p "already accepted" text))
                                  messages)))
              ;; Assert: the composer keeps every word.
              (should (equal (with-current-buffer buf (buffer-string)) "run the tests"))
              ;; Assert: a refusal is an ANSWER, so nothing is held for resend.
              (should-not (zettel-workspace-itest-composer--held-entries
                           zettel-workspace-itest-composer--ws)))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-merging-refusal-preserves-the-text ()
  "A `merging' refusal keeps the user's text: undelivered intent survives.
SubmitPromptError.merging is the daemon's own refusal arm; the composer
must not discard what the user typed, and must flash the exact refusal
message -- \"keep the text, `message' + a mode-line flash \\='refused:
merge in flight\\='\"."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "SubmitPrompt" '((error . ((merging . ())))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((cleared nil)
            (messages nil)
            (buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "run the tests")))
        (unwind-protect
            (progn
              (setq zettel-workspace-send-posthooks
                    (list (cons "" (lambda (_ws _raw) (setq cleared t)))))
              (cl-letf (((symbol-function 'message)
                         (lambda (fmt &rest args)
                           (push (if args (apply #'format fmt args) fmt) messages)
                           nil)))
                ;; Act.
                (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
                (zettel-workspace-itest--await-call daemon "SubmitPrompt")
                ;; `message' is also the quiet sink's *Messages* output, so
                ;; other lines land in MESSAGES too; wait for and find the
                ;; refusal text specifically rather than assuming position.
                (zettel-workspace-itest--wait-until
                 (lambda ()
                   (member "zettel: refused -- a merge is in flight for this workspace"
                           messages))
                 nil "the refusal message")
                ;; Assert: the send did not complete, so no posthook ran.
                (should (null cleared))
                ;; Assert: the exact refused message.
                (should (member "zettel: refused -- a merge is in flight for this workspace"
                               messages)))
              ;; Assert: the composer keeps the text, unchanged.
              (should (equal (with-current-buffer buf (buffer-string)) "run the tests")))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(defmacro zettel-workspace-itest-composer--deftest-refusing-gate (name gate-symbol expected-text)
  "Define a deftest NAME pinning GATE-SYMBOL's refusal to EXPECTED-TEXT.
Finding 59: captures the EXACT `user-error' text (never just \"no rpc\")
and asserts the composer's buffer still holds the user's words."
  (declare (indent 2))
  `(ert-deftest ,name ()
     ,(format "The `%s' gate refuses with its own fixed text and keeps the input.
`zettel-workspace--input-gate-refusals' names %S's message; a refusal that lost
the exact wording or erased the input would strand undelivered intent."
              gate-symbol expected-text)
     ;; Arrange.
     (zettel-workspace-itest--with-fake-daemon daemon
       (zettel-workspace-itest-composer--with-composer daemon ',gate-symbol ref
         (ignore ref)
         (let ((buf (zettel-workspace-itest-composer--make-buffer
                     zettel-workspace-itest-composer--ws "run the tests")))
           (unwind-protect
               (let ((err (should-error
                           (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
                           :type 'user-error)))
                 ;; Assert: the EXACT fixed refusal text, not just "it refused".
                 (should (equal (error-message-string err) ,expected-text))
                 ;; Assert: the composer keeps every word the user wrote.
                 (should (equal (with-current-buffer buf (buffer-string)) "run the tests"))
                 (should (null (zettel-workspace-itest--calls daemon "SubmitPrompt"))))
             (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf)))))))

(zettel-workspace-itest-composer--deftest-refusing-gate
    zettel-workspace-itest-composer-merging-gate-sends-no-rpc
  merging "composer closed: a merge owns this session")

(zettel-workspace-itest-composer--deftest-refusing-gate
    zettel-workspace-itest-composer-draining-gate-sends-no-rpc
  draining "composer closed: daemon draining")

(zettel-workspace-itest-composer--deftest-refusing-gate
    zettel-workspace-itest-composer-restarting-gate-sends-no-rpc
  restarting "composer closed: restarting")

(ert-deftest zettel-workspace-itest-composer-no-session-gate-sends ()
  "A workspace with NO session simply submits: there is no precondition.
Ruled at kickoff — the daemon starts or revives the session implicitly."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address daemon)))
          (ref nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put zettel-workspace-itest-composer--ws
                                :project-dir zettel-workspace-itest-composer--dir)
            (zettel-workspace-host-register conn zettel-workspace-itest-composer--dir
                                      (lambda (minted) (setq ref minted)))
            (zettel-workspace-itest--wait-until (lambda () ref) nil
                                          "RegisterWorkspace to answer")
            (zettel-workspace-host-subscribe conn zettel-workspace-itest-composer--ws ref)
            (zettel-workspace-itest--await-subscriber daemon "host" (plist-get ref :id))
            (zettel-workspace-itest--push daemon "host"
                                    '((host . ((none . ()) (naming . ()) (composerEntries . ()))))
                                    (plist-get ref :id))
            (zettel-workspace-itest--wait-until
             (lambda () (eq (zettel-workspace-host-composer-gate
                             zettel-workspace-itest-composer--ws)
                            :no-session))
             nil "the :no-session gate")
            ;; Act.
            (zettel-workspace--send :user-sent "start working" zettel-workspace-itest-composer--ws)
            ;; Assert.
            (zettel-workspace-itest--await-call daemon "SubmitPrompt")
            (should (zettel-workspace-itest--calls daemon "SubmitPrompt")))
        (ignore-errors (zettel-workspace-host-unsubscribe zettel-workspace-itest-composer--ws))
        (zettel-workspace-connect-close conn)))))

(ert-deftest zettel-workspace-itest-composer-terminal-gate-sends ()
  "The `:terminal' gate simply sends: SubmitPrompt has no precondition.
§7: \"`:no-session' / `:terminal' SEND (ruled: SubmitPrompt has no
precondition; the daemon starts or revives the session implicitly)\"."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address daemon)))
          (ref nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put zettel-workspace-itest-composer--ws
                                :project-dir zettel-workspace-itest-composer--dir)
            (zettel-workspace-host-register conn zettel-workspace-itest-composer--dir
                                      (lambda (minted) (setq ref minted)))
            (zettel-workspace-itest--wait-until (lambda () ref) nil
                                          "RegisterWorkspace to answer")
            (zettel-workspace-host-subscribe conn zettel-workspace-itest-composer--ws ref)
            (zettel-workspace-itest--await-subscriber daemon "host" (plist-get ref :id))
            (zettel-workspace-itest--push
             daemon "host"
             '((host . ((existing . ((id . ((value . "host-session-1")))
                                      (terminal . ((rehydratable . t)))))
                        (naming . ()) (composerEntries . ()))))
             (plist-get ref :id))
            (zettel-workspace-itest--wait-until
             (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-composer--ws)
                            :terminal))
             nil "the :terminal gate")
            ;; Act.
            (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
            ;; Assert.
            (zettel-workspace-itest--await-call daemon "SubmitPrompt")
            (should (zettel-workspace-itest--calls daemon "SubmitPrompt")))
        (ignore-errors (zettel-workspace-host-unsubscribe zettel-workspace-itest-composer--ws))
        (zettel-workspace-connect-close conn)))))

(ert-deftest zettel-workspace-itest-composer-unknown-gate-sends-and-logs-info ()
  "The `:unknown' gate (no host push yet) sends, logging INFO.
§7: \"`:unknown' (no host push yet) SEND as well, logging INFO -- the
daemon is the authority and answers with its own refusal arms\"."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    ;; A clean slate: no push in THIS test must mean :unknown, regardless of
    ;; what an earlier test in this process left in the shared host table.
    (let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address daemon)))
          (ref nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put zettel-workspace-itest-composer--ws
                                :project-dir zettel-workspace-itest-composer--dir)
            (ignore-errors (zettel-workspace-host-forget zettel-workspace-itest-composer--ws))
            (zettel-workspace-host-register conn zettel-workspace-itest-composer--dir
                                      (lambda (minted) (setq ref minted)))
            (zettel-workspace-itest--wait-until (lambda () ref) nil
                                          "RegisterWorkspace to answer")
            (zettel-workspace-host-subscribe conn zettel-workspace-itest-composer--ws ref)
            (zettel-workspace-itest--await-subscriber daemon "host" (plist-get ref :id))
            ;; No push at all: the gate reads :unknown.
            (should (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-composer--ws)
                       :unknown))
            ;; Act.
            (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
            ;; Assert.
            (zettel-workspace-itest--await-call daemon "SubmitPrompt")
            (should (zettel-workspace-itest--calls daemon "SubmitPrompt"))
            (zettel-workspace-itest-composer--await-log daemon "elisp.input.gate-unknown-sends" "info")
            (should (zettel-workspace-itest-composer--logged-p daemon "elisp.input.gate-unknown-sends" "info")))
        (ignore-errors (zettel-workspace-host-unsubscribe zettel-workspace-itest-composer--ws))
        (zettel-workspace-connect-close conn)))))

;; owner ruling 2026-09-28: held prompts survive outages and restarts
(ert-deftest zettel-workspace-itest-composer-transport-failure-writes-the-held-prompt-ingress ()
  "A transport failure writes the prompt to the durable held-prompt ingress.
Undelivered user intent may never be silently discarded, nor kept only in
Emacs's memory: the entry waits on disk for the daemon to ingest it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; The daemon goes away mid-composition.
      (zettel-workspace-itest--stop-daemon daemon t)
      ;; Act.
      (ignore-errors (zettel-workspace--send :user-sent "run the tests"
                                       zettel-workspace-itest-composer--ws))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-itest-composer--held-entries zettel-workspace-itest-composer--ws))
       nil "the prompt to reach the held-prompt ingress")
      (should (equal (length (zettel-workspace-itest-composer--held-entries
                              zettel-workspace-itest-composer--ws))
                     1)))))
(ert-deftest zettel-workspace-itest-composer-a-send-with-no-daemon-keeps-the-words-in-the-history-ring ()
  "A from-buffer send with the daemon gone leaves the words recallable from
history.
The composer clears optimistically at dispatch, so the ring is where the user
finds them again."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "the prompt that must survive the outage")))
        (unwind-protect
            (progn
              (zettel-workspace-itest--stop-daemon daemon t)
              ;; Act.
              (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                         (lambda () zettel-workspace-itest-composer--ws)))
                (with-current-buffer buf (zettel-workspace-send)))
              ;; Assert.
              (should (equal (car (buffer-local-value 'zettel-workspace--input-history buf))
                             "the prompt that must survive the outage")))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-a-from-buffer-send-with-no-daemon-holds-the-prompt-on-disk ()
  "A from-buffer send with the daemon gone is held in the ingress, not dropped."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "the prompt that must survive the outage")))
        (unwind-protect
            (progn
              (zettel-workspace-itest--stop-daemon daemon t)
              ;; Act.
              (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                         (lambda () zettel-workspace-itest-composer--ws)))
                (with-current-buffer buf (zettel-workspace-send)))
              ;; Assert.
              (zettel-workspace-itest--wait-until
               (lambda () (zettel-workspace-itest-composer--held-entries zettel-workspace-itest-composer--ws))
               nil "the prompt to reach the held-prompt ingress")
              (should (= 1 (length (zettel-workspace-itest-composer--held-entries
                                    zettel-workspace-itest-composer--ws)))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

;;;; ---- Finding 91 (partial): the submit log names its origin ----

(ert-deftest zettel-workspace-itest-composer-submit-log-carries-the-origin ()
  "`elisp.input.submit' logs the send's own origin in its context.
input.el: \"elisp.input.submit ws=%s origin=%S key=%s blocks=%d\" -- a
log line that dropped the origin would make a submission untraceable to
the editor situation that caused it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; Act.
      (zettel-workspace--send :user-sent-with-prefix "run the tests"
                        zettel-workspace-itest-composer--ws)
      (zettel-workspace-itest--await-call daemon "SubmitPrompt")
      ;; Assert.
      (zettel-workspace-itest-composer--await-log daemon "elisp.input.submit" "info")
      (should (zettel-workspace-itest-composer--log-names-arm-p
               daemon "elisp.input.submit" ":user-sent-with-prefix")))))

;;;; ---- Findings 66-68, re-ruled 2026-09-28: the durable held-prompt ingress ----

;; owner ruling 2026-09-28
(ert-deftest zettel-workspace-itest-composer-held-entry-carries-the-failed-attempts-idempotency-key ()
  "The held entry carries the failed attempt's idempotency key.
endpoint_submit_prompt.proto: \"a retried request is not a second turn\" --
the daemon ingests the entry under this key, so an attempt that DID land
before the transport failed is answered as a duplicate, never run twice."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (zettel-workspace-itest--stop-daemon daemon t)
      ;; Act: `zettel-workspace--send' returns its key synchronously even though
      ;; the transport fails asynchronously.
      (let ((failed-key (zettel-workspace--send :user-sent "run the tests"
                                          zettel-workspace-itest-composer--ws)))
        (zettel-workspace-itest--wait-until
         (lambda () (zettel-workspace-itest-composer--held-entries zettel-workspace-itest-composer--ws))
         nil "the prompt to reach the held-prompt ingress")
        ;; Assert.
        (should failed-key)
        (should (equal (alist-get 'idempotency_key
                                  (car (zettel-workspace-itest-composer--held-entries
                                        zettel-workspace-itest-composer--ws)))
                       failed-key))))))
;; owner ruling 2026-09-28
(ert-deftest zettel-workspace-itest-composer-held-entry-carries-the-prompts-origin-and-words ()
  "The held entry carries the send's own origin and its words, in protojson.
The daemon resubmits exactly this, so a stored turn still traces back to
the editor situation that caused it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (zettel-workspace-itest--stop-daemon daemon t)
      ;; Act.
      (ignore-errors
        (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-itest-composer--held-entries zettel-workspace-itest-composer--ws))
       nil "the prompt to reach the held-prompt ingress")
      ;; Assert.
      (let ((entry (car (zettel-workspace-itest-composer--held-entries
                         zettel-workspace-itest-composer--ws))))
        (should (equal (alist-get 'origin entry) "PROMPT_ORIGIN_USER_SENT"))
        (should (equal (zettel-workspace-itest-composer--held-text entry) "run the tests"))
        (should (equal (alist-get 'project_dir entry)
                       (directory-file-name
                        (expand-file-name zettel-workspace-itest-composer--dir))))))))
;;;; ---- Audit-2 additions (R-SUITE-2) ----
;;
;; Findings 32-38 of docs/overhaul/reports/elisp-suite-audit-2.md.  Kept in
;; their own section so they merge cleanly beside concurrent edits above.

(declare-function zettel-workspace-link-connect "daemon-link")
(declare-function zettel-workspace-link-teardown "daemon-link")
(declare-function zettel-workspace-link--cancel-reconnect "daemon-link")
(declare-function zettel-workspace--input-said "input")
(declare-function zettel-workspace-host-conn "host")
(defvar zettel-workspace-link-reconnect-interval-seconds)
(defvar zettel-workspace-link-reconnect-max-interval-seconds)

(defvar zettel-workspace-itest-composer--notices nil
  "Notices the composer handed its page, newest first, as (WS TEXT).")

(defmacro zettel-workspace-itest-composer--recording-notices (&rest body)
  "Run BODY recording each notice the composer hands its page.
The composer has no mode line: a notice goes to the page through the web
view host (`zettel-workspace-webhost-show-editor-notice'), whose footer draws
it.  The page is the one stand-in here."
  (declare (indent 0))
  `(let ((zettel-workspace-itest-composer--notices nil))
     (cl-letf (((symbol-function 'zettel-workspace-webhost-show-editor-notice)
                (lambda (ws text) (push (list ws text) zettel-workspace-itest-composer--notices) t)))
       ,@body)))

(defun zettel-workspace-itest-composer--notice (ws)
  "Return the newest notice WS's composer handed its page, or \"\" for none."
  (or (cadr (assoc ws zettel-workspace-itest-composer--notices)) ""))

;; audit-2 #32
(ert-deftest zettel-workspace-itest-composer-no-session-refusal-keeps-everything ()
  "A `no_session' refusal keeps the text, the attachments and the posthooks.
`no_session' is a workspace with no session at all, which the daemon
brings up itself; input.el records it at WARN as
`elisp.input.refused-no-session' and tells the user the daemon is
starting one.  Undelivered user intent may never be discarded, so the
refusal must leave the composer exactly as the user left it.

It used to fall through input.el's `_' branch and log
`elisp.input.unknown-error-arm' at ERROR (owner's report, 2026-09-14);
the arm is HANDLED now, and the record this waits on says so."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "SubmitPrompt" '((error . ((noSession . ())))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((ran nil)
            (buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "run the tests")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (zettel-workspace-input-attach-image (zettel-workspace-itest-composer--image "itest-shot.png") "image/png"))
              (setq zettel-workspace-send-posthooks
                    (list (cons "" (lambda (_ws _raw) (setq ran t)))))
              ;; Act.
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              (zettel-workspace-itest-composer--await-log
               daemon "elisp.input.refused-no-session" "warn")
              ;; Assert.
              (should (equal (zettel-workspace--read-input-buffer zettel-workspace-itest-composer--ws)
                             "run the tests"))
              (should (zettel-workspace-input-attachments zettel-workspace-itest-composer--ws))
              (should (null ran)))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

;; audit-2 #32
(ert-deftest zettel-workspace-itest-composer-feed-undecodable-refusal-names-its-arm ()
  "A `feed_undecodable' refusal is REPORTED with its own arm keyword.
The generic branch is the whole treatment for most declared arms, so the
arm has to reach the record: \"submission refused (:feed-undecodable)\"
is the only thing that tells a reader which refusal happened."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "SubmitPrompt"
                              '((error . ((feedUndecodable . ())))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; Act.
      (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
      (zettel-workspace-itest--await-call daemon "SubmitPrompt")
      (zettel-workspace-itest-composer--await-log
       daemon "elisp.input.unknown-error-arm" "error")
      ;; Assert.
      (should (zettel-workspace-itest-composer--log-names-arm-p
               daemon "elisp.input.unknown-error-arm" ":feed-undecodable" "error")))))

;; audit-2 #32
(ert-deftest zettel-workspace-itest-composer-submit-transferring-away-routes-to-the-handover ()
  "`transferring_away' on SubmitPrompt is a HANDOVER refusal, not an unknown arm.
fanout §7 names \"every per-workspace rpc\", and verbs.el already hands
both handover arms to `zettel-workspace-host-handle-refusal'.  SubmitPrompt is a
per-workspace rpc, so treating the arm as an unknown refusal would report
a rollout as a failure and leave the workspace on the daemon that released
it — the ruled behavior is the one adopt walk, exactly as for a verb."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((refusals nil))
        (zettel-workspace-itest--script
         daemon "SubmitPrompt"
         '((error . ((transferringAway . ((address . "127.0.0.1:1")))))))
        (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal)
                   (lambda (_ws arm) (push arm refusals))))
          ;; Act.
          (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
          (zettel-workspace-itest--await-call daemon "SubmitPrompt")
          ;; Assert.
          (zettel-workspace-itest--wait-until (lambda () refusals) nil
                                        "the handover refusal to be routed")
          (should (eq (plist-get (car refusals) :arm) :transferring-away))
          (should (equal (plist-get (plist-get (car refusals) :value) :address)
                         "127.0.0.1:1")))))))

;; audit-2 #32
(ert-deftest zettel-workspace-itest-composer-submit-not-yet-adopted-routes-to-the-handover ()
  "`not_yet_adopted' on SubmitPrompt routes to the handover path too.
The second handover arm, ruled the same way: the successor has not
finished adopting the workspace, which is news about a rollout rather
than a refusal to report to the user."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((refusals nil))
        (zettel-workspace-itest--script daemon "SubmitPrompt"
                                  '((error . ((notYetAdopted . ())))))
        (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal)
                   (lambda (_ws arm) (push arm refusals))))
          ;; Act.
          (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
          (zettel-workspace-itest--await-call daemon "SubmitPrompt")
          ;; Assert.
          (zettel-workspace-itest--wait-until (lambda () refusals) nil
                                        "the handover refusal to be routed")
          (should (eq (plist-get (car refusals) :arm) :not-yet-adopted)))))))

;; owner ruling 2026-09-28
(ert-deftest zettel-workspace-itest-composer-host-push-after-ingestion-clears-the-waiting-line ()
  "The waiting line clears on the daemon's host push once the entry is gone.
The daemon removes an ingested entry and THEN re-pushes the workspace's
host state; that real push, down the real WatchHostWorkspace stream, is
the edge the composer re-counts on."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "")))
        (unwind-protect
            (progn
              (zettel-workspace-itest--script daemon "SubmitPrompt"
                                        '((error . ((notYetAdopted . ())))))
              ;; The answer arrives asynchronously, so the stub stands
              ;; until the waiting line is drawn.
              (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal) #'ignore))
                (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
                (zettel-workspace-itest--wait-until
                 (lambda () (zettel-workspace--input-waiting zettel-workspace-itest-composer--ws))
                 nil "the waiting line to be drawn"))
              ;; Act: the daemon ingests the entry, then pushes.
              (mapc #'delete-file (zettel-workspace-held-ingress-entries zettel-workspace-itest-composer--ws))
              (zettel-workspace-itest--push
               daemon "host" `((host . ,(zettel-workspace-itest-composer--live 'open)))
               (plist-get ref :id))
              ;; Assert.
              (zettel-workspace-itest--wait-until
               (lambda () (null (zettel-workspace--input-waiting zettel-workspace-itest-composer--ws)))
               nil "the waiting line to clear on the host push"))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))
;; audit-2 #34
(ert-deftest zettel-workspace-itest-composer-open-gate-draws-no-badge ()
  "The `open' gate hands the page NO notice at all.
The other half of the badge's contract: a badge drawn unconditionally
would tell every user of every open composer that their prompts go to a
resolution agent that does not exist."
  ;; Arrange.
  (zettel-workspace-itest-composer--recording-notices
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "run the tests")))
        (unwind-protect
            (progn
              ;; Act.
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (should (equal (zettel-workspace-itest-composer--notice
                              zettel-workspace-itest-composer--ws)
                             "")))
          (zettel-workspace-itest-composer--kill-buffer
           zettel-workspace-itest-composer--ws buf)))))))

;; audit-2 #35
(ert-deftest zettel-workspace-itest-composer-merging-refusal-flashes-a-page-notice ()
  "A `merging' refusal hands the page \"refused: merge in flight\".
fanout §10: \"`message' + a flash 'refused: merge in flight'\"; the flash is
an editor notice the page's footer draws, since the
composer has no mode line.  The composer keeps the text, so the notice is
what tells the user why nothing happened."
  ;; Arrange.
  (zettel-workspace-itest-composer--recording-notices
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "SubmitPrompt" '((error . ((merging . ())))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "run the tests")))
        (unwind-protect
            (progn
              ;; Act.
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (zettel-workspace-itest--wait-until
               (lambda ()
                 (string-match-p
                  (regexp-quote "refused: merge in flight")
                  (or (zettel-workspace-itest-composer--notice
                       zettel-workspace-itest-composer--ws) "")))
               nil "the refusal notice handed to the page")
              (should (string-match-p
                       (regexp-quote "refused: merge in flight")
                       (zettel-workspace-itest-composer--notice
                        zettel-workspace-itest-composer--ws))))
          (zettel-workspace-itest-composer--kill-buffer
           zettel-workspace-itest-composer--ws buf)))))))

;; audit-2 #36
(ert-deftest zettel-workspace-itest-composer-send-without-a-host-ref-refuses-before-send ()
  "A submit for a workspace with NO ref is refused before send.
fanout §10: `:workspace (zettel-workspace-host-ref WS)' is REQUIRED, and §0
\"an incomplete request errors before send\".  The ref is the
daemon-minted echo token — there is nothing Emacs could construct from a
path — so an unregistered workspace has no submission to make."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (zettel-workspace--ws-put "itest-composer-never-registered"
                          :project-dir (zettel-workspace-itest--fixture-dir "composer-never-registered"))
      ;; Act / Assert.
      (should-error
       (zettel-workspace--send :user-sent "x" "itest-composer-never-registered"))
      (should (null (zettel-workspace-itest--calls daemon "SubmitPrompt"))))))

;; audit-2 #37
(ert-deftest zettel-workspace-itest-composer-unspecified-origin-refuses-before-send ()
  "An UNSPECIFIED origin is refused before send, with ZERO daemon calls.
fanout §5: \"UNSPECIFIED is refused before send\".  The origin rides the
wire and the daemon persists it onto the turn's durable record, so an
unspecified one would make a stored turn untraceable forever."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; Act / Assert.
      (should-error
       (zettel-workspace--send :unspecified "run the tests" zettel-workspace-itest-composer--ws))
      (should (null (zettel-workspace-itest--calls daemon "SubmitPrompt"))))))

;; audit-2 #37
(ert-deftest zettel-workspace-itest-composer-unknown-origin-refuses-before-send ()
  "An origin no Emacs send site owns is refused before send.
input.el: \"The enum carries further values for other producers (the
webapp, the daemon's own merge submits); Emacs never spells those ...
naming one is refused before a request is built.\""
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; Act / Assert.
      (should-error
       (zettel-workspace--send :no-such-site "run the tests" zettel-workspace-itest-composer--ws))
      (should (null (zettel-workspace-itest--calls daemon "SubmitPrompt"))))))

;; audit-2 #38
(ert-deftest zettel-workspace-itest-composer-deferral-mints-a-fresh-key ()
  "A DEFERRED prompt is submitted under a FRESH idempotency key.
A deferral is a first attempt, not a retry, so it is a new turn --
reusing an earlier key would let the daemon's duplicate refusal swallow a
prompt the user deliberately deferred to its own turn."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((first-key (zettel-workspace--send :user-sent "the first prompt"
                                         zettel-workspace-itest-composer--ws))
            (buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "the deferred prompt")))
        (unwind-protect
            (progn
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                         (lambda () zettel-workspace-itest-composer--ws)))
                ;; Act.
                (zettel-workspace-queue-deferred-prompt))
              (zettel-workspace-itest--await-call daemon "SubmitPrompt" 2)
              ;; Assert.
              (let ((deferred-key (zettel-workspace-itest--body-field
                                   (zettel-workspace-itest-composer--submit-body daemon 1)
                                   'idempotencyKey)))
                (should (stringp deferred-key))
                (should-not (equal deferred-key first-key))
                (should (string-match-p
                         "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'"
                         deferred-key))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

;;;; ---- Audit-3 additions (R-SUITE-3) ----
;;
;; Findings 43-51 of docs/overhaul/reports/elisp-suite-audit-3.md.  Kept in
;; their own section so they merge cleanly beside concurrent edits above.

(declare-function zettel-workspace-link-successor "daemon-link" ())
(declare-function zettel-workspace-update-pr "commands" ())
(declare-function zettel-workspace-explain "commands" ())
(declare-function zettel-workspace-rebase-onto-origin-master "commands" ())
(declare-function zettel-workspace-create-or-update-pr "commands" (&optional excluded))
(declare-function zettel-workspace--build-create-or-update-pr-prompt "commands" (excluded &optional ws))
(declare-function zettel-workspace-send-and-hide "input" ())
(declare-function zettel-workspace-send-with-metaprompt "input" ())
(declare-function zettel-workspace--fire-metaprompt-read "input" (ws))
(declare-function zettel-workspace--command-prefix-for "input" (ws))
(declare-function zettel-workspace--on-simple-close "panels" (&optional ws))
(defvar zettel-workspace-link-promote-functions)
(defvar zettel-workspace-update-pr-prompt)
(defvar zettel-workspace-rebase-onto-origin-master-prompt)
(defvar zettel-workspace-explain-prompt-template)
(defvar zettel-workspace--input-history)

;;;; ---- Findings 43-45: hold/replay under a REAL handover and link ----
;;
;; RULING (frozen, not re-litigated): #43-45 are believed already
;; implemented in production.  They are pinned against the REAL path --
;; `zettel-workspace-host-handle-refusal' is NEVER stubbed here, because stubbing
;; it is exactly the audit-2 #32 hole this suite exists to close.

(defun zettel-workspace-itest-composer--announce-shutdown (daemon address)
  "Push `shutdown_announced' on DAEMON's daemon stream, naming ADDRESS.
Mirrors `zettel-workspace-itest-link--announce' (test-integration-link.el), kept
local here so this file's findings do not depend on another suite's
helpers."
  (zettel-workspace-itest--push
   daemon "daemon"
   `((shutdownAnnounced
      . ((address . ,address)
         (cause . ((selfMergeRollout . ())))
         (expectedOutageMs . "1500")
         (mintedAtMs . ,(format "%d" (truncate (* 1000 (float-time))))))))))

;; audit-3 #43
(ert-deftest zettel-workspace-itest-composer-transferring-away-holds-durably-under-the-same-key ()
  "A `transferring_away' refusal HOLDS the prompt durably under the SAME key.
input.el `--input-on-handover-refusal' writes it to the held-prompt
ingress under THIS attempt's key while host.el walks the handover; the
daemon that owns the workspace afterwards ingests it (owner ruling
2026-09-28 retired the in-memory promotion replay).  The audit-2 #32 tests
stubbed
`zettel-workspace-host-handle-refusal', which is exactly the hole a production
regression could hide in; nothing here is stubbed."
  ;; Arrange: a real link to the primary; host.el's own register+subscribe.
  (zettel-workspace-itest--with-fake-daemon primary
    (let ((zettel-workspace-link-reconnect-interval-seconds 0.05)
          (zettel-workspace-link-reconnect-max-interval-seconds 0.2)
          (failed-key nil)
          (buf nil))
      (zettel-workspace--ws-put zettel-workspace-itest-composer--ws
                          :project-dir zettel-workspace-itest-composer--dir)
      (unwind-protect
          (progn
            (zettel-workspace-link-connect)
            (zettel-workspace-itest--await-subscriber primary "daemon")
            (zettel-workspace-itest--wait-until
             (lambda () (zettel-workspace-host-ref zettel-workspace-itest-composer--ws))
             nil "host.el's own register+subscribe on the primary")
            ;; THE REF IS THE CLIENT'S FACT, THE SUBSCRIBER IS THE DAEMON'S:
            ;; the ref is minted when RegisterWorkspace answers, strictly
            ;; before the WatchHostWorkspace subscription it then opens is
            ;; registered.  A push in that window reaches nobody.
            (zettel-workspace-itest--await-subscriber
             primary "host"
             (plist-get (zettel-workspace-host-ref zettel-workspace-itest-composer--ws) :id))
            (zettel-workspace-itest--push
             primary "host"
             `((host . ,(zettel-workspace-itest-composer--live 'open)))
             (plist-get (zettel-workspace-host-ref zettel-workspace-itest-composer--ws) :id))
            (zettel-workspace-itest--wait-until
             (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-composer--ws) :open))
             nil "the primary's composer gate to open")
            ;; Act: announce the successor and wait for the link to accept it.
            (zettel-workspace-itest--with-second-daemon primary successor
              (let ((successor-address (zettel-workspace-itest-daemon-address successor)))
                (zettel-workspace-itest-composer--announce-shutdown primary successor-address)
                (zettel-workspace-itest--await-subscriber successor "daemon")
                (zettel-workspace-itest--wait-until
                 #'zettel-workspace-link-successor nil "the successor to be ACCEPTED")
                ;; Script the primary's SubmitPrompt to refuse with the handover.
                (zettel-workspace-itest--script
                 primary "SubmitPrompt"
                 `((error . ((transferringAway . ((address . ,successor-address)))))))
                (setq buf (zettel-workspace-itest-composer--make-buffer
                          zettel-workspace-itest-composer--ws "run the tests"))
                ;; Act: send -- refused as a handover, not a user-facing failure.
                (setq failed-key
                      (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws))
                (should failed-key)
                ;; Assert: ONE durable entry under the failed attempt's key,
                ;; the text still in the buffer.
                (zettel-workspace-itest--wait-until
                 (lambda () (zettel-workspace-itest-composer--held-entries
                             zettel-workspace-itest-composer--ws))
                 nil "the prompt to reach the held-prompt ingress")
                (let ((entries (zettel-workspace-itest-composer--held-entries
                                zettel-workspace-itest-composer--ws)))
                  (should (equal (length entries) 1))
                  (should (equal (alist-get 'idempotency_key (car entries)) failed-key)))
                (should (equal (with-current-buffer buf (buffer-string)) "run the tests"))
                ;; Assert: the real handover walk adopted WS on the primary
                ;; link, whose daemon forwards it to the successor over the
                ;; shared address -- `zettel-workspace-host-handle-refusal' ran
                ;; for real and was never stubbed.
                (zettel-workspace-itest--await-call primary "AdoptHostWorkspace")
                (zettel-workspace-itest--wait-until
                 (lambda () (eq (zettel-workspace-host-conn zettel-workspace-itest-composer--ws)
                                (zettel-workspace-link-primary)))
                 nil "the workspace to be adopted on the primary link")
                ;; Assert: Emacs re-sent nothing itself -- the daemon that
                ;; owns the workspace ingests the durable entry.
                (should (null (zettel-workspace-itest--calls successor "SubmitPrompt"))))))
        (when buf (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))
        (ignore-errors (zettel-workspace-host-forget zettel-workspace-itest-composer--ws))
        (ignore-errors (zettel-workspace-link-teardown))
        (ignore-errors (zettel-workspace-link--cancel-reconnect))))))

;; owner ruling 2026-09-28
(ert-deftest zettel-workspace-itest-composer-two-failed-sends-are-held-oldest-first ()
  "Two failed sends are held in the order written, each under its own key.
The daemon ingests entries in name order, so the order on disk is the
order the user's words are delivered in."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (zettel-workspace-itest--stop-daemon daemon t)
      ;; Act.
      (let ((first (zettel-workspace--send :user-sent "first held prompt"
                                     zettel-workspace-itest-composer--ws))
            (second (zettel-workspace--send :user-sent "second held prompt"
                                      zettel-workspace-itest-composer--ws)))
        (zettel-workspace-itest--wait-until
         (lambda () (= 2 (length (zettel-workspace-itest-composer--held-entries
                                  zettel-workspace-itest-composer--ws))))
         nil "both prompts to reach the held-prompt ingress")
        ;; Assert.
        (let ((entries (zettel-workspace-itest-composer--held-entries
                        zettel-workspace-itest-composer--ws)))
          (should (equal (mapcar #'zettel-workspace-itest-composer--held-text entries)
                         '("first held prompt" "second held prompt")))
          (should (equal (mapcar (lambda (e) (alist-get 'idempotency_key e)) entries)
                         (list first second))))))))
;; audit-3 #46
(ert-deftest zettel-workspace-itest-composer-image-only-submission-carries-no-text-block ()
  "An image attached to an EMPTY buffer submits as an image-only UserSaid.
user.proto: UserSaid is \"NOT a bare TextBlock\"; input.el: \"Empty TEXT
contributes no block\" -- an image-only send must not be treated as
send-empty, and must carry no TextBlock at all."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((image (zettel-workspace-itest-composer--image "pasted.png"))
            (buf (zettel-workspace-itest-composer--make-buffer zettel-workspace-itest-composer--ws "")))
        (unwind-protect
            (progn
              ;; Act.
              (with-current-buffer buf (zettel-workspace-input-attach-image image "image/png"))
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert: one image block, no text block, not send-empty.
              (let* ((body (zettel-workspace-itest-composer--submit-body daemon))
                     (blocks (zettel-workspace-itest--body-field body 'said 'content 'blocks)))
                (should (equal (mapcar #'caar blocks) '(image)))
                (should (equal (zettel-workspace-itest-composer--image-paths body) (list image)))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

;; audit-3 #47
(ert-deftest zettel-workspace-itest-composer-queue-deferred-prompt-clears-the-composer-and-submits-it-deferred ()
  "`zettel-workspace-queue-deferred-prompt', the REAL command, empties the composer
and clears its attachments, pushes history, and submits the prompt AT ONCE
with BOTH its text and its image, asking for the deferred delivery -- the
daemon, not Emacs, holds it until the running turn ends (owner ruling,
2026-09-28: held prompts survive outages and restarts)."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((image (zettel-workspace-itest-composer--image "pasted.png"))
            (buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "queue this for later")))
        (unwind-protect
            (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                       (lambda () zettel-workspace-itest-composer--ws)))
              (with-current-buffer buf (zettel-workspace-input-attach-image image "image/png"))
              ;; Act.
              (zettel-workspace-queue-deferred-prompt)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert: composer emptied, attachments cleared.
              (should (equal (with-current-buffer buf (buffer-string)) ""))
              (should (null (zettel-workspace-input-attachments zettel-workspace-itest-composer--ws)))
              ;; Assert: history carries what the composer held, image and all.
              (should (equal (car (buffer-local-value 'zettel-workspace--input-history buf))
                             (concat "queue this for later" zettel-workspace--image-marker-text)))
              ;; Assert: ONE submission, deferred, with BOTH text and image.
              (let ((body (zettel-workspace-itest-composer--submit-body daemon)))
                (should (equal (length (zettel-workspace-itest--calls daemon "SubmitPrompt")) 1))
                (should (equal (zettel-workspace-itest--body-field body 'delivery)
                               "SUBMIT_PROMPT_DELIVERY_DEFERRED"))
                (should (equal (zettel-workspace-itest--body-field body 'origin)
                               "PROMPT_ORIGIN_DEFERRED_PROMPT"))
                (should (equal (car (zettel-workspace-itest-composer--text-blocks body))
                               "queue this for later"))
                (should (equal (zettel-workspace-itest-composer--image-paths body) (list image)))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(declare-function zettel-workspace-held-ingress-waiting "held-ingress")

(ert-deftest zettel-workspace-itest-composer-an-accepted-deferral-leaves-nothing-in-the-held-ingress ()
  "The daemon took the deferral, so Emacs's only holding place stays empty."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "the deferred prompt")))
        (unwind-protect
            (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                       (lambda () zettel-workspace-itest-composer--ws)))
              ;; Act.
              (zettel-workspace-queue-deferred-prompt)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              (zettel-workspace-itest--wait-until
               (lambda () (equal (with-current-buffer buf (buffer-string)) ""))
               nil "the daemon's acceptance to clear the composer")
              ;; Assert.
              (should (zerop (zettel-workspace-held-ingress-waiting
                              zettel-workspace-itest-composer--ws))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

;; audit-3 #47
(ert-deftest zettel-workspace-itest-composer-an-ordinary-send-asks-for-no-delivery ()
  "An ordinary send spells no `delivery': its absence is the ordinary one,
so only a deferral is ever held for the running turn's end unjudged."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      ;; Act.
      (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
      (zettel-workspace-itest--await-call daemon "SubmitPrompt")
      ;; Assert.
      (should-not (zettel-workspace-itest--body-field
                   (zettel-workspace-itest-composer--submit-body daemon) 'delivery)))))

;;;; ---- Finding 48: the REAL command sites, not `zettel-workspace--send' by keyword ----
;;
;; The twelve origin tests above call `zettel-workspace--send' with the keyword
;; directly.  Each deftest below drives the actual production command
;; function instead, so the assertion is that THAT site passes its own
;; value -- every git/gh boundary and interactive reader it touches is
;; stubbed with `cl-letf', and none of them runs real git.

;; audit-3 #48
(ert-deftest zettel-workspace-itest-composer-update-pr-command-site-sends-its-own-text-and-origin ()
  "`zettel-workspace-update-pr', the REAL command entry point, sends its own text."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                 (lambda () zettel-workspace-itest-composer--ws))
                ((symbol-function 'zettel-workspace--ws-current-log-name)
                 (lambda () zettel-workspace-itest-composer--ws)))
        ;; Act.
        (zettel-workspace-update-pr)
        (zettel-workspace-itest--await-call daemon "SubmitPrompt")
        ;; Assert.
        (let ((body (zettel-workspace-itest-composer--submit-body daemon)))
          (should (equal (car (zettel-workspace-itest-composer--text-blocks body))
                         zettel-workspace-update-pr-prompt))
          (should (equal (zettel-workspace-itest--body-field body 'origin)
                         "PROMPT_ORIGIN_COMMAND_UPDATE_PR")))))))

;; audit-3 #48
(ert-deftest zettel-workspace-itest-composer-explain-command-site-sends-its-own-text-and-origin ()
  "`zettel-workspace-explain', the REAL command entry point, sends its own text.
Stubs the editor-context boundary (`zettel-workspace--context-reference') so the
assertion is about the SEND SITE, not about magit/region detection."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                 (lambda () zettel-workspace-itest-composer--ws))
                ((symbol-function 'zettel-workspace--ws-current-log-name)
                 (lambda () zettel-workspace-itest-composer--ws))
                ((symbol-function 'zettel-workspace--context-reference)
                 (lambda () "some/file.el:42")))
        ;; Act.
        (zettel-workspace-explain)
        (zettel-workspace-itest--await-call daemon "SubmitPrompt")
        ;; Assert.
        (let ((body (zettel-workspace-itest-composer--submit-body daemon)))
          (should (equal (car (zettel-workspace-itest-composer--text-blocks body))
                         (format zettel-workspace-explain-prompt-template "some/file.el:42")))
          (should (equal (zettel-workspace-itest--body-field body 'origin)
                         "PROMPT_ORIGIN_COMMAND_EXPLAIN_CONTEXT")))))))

;; audit-3 #48
(ert-deftest zettel-workspace-itest-composer-rebase-command-site-sends-its-own-text-and-origin-after-fetch ()
  "`zettel-workspace-rebase-onto-origin-master' sends its own text ONLY after
fetch.
Stubs the `zettel-workspace--async-git' boundary -- NO REAL GIT -- to answer as
though `git fetch origin' succeeded."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                 (lambda () zettel-workspace-itest-composer--ws))
                ((symbol-function 'zettel-workspace--ws-current-log-name)
                 (lambda () zettel-workspace-itest-composer--ws))
                ((symbol-function 'zettel-workspace--async-git)
                 (lambda (_label _root _args callback) (funcall callback t "stub fetch ok"))))
        ;; Act.
        (zettel-workspace-rebase-onto-origin-master)
        (zettel-workspace-itest--await-call daemon "SubmitPrompt")
        ;; Assert.
        (let ((body (zettel-workspace-itest-composer--submit-body daemon)))
          (should (equal (car (zettel-workspace-itest-composer--text-blocks body))
                         zettel-workspace-rebase-onto-origin-master-prompt))
          (should (equal (zettel-workspace-itest--body-field body 'origin)
                         "PROMPT_ORIGIN_COMMAND_REBASE")))))))

;; audit-3 #48
(ert-deftest zettel-workspace-itest-composer-create-or-update-pr-command-site-sends-its-own-text-and-origin ()
  "`zettel-workspace-create-or-update-pr', the REAL command entry point, sends its
own text.
With no composer draft to prefix, the sent text is exactly the built
/create-or-update-pr prompt string."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                 (lambda () zettel-workspace-itest-composer--ws))
                ((symbol-function 'zettel-workspace--ws-current-log-name)
                 (lambda () zettel-workspace-itest-composer--ws)))
        ;; Act.
        (zettel-workspace-create-or-update-pr)
        (zettel-workspace-itest--await-call daemon "SubmitPrompt")
        ;; Assert.
        (let ((body (zettel-workspace-itest-composer--submit-body daemon)))
          (should (equal (car (zettel-workspace-itest-composer--text-blocks body))
                         (zettel-workspace--build-create-or-update-pr-prompt
                          nil zettel-workspace-itest-composer--ws)))
          (should (equal (zettel-workspace-itest--body-field body 'origin)
                         "PROMPT_ORIGIN_COMMAND_CREATE_OR_UPDATE_PR")))))))

;; audit-3 #48
(ert-deftest zettel-workspace-itest-composer-send-and-hide-command-site-sends-its-own-origin ()
  "`zettel-workspace-send-and-hide', the REAL command entry point, sends its own
origin.
Stubs the panel-closing boundary (`zettel-workspace--on-simple-close') -- window
layout
is not what this assertion is about."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "run the tests")))
        (unwind-protect
            (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                       (lambda () zettel-workspace-itest-composer--ws))
                      ((symbol-function 'zettel-workspace--ws-current-log-name)
                       (lambda () zettel-workspace-itest-composer--ws))
                      ((symbol-function 'zettel-workspace--on-simple-close) (lambda (&optional _ws) nil)))
              ;; Act.
              (zettel-workspace-send-and-hide)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              ;; Assert.
              (let ((body (zettel-workspace-itest-composer--submit-body daemon)))
                (should (equal (car (zettel-workspace-itest-composer--text-blocks body))
                               "run the tests"))
                (should (equal (zettel-workspace-itest--body-field body 'origin)
                               "PROMPT_ORIGIN_USER_SENT_AND_HIDE"))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

;; audit-3 #48
(ert-deftest zettel-workspace-itest-composer-send-with-metaprompt-command-site-sends-its-own-origin-and-composed-text ()
  "`zettel-workspace-send-with-metaprompt', the REAL command entry point, sends its
own origin.
The composed text carries the metaprompt read-directive prepended, exactly
as `zettel-workspace--prepare-input' with FORCE-METAPROMPT builds it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "run the tests")))
        (unwind-protect
            (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                       (lambda () zettel-workspace-itest-composer--ws))
                      ((symbol-function 'zettel-workspace--ws-current-log-name)
                       (lambda () zettel-workspace-itest-composer--ws)))
              (let ((expected (zettel-workspace--prepare-input
                               zettel-workspace-itest-composer--ws "run the tests" t)))
                ;; Act.
                (zettel-workspace-send-with-metaprompt)
                (zettel-workspace-itest--await-call daemon "SubmitPrompt")
                ;; Assert.
                (let ((body (zettel-workspace-itest-composer--submit-body daemon)))
                  (should (equal (car (zettel-workspace-itest-composer--text-blocks body)) expected))
                  (should (equal (zettel-workspace-itest--body-field body 'origin)
                                 "PROMPT_ORIGIN_USER_SENT_WITH_METAPROMPT")))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

;; audit-3 #48
(ert-deftest zettel-workspace-itest-composer-fire-metaprompt-read-command-site-sends-its-own-origin ()
  "`zettel-workspace--fire-metaprompt-read', the REAL command entry point, sends
its own origin.
The programmatic re-read carries the meta-wrapped read-directive as its
whole text, with no user text riding along."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((expected (zettel-workspace--meta-wrap
                       (zettel-workspace--command-prefix-for zettel-workspace-itest-composer--ws))))
        ;; Act.
        (zettel-workspace--fire-metaprompt-read zettel-workspace-itest-composer--ws)
        (zettel-workspace-itest--await-call daemon "SubmitPrompt")
        ;; Assert.
        (let ((body (zettel-workspace-itest-composer--submit-body daemon)))
          (should (equal (car (zettel-workspace-itest-composer--text-blocks body)) expected))
          (should (equal (zettel-workspace-itest--body-field body 'origin)
                         "PROMPT_ORIGIN_METAPROMPT_READ")))))))

;; audit-3 #49
(ert-deftest zettel-workspace-itest-composer-merging-refusal-does-not-push-history ()
  "A `merging' refusal must NOT push history: nothing was ever sent.
fanout §10: only success `:turn' clears the input and pushes history; a
refusal that pushed anyway would let the refused text pollute history
recall as though it had been delivered."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "SubmitPrompt" '((error . ((merging . ())))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "run the tests")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (setq zettel-workspace--input-history (list "sentinel-untouched")))
              ;; Act.
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest-composer--await-log daemon "elisp.input.refused-merging" "warn")
              ;; Assert: history's head is UNCHANGED.
              (should (equal (buffer-local-value 'zettel-workspace--input-history buf)
                             (list "sentinel-untouched"))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

;; audit-3 #50
(ert-deftest zettel-workspace-itest-composer-unknown-error-arm-message-names-the-arm ()
  "The generic refusal `message' names the exact refusing ARM, not just \"refused\".
input.el: `(message \"zettel: submission refused (%S)\" arm)' -- a
message that dropped the arm would tell the user nothing about WHICH
refusal happened.

The arm scripted here must be one the composer has NO treatment for, so
it genuinely reaches that branch.  It was `no_session', which is handled
on its own terms now (owner's report, 2026-09-14); `unknown_workspace'
takes its place and the subject of the test is unchanged."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "SubmitPrompt"
                              '((error . ((unknownWorkspace . ())))))
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((messages nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (if args (apply #'format fmt args) fmt) messages)
                     nil)))
          ;; Act.
          (zettel-workspace--send :user-sent "run the tests" zettel-workspace-itest-composer--ws)
          (zettel-workspace-itest--await-call daemon "SubmitPrompt")
          (zettel-workspace-itest--wait-until
           (lambda () (member "zettel: submission refused (:unknown-workspace)" messages))
           nil "the arm-naming refusal message")
          ;; Assert: the EXACT message, naming the arm.
          (should (member "zettel: submission refused (:unknown-workspace)" messages)))))))

;; audit-3 #51 (RULED, fixed in parallel -- EXPECTED RED until that lands)
(ert-deftest zettel-workspace-itest-composer-explicit-text-send-does-not-erase-the-unrelated-draft ()
  "A command send with EXPLICIT text must NOT erase the composer's unrelated draft.
Teamlead ruling (frozen, not re-litigated): only a send SOURCED FROM THE
COMPOSER BUFFER clears it on acceptance; `zettel-workspace-update-pr' sends its
own fixed text, so the user's unrelated \"my draft\" must survive the ack.
`--input-accepted' currently erases unconditionally, so this is EXPECTED
RED until the parallel fix lands."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "my draft")))
        (unwind-protect
            (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                       (lambda () zettel-workspace-itest-composer--ws))
                      ((symbol-function 'zettel-workspace--ws-current-log-name)
                       (lambda () zettel-workspace-itest-composer--ws)))
              ;; Act: a command site with its OWN explicit text.
              (zettel-workspace-update-pr)
              (zettel-workspace-itest--await-call daemon "SubmitPrompt")
              (zettel-workspace-itest-composer--await-log daemon "elisp.input.accepted" nil)
              ;; Assert: the unrelated draft SURVIVES the accepted send.
              (should (equal (with-current-buffer buf (buffer-string)) "my draft")))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(declare-function zettel-workspace-discard-input "input")
(declare-function zettel-workspace--history-prev "history")

(ert-deftest zettel-workspace-itest-composer-discard-empties-the-composer ()
  "`zettel-workspace-discard-input' leaves the composer empty."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "this draft is going nowhere")))
        (unwind-protect
            (progn
              ;; Act.
              (with-current-buffer buf (call-interactively #'zettel-workspace-discard-input))
              ;; Assert.
              (should (equal (with-current-buffer buf (buffer-string)) "")))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-discard-submits-nothing ()
  "A discard sends no SubmitPrompt to the daemon."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "this draft is going nowhere")))
        (unwind-protect
            (progn
              ;; Act.
              (with-current-buffer buf (call-interactively #'zettel-workspace-discard-input))
              ;; Assert.
              (should (null (zettel-workspace-itest--calls daemon "SubmitPrompt"))))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(ert-deftest zettel-workspace-itest-composer-history-recall-restores-the-last-submitted-prompt ()
  "After an accepted send empties the composer, history recall puts the prompt
back."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-composer--with-composer daemon 'open ref
      (ignore ref)
      (let ((buf (zettel-workspace-itest-composer--make-buffer
                  zettel-workspace-itest-composer--ws "remember this one for the history")))
        (unwind-protect
            (progn
              (zettel-workspace--send :user-sent nil zettel-workspace-itest-composer--ws)
              (zettel-workspace-itest--wait-until
               (lambda () (equal (with-current-buffer buf (buffer-string)) ""))
               nil "the daemon's acceptance to clear the composer")
              ;; Act.
              (with-current-buffer buf (zettel-workspace--history-prev))
              ;; Assert.
              (should (equal (with-current-buffer buf (buffer-string))
                             "remember this one for the history")))
          (zettel-workspace-itest-composer--kill-buffer zettel-workspace-itest-composer--ws buf))))))

(provide 'test-integration-composer)

;;; test-integration-composer.el ends here
