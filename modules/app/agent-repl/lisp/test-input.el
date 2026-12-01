;;; test-input.el --- ERT tests for agent-repl input.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   AGENT_REPL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-input.el -f ert-run-tests-batch-and-exit
;;
;; SubmitPrompt is stubbed with a function that records its request and
;; invokes the caller's callback SYNCHRONOUSLY, so each answer arm -- a
;; minted turn, a resolved command panel, a recognized-but-unsupported
;; command, the merging refusal, and a transport failure -- is exercised
;; deterministically with no daemon anywhere.
;;
;; WHAT THESE TESTS ARE REALLY ASSERTING, in the two places it matters:
;; that a REFUSAL never costs the user their text, and that every send site
;; sends its OWN origin -- the vocabulary is closed and durable precisely so
;; a stored turn traces back to the editor situation that caused it, and a
;; site sending the wrong value silently corrupts that record.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Fixtures ----

(defvar agent-repl-test-input--submitted nil
  "SubmitPrompt requests received, oldest first.")

(defvar agent-repl-test-input--refusals nil
  "Handover refusals handed to host.el, as (WS ARM-PLIST).")

(defvar agent-repl-test-input--held-deliveries nil
  "The delivery each held-prompt ingress write carried, newest first.")

(defvar agent-repl-test-input--queued nil
  "Prompts written to the held-prompt ingress, as (WS SAID ORIGIN KEY).")

(defvar agent-repl-test-input--hold-error nil
  "When non-nil, the stubbed ingress write signals this error.")

(defvar agent-repl-test-input--messages nil
  "Strings passed to `message' during a test.")

(defvar agent-repl-test-input--interactions nil
  "Every interaction the composer reported, newest first, as (WS KIND).")

(defvar agent-repl-test-input--retries nil
  "Workspaces an empty send asked for the vendor-error retry now, newest first.")

(defvar agent-repl-test-input--notices nil
  "Notices the composer handed its page, newest first.")

(defvar agent-repl-test-input--answer nil
  "The scripted answer: `(:response PLIST)' or `(:failure PLIST)'.")

(defvar agent-repl-test-input--gate :open
  "The composer gate the stubbed host reports.")

(defvar agent-repl-test-input--buffer nil
  "The composer buffer for the workspace under test.")

(defconst agent-repl-test-input--ref '(:id "ws-id-1" :dir "/tmp/agent-repl-test/ws-1")
  "The decoded `WorkspaceRef' production must echo verbatim.")

(defun agent-repl-test-input--turn-answer (&optional id)
  "Return a scripted minted-turn success."
  (list :response (list :arm :success
                        :value (list :arm :turn
                                     :value (list :turn (list :value (or id "turn-1")))))))

(defvar agent-repl-test-input--gone nil
  "Image paths whose files the current test says are gone.")

(defmacro agent-repl-test-input--with (&rest body)
  "Run BODY against a live composer buffer with the wire stubbed.
The buffer is a real `agent-repl-input-mode' buffer, because the
images in its text are buffer state and a fake would not exercise them.
The notices it hands its page are captured in
`agent-repl-test-input--notices'."
  (declare (indent 0))
  `(let ((agent-repl-test-input--submitted nil)
         (agent-repl-test-input--gone nil)
         (agent-repl-test-input--queued nil)
         (agent-repl-test-input--held-deliveries nil)
         (agent-repl-test-input--hold-error nil)
         (agent-repl-test-input--refusals nil)
         (agent-repl-test-input--messages nil)
         (agent-repl-test-input--retries nil)
         (agent-repl-test-input--interactions nil)
         ;; NO COMMAND RUNS around a test's own edits, whatever ran the
         ;; suite, so the composer's typing hook reports only where a test
         ;; binds `this-command' itself (`agent-repl--input-typed-on-change').
         (this-command nil)
         (agent-repl-test-input--notices nil)
         (agent-repl-test-input--answer (agent-repl-test-input--turn-answer))
         (agent-repl-test-input--gate :open)
         (agent-repl-test-input--buffer nil))
     (unwind-protect
         (progn
           (setq agent-repl-test-input--buffer
                 (generate-new-buffer " *agent-repl-test-composer*"))
           (with-current-buffer agent-repl-test-input--buffer
             (agent-repl-input-mode)
             (setq-local agent-repl--owning-workspace "ws-one"))
           (cl-letf* (((symbol-function 'agent-repl--ws-current-name) (lambda () "ws-one"))
                      ;; The page the composer's notices go to.
                      ((symbol-function 'agent-repl-webhost-show-editor-notice)
                       (lambda (_ws text) (push text agent-repl-test-input--notices) t))
                      ;; Images name files no test writes: each is present
                      ;; unless a test says its file is gone.
                      ((symbol-function 'agent-repl--input-image-present-p)
                       (lambda (path) (not (member path agent-repl-test-input--gone))))
                      ((symbol-function 'agent-repl--ws-current-log-name) (lambda () "ws-one"))
                      ((symbol-function 'agent-repl--ws-get)
                       (lambda (_ws key)
                         (pcase key
                           (:input-buffer agent-repl-test-input--buffer)
                           (:project-dir "/tmp/agent-repl-test/ws-1")
                           (_ nil))))
                      ((symbol-function 'agent-repl--ws-log-routable-p)
                       (lambda (ws) (and (stringp ws)
                                         (not (member ws '("main" "none"))))))
                      ((symbol-function 'agent-repl--workspace-log-identity)
                       (lambda (ws)
                         (list :project-dir (format "/tmp/agent-repl-test/%s" ws)
                               :workspace-id (format "id-%s" ws))))
                      ((symbol-function 'agent-repl-host-ref)
                       (lambda (_ws) agent-repl-test-input--ref))
                      ((symbol-function 'agent-repl-host-conn) (lambda (_ws) 'test-conn))
                      ((symbol-function 'agent-repl-link-primary) (lambda () 'test-conn))
                      ((symbol-function 'agent-repl-host-composer-gate)
                       (lambda (_ws) agent-repl-test-input--gate))
                      ((symbol-function 'agent-repl--history-push) (lambda (&optional _t) nil))
                      ((symbol-function 'agent-repl--history-reset) (lambda () nil))
                      ((symbol-function 'agent-repl--history-save) (lambda (_ws) nil))
                      ((symbol-function 'agent-repl--kickoff-prompt-summary)
                       (lambda (_ws _raw) nil))
                      ((symbol-function 'agent-repl-host-handle-refusal)
                       (lambda (ws arm)
                         (push (list ws arm) agent-repl-test-input--refusals)))
                      ((symbol-function 'agent-repl-held-ingress-write)
                       (lambda (ws said origin key &optional delivery)
                         (when agent-repl-test-input--hold-error
                           (signal (car agent-repl-test-input--hold-error)
                                   (cdr agent-repl-test-input--hold-error)))
                         (push (list ws said origin key)
                               agent-repl-test-input--queued)
                         (push delivery agent-repl-test-input--held-deliveries)
                         (format "/state/held-prompts/held_x_%s.json" key)))
                      ((symbol-function 'run-at-time) (lambda (&rest _) nil))
                      ((symbol-function 'agent-repl--register-timer)
                       (lambda (_key timer) timer))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (if args (apply #'format fmt args) fmt)
                               agent-repl-test-input--messages)
                         nil))
                      ((symbol-function 'agent-repl-verb-retry-vendor-error)
                       (lambda (ws) (push ws agent-repl-test-input--retries)))
                      ((symbol-function 'agent-repl-host-report-interaction)
                       (lambda (ws kind) (push (list ws kind) agent-repl-test-input--interactions)))
                      ((symbol-function 'agent-repl-rpc-submit-prompt)
                       (lambda (_conn request &rest keys)
                         (push request agent-repl-test-input--submitted)
                         (let ((failure (plist-get agent-repl-test-input--answer :failure)))
                           (if failure
                               (funcall (plist-get keys :on-failure) failure)
                             (funcall (plist-get keys :on-response)
                                      (plist-get agent-repl-test-input--answer
                                                 :response)))))))
             ,@body))
       (when (buffer-live-p agent-repl-test-input--buffer)
         (kill-buffer agent-repl-test-input--buffer)))))

(defun agent-repl-test-input--type (text)
  "Put TEXT into the composer buffer."
  (with-current-buffer agent-repl-test-input--buffer
    (erase-buffer)
    (insert text)))

(defun agent-repl-test-input--composer-text ()
  "Return the composer buffer's current contents."
  (with-current-buffer agent-repl-test-input--buffer (buffer-string)))

(defun agent-repl-test-input--request ()
  "Return the single recorded SubmitPrompt request."
  (car agent-repl-test-input--submitted))

(defun agent-repl-test-input--blocks ()
  "Return the recorded request's `UserSaid' content blocks."
  (plist-get (plist-get (plist-get (agent-repl-test-input--request) :said) :content)
             :blocks))

;;;; ---- Whose text was sent (audit-3 #51) ----

;; THE COMPOSER FITS ITS WINDOW TO ITS TEXT on every edit
;; (`agent-repl--input-fit-on-change').

(ert-deftest agent-repl-input-an-edit-fits-the-shown-composer ()
  "An edit to a composer on screen fits its window, for its workspace."
  (agent-repl-test-input--with
    (let ((fits nil)
          (wconf (current-window-configuration)))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl-window-fit-input)
                     (lambda (ws win) (push (list ws win) fits))))
            (set-window-buffer (selected-window) agent-repl-test-input--buffer)
            (with-current-buffer agent-repl-test-input--buffer (insert "x"))
            (should (equal fits (list (list "ws-one" (selected-window))))))
        (set-window-configuration wconf)))))

(ert-deftest agent-repl-input-an-edit-to-a-hidden-composer-fits-nothing ()
  "An edit to a composer on no window has no window to fit."
  (agent-repl-test-input--with
    (let ((fits nil))
      (cl-letf (((symbol-function 'agent-repl-window-fit-input)
                 (lambda (&rest args) (push args fits))))
        (with-current-buffer agent-repl-test-input--buffer (insert "x"))
        (should-not fits)))))

(ert-deftest agent-repl-input-a-composer-send-clears-the-composer ()
  "The words that went out came out of here, so here is emptied."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "my draft")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) ""))))

(ert-deftest agent-repl-input-a-composer-send-stamps-the-prompted-time ()
  "A from-composer send records when the user prompted the workspace."
  (agent-repl-test-input--with
    (let ((puts nil))
      (cl-letf (((symbol-function 'agent-repl--ws-put)
                 (lambda (ws key val) (push (list ws key val) puts))))
        (agent-repl-test-input--type "my draft")
        (agent-repl--send :user-sent))
      (let ((stamp (seq-find (lambda (p) (eq (nth 1 p) :composer-prompted-at)) puts)))
        (should stamp)
        (should (equal (car stamp) "ws-one"))
        (should (floatp (nth 2 stamp)))))))

(ert-deftest agent-repl-input-an-explicit-text-send-does-not-stamp-the-prompted-time ()
  "A canned command is not the user prompting from the composer."
  (agent-repl-test-input--with
    (let ((puts nil))
      (cl-letf (((symbol-function 'agent-repl--ws-put)
                 (lambda (ws key val) (push (list ws key val) puts))))
        (agent-repl--send :command-update-pr "update the pr"))
      (should-not (seq-find (lambda (p) (eq (nth 1 p) :composer-prompted-at)) puts)))))

(ert-deftest agent-repl-input-a-user-send-reports-the-interaction ()
  "A prompt the user sends is their interaction with the workspace."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "my draft")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (equal agent-repl-test-input--interactions '(("ws-one" :composer-typed))))))

(ert-deftest agent-repl-input-a-canned-send-reports-the-interaction ()
  "A canned command the user runs is a prompt they sent, so it reports too."
  (agent-repl-test-input--with
    ;; Act
    (agent-repl--send :command-update-pr "update the pr")
    ;; Assert
    (should (equal agent-repl-test-input--interactions '(("ws-one" :composer-typed))))))

(ert-deftest agent-repl-input-a-queue-drain-reports-no-interaction ()
  "A deferred prompt's drain is not the user writing now, so it reports nothing."
  (agent-repl-test-input--with
    ;; Act
    (agent-repl--send agent-repl--prompt-queue-drain-origin "written earlier")
    ;; Assert
    (should-not agent-repl-test-input--interactions)))

(ert-deftest agent-repl-input-an-empty-send-reports-no-interaction ()
  "An empty composer sends nothing, so it reports nothing."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "   ")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not agent-repl-test-input--interactions)))

(ert-deftest agent-repl-input-an-edit-under-a-command-reports-the-interaction ()
  "An edit the user's command makes in the composer is their typing."
  (agent-repl-test-input--with
    ;; Act
    (with-current-buffer agent-repl-test-input--buffer
      (let ((this-command 'self-insert-command))
        (insert "a")))
    ;; Assert
    (should (equal agent-repl-test-input--interactions '(("ws-one" :composer-typed))))))

(ert-deftest agent-repl-input-an-edit-under-no-command-reports-nothing ()
  "Text the editor inserts by itself, under no command, is no interaction."
  (agent-repl-test-input--with
    ;; Act
    (with-current-buffer agent-repl-test-input--buffer
      (let ((this-command nil))
        (insert "a restored draft")))
    ;; Assert
    (should-not agent-repl-test-input--interactions)))

(ert-deftest agent-repl-input-an-explicit-text-send-keeps-the-draft ()
  "A canned command composed its own words and must not eat an unrelated draft."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "my draft")
    ;; Act
    (agent-repl--send :command-update-pr "update the pr")
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) "my draft"))))

(ert-deftest agent-repl-input-an-explicit-text-send-still-sends-its-own-text ()
  "The draft is untouched precisely because it was never what went out."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "my draft")
    ;; Act
    (agent-repl--send :command-update-pr "update the pr")
    ;; Assert
    (should (equal (plist-get (plist-get (car (agent-repl-test-input--blocks)) :value) :text)
                   "update the pr"))))

(ert-deftest agent-repl-input-an-explicit-text-send-still-pushes-history ()
  "The ring records what was SENT, and a canned prompt was sent."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "my draft")
    (let ((pushed nil))
      (cl-letf (((symbol-function 'agent-repl--history-push)
                 (lambda (&optional text) (push text pushed))))
        ;; Act
        (agent-repl--send :command-update-pr "update the pr"))
      ;; Assert
      (should (equal pushed '("update the pr"))))))

(ert-deftest agent-repl-input-an-explicit-text-send-does-not-reset-history-position ()
  "A surviving draft keeps whatever navigation state it had."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "my draft")
    (let ((reset 0))
      (cl-letf (((symbol-function 'agent-repl--history-reset)
                 (lambda () (cl-incf reset))))
        ;; Act
        (agent-repl--send :command-update-pr "update the pr"))
      ;; Assert
      (should (equal reset 0)))))

(ert-deftest agent-repl-input-an-explicit-text-send-leaves-the-draft-images ()
  "A caller-composed prompt never carried the draft's images, so they stay."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--compose "my draft" '("/tmp/a.png"))
    ;; Act
    (agent-repl--send :command-update-pr "update the pr")
    ;; Assert
    (should (equal (agent-repl-test-input--blocks)
                   (list (agent-repl-test-input--words-block "update the pr"))))
    (should (equal (length (agent-repl-input-attachments "ws-one")) 1))))

(ert-deftest agent-repl-input-a-command-panel-answer-to-an-explicit-send-keeps-the-draft ()
  "Every accepted arm follows the same rule, not just the minted turn."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "my draft")
    (setq agent-repl-test-input--answer
          (list :response (list :arm :success
                                :value (list :arm :command-panel :value nil))))
    ;; Act
    (agent-repl--send :command-update-pr "update the pr")
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) "my draft"))))

;;;; ---- The optimistic clear (owner ruling) ----

(ert-deftest agent-repl-input-a-composer-send-clears-before-the-daemon-answers ()
  "A from-buffer submit erases the composer at dispatch, not on the ack."
  (agent-repl-test-input--with
    ;; Arrange -- the wire records the request but NEVER answers.
    (agent-repl-test-input--type "my draft")
    (cl-letf (((symbol-function 'agent-repl-rpc-submit-prompt)
               (lambda (_conn request &rest _keys)
                 (push request agent-repl-test-input--submitted))))
      ;; Act
      (agent-repl--send :user-sent)
      ;; Assert -- cleared even though no callback ever fired.
      (should (equal (agent-repl-test-input--composer-text) "")))))

(ert-deftest agent-repl-input-a-composer-send-pushes-history-before-the-daemon-answers ()
  "A from-buffer submit records RAW at dispatch, not on the ack."
  (agent-repl-test-input--with
    ;; Arrange -- capture pushes; the wire never answers.
    (agent-repl-test-input--type "my draft")
    (let ((pushed nil))
      (cl-letf (((symbol-function 'agent-repl--history-push)
                 (lambda (&optional text) (push text pushed)))
                ((symbol-function 'agent-repl-rpc-submit-prompt)
                 (lambda (_conn request &rest _keys)
                   (push request agent-repl-test-input--submitted))))
        ;; Act
        (agent-repl--send :user-sent))
      ;; Assert -- RAW is on the ring before any response.
      (should (equal pushed '("my draft"))))))

(ert-deftest agent-repl-input-a-composer-send-success-ack-does-not-double-push-history ()
  "The optimistic clear already recorded RAW, so the success ack must not re-push."
  (agent-repl-test-input--with
    ;; Arrange -- the default answer is a minted-turn success.
    (agent-repl-test-input--type "my draft")
    (let ((pushed nil))
      (cl-letf (((symbol-function 'agent-repl--history-push)
                 (lambda (&optional text) (push text pushed))))
        ;; Act -- dispatch AND the synchronous success ack both run.
        (agent-repl--send :user-sent))
      ;; Assert -- exactly one push across the whole submission.
      (should (equal pushed '("my draft"))))))

(ert-deftest agent-repl-input-a-composer-send-success-ack-does-not-error-on-empty-composer ()
  "The success ack runs against an already-emptied composer without erroring."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "my draft")
    ;; Act -- dispatch clears; the synchronous success ack follows.
    (agent-repl--send :user-sent)
    ;; Assert -- still empty, no error was raised reaching this point.
    (should (equal (agent-repl-test-input--composer-text) ""))))

(ert-deftest agent-repl-input-a-composer-send-transport-failure-holds-the-said ()
  "The erased draft is not lost: the held-prompt ingress carries the said."
  (agent-repl-test-input--with
    ;; Arrange -- the wire fails.
    (agent-repl-test-input--type "my draft")
    (setq agent-repl-test-input--answer
          (list :failure (list :kind :transport :message "no daemon")))
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert -- one held entry carrying the full said.
    (should (equal (length agent-repl-test-input--queued) 1))
    (pcase-let ((`(,_ws ,said ,_origin ,_key)
                 (car agent-repl-test-input--queued)))
      (should (equal (plist-get (plist-get (car (plist-get (plist-get said :content) :blocks))
                                           :value)
                                :text)
                     "my draft")))))

(ert-deftest agent-repl-input-a-canned-send-does-not-erase-the-draft-before-the-ack ()
  "A canned command never clears the composer optimistically (audit-3 #51 guard)."
  (agent-repl-test-input--with
    ;; Arrange -- an unrelated draft; the wire never answers.
    (agent-repl-test-input--type "my draft")
    (cl-letf (((symbol-function 'agent-repl-rpc-submit-prompt)
               (lambda (_conn request &rest _keys)
                 (push request agent-repl-test-input--submitted))))
      ;; Act
      (agent-repl--send :command-update-pr "update the pr")
      ;; Assert -- the draft survives dispatch untouched.
      (should (equal (agent-repl-test-input--composer-text) "my draft")))))

(ert-deftest agent-repl-input-a-whitespace-only-send-does-not-clear-or-record ()
  "An empty submission clears nothing and records nothing -- there was no prompt."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "   \n\t ")
    (let ((pushed nil))
      (cl-letf (((symbol-function 'agent-repl--history-push)
                 (lambda (&optional text) (push text pushed))))
        ;; Act
        (should-not (agent-repl--send :user-sent)))
      ;; Assert -- composer intact, nothing pushed.
      (should (equal (agent-repl-test-input--composer-text) "   \n\t "))
      (should (null pushed)))))

;;;; ---- The uuid ----

(ert-deftest agent-repl-input-uuid-has-the-rfc-4122-shape ()
  "The idempotency key is a canonical 8-4-4-4-12 hex UUID."
  (should (string-match-p
           "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{12\\}\\'"
           (agent-repl--uuid))))

(ert-deftest agent-repl-input-uuid-states-version-4 ()
  "The version nibble is 4: the key is a random UUID, and says so."
  (should (eq (aref (agent-repl--uuid) 14) ?4)))

(ert-deftest agent-repl-input-uuid-states-the-rfc-variant ()
  "The variant nibble is one of 8/9/a/b, as RFC 4122 requires."
  (should (memq (aref (agent-repl--uuid) 19) '(?8 ?9 ?a ?b))))

(ert-deftest agent-repl-input-uuid-is-fresh-each-call ()
  "A retried request must not reuse a key, so each call mints a new one."
  (should-not (equal (agent-repl--uuid) (agent-repl--uuid))))

;;;; ---- The gate: one test per arm of the fixed vocabulary ----

(ert-deftest agent-repl-input-gate-open-sends ()
  "An open composer submits."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--gate :open)
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (agent-repl-test-input--request))))

(ert-deftest agent-repl-input-gate-merging-refuses ()
  "A merge owns the session: the submission is refused and no rpc is sent."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--gate :merging)
    (agent-repl-test-input--type "hello")
    (should-error (agent-repl--send :user-sent) :type 'user-error)
    (should-not agent-repl-test-input--submitted)))

(ert-deftest agent-repl-input-gate-merging-keeps-the-text ()
  "A gate refusal costs the user nothing they wrote."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--gate :merging)
    (agent-repl-test-input--type "hello")
    (ignore-errors (agent-repl--send :user-sent))
    (should (equal (agent-repl-test-input--composer-text) "hello"))))

(ert-deftest agent-repl-input-gate-merging-draws-its-own-message ()
  "The merging refusal draws the arm's fixed message, not a composed one."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--gate :merging)
    (agent-repl-test-input--type "hello")
    (should (equal (cdr (should-error (agent-repl--send :user-sent) :type 'user-error))
                   '("composer closed: a merge owns this session")))))

(ert-deftest agent-repl-input-gate-draining-refuses ()
  "A draining daemon closes the composer."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--gate :draining)
    (agent-repl-test-input--type "hello")
    (should (equal (cdr (should-error (agent-repl--send :user-sent) :type 'user-error))
                   '("composer closed: daemon draining")))
    (should-not agent-repl-test-input--submitted)))

(ert-deftest agent-repl-input-gate-restarting-refuses ()
  "A restarting session closes the composer."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--gate :restarting)
    (agent-repl-test-input--type "hello")
    (should (equal (cdr (should-error (agent-repl--send :user-sent) :type 'user-error))
                   '("composer closed: restarting")))
    (should-not agent-repl-test-input--submitted)))

(ert-deftest agent-repl-input-gate-no-session-sends ()
  "SubmitPrompt has no precondition: the daemon starts the session."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--gate :no-session)
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (agent-repl-test-input--request))))

(ert-deftest agent-repl-input-gate-terminal-sends ()
  "A terminal session simply submits: the daemon revives it implicitly."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--gate :terminal)
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (agent-repl-test-input--request))))

(ert-deftest agent-repl-input-gate-unknown-sends ()
  "With no host push yet the daemon is still the authority: it submits."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--gate :unknown)
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (agent-repl-test-input--request))))

;;;; ---- The request's required fields ----

(ert-deftest agent-repl-input-submit-echoes-the-workspace-ref ()
  "The workspace ref is REQUIRED and travels verbatim, never rebuilt."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (equal (plist-get (agent-repl-test-input--request) :workspace)
                   agent-repl-test-input--ref))))

(ert-deftest agent-repl-input-submit-carries-an-idempotency-key ()
  "Every submission carries a key so a retry is not a second turn."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (stringp (plist-get (agent-repl-test-input--request) :idempotency-key)))))

(ert-deftest agent-repl-input-submit-correlates-the-request-and-response ()
  "SubmitPrompt logs use the wire idempotency key as their request id."
  (agent-repl-test-input--with
    ;; Arrange
    (let (seen)
      (cl-letf (((symbol-function 'agent-repl--emit-log-record)
                 (lambda (_ws _level _verbosity fmt _args &rest _)
                   (push (list (agent-repl-log-site-template fmt)
                               agent-repl--log-context-workspace
                               agent-repl--log-context-request-id)
                         seen))))
        ;; Act
        (agent-repl--input-submit
         "ws-one" (list :content (list :blocks nil))
         :user-sent "hello" "request-1" t)
        ;; Assert
        (should (> (length seen) 1))
        (should (cl-every (lambda (entry)
                            (and (equal (nth 1 entry) "ws-one")
                                 (equal (nth 2 entry) "request-1")))
                          seen))))))

(ert-deftest agent-repl-input-submit-carries-the-text-block ()
  "The composed text travels as one TextBlock."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--blocks)
                   (list (list :arm :text :value (list :text "hello")))))))

(ert-deftest agent-repl-input-submit-refuses-without-a-ref ()
  "A workspace with no daemon identity cannot be submitted for at all."
  (agent-repl-test-input--with
    (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (_ws) nil)))
      (agent-repl-test-input--type "hello")
      (should-error (agent-repl--send :user-sent))
      (should-not agent-repl-test-input--submitted))))

(ert-deftest agent-repl-input-refuses-an-origin-outside-the-vocabulary ()
  "The origin vocabulary is closed: an unknown value never reaches the wire."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (should-error (agent-repl--send :not-a-real-origin))
    (should-not agent-repl-test-input--submitted)))

(ert-deftest agent-repl-input-refuses-the-unspecified-origin ()
  "UNSPECIFIED has no elisp spelling to reach for by accident."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (should-error (agent-repl--send :unspecified))
    (should-not agent-repl-test-input--submitted)))

;;;; ---- Empty input ----

(ert-deftest agent-repl-input-empty-buffer-sends-nothing ()
  "RET on an empty composer dispatches nothing."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "")
    (should-not (agent-repl--send :user-sent))
    (should-not agent-repl-test-input--submitted)))

(ert-deftest agent-repl-input-whitespace-only-sends-nothing ()
  "Whitespace is not something to say."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "   \n\t ")
    (should-not (agent-repl--send :user-sent))
    (should-not agent-repl-test-input--submitted)))

;;;; ---- RET in an empty composer retries a failed turn now ----

(ert-deftest agent-repl-input-empty-composer-send-asks-for-the-retry-now ()
  "RET on an empty composer asks the workspace's shim for its retry now."
  (agent-repl-test-input--with
    ;; Arrange.
    (agent-repl-test-input--type "")
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal agent-repl-test-input--retries '("ws-one")))))

(ert-deftest agent-repl-input-whitespace-only-send-asks-for-the-retry-now ()
  "A composer holding only whitespace is empty, and RET retries."
  (agent-repl-test-input--with
    ;; Arrange.
    (agent-repl-test-input--type "  \n ")
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal agent-repl-test-input--retries '("ws-one")))))

(ert-deftest agent-repl-input-a-send-with-words-asks-for-no-retry ()
  "A prompt with words is itself the retry, so no retry is asked for."
  (agent-repl-test-input--with
    ;; Arrange.
    (agent-repl-test-input--type "carry on")
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should-not agent-repl-test-input--retries)
    (should agent-repl-test-input--submitted)))

(ert-deftest agent-repl-input-an-empty-supplied-prompt-asks-for-no-retry ()
  "Only the composer's RET retries: an empty prompt a caller composed does not."
  (agent-repl-test-input--with
    ;; Arrange.
    (agent-repl-test-input--type "my draft")
    ;; Act.
    (agent-repl--send :command-update-pr "   ")
    ;; Assert.
    (should-not agent-repl-test-input--retries)))

;;;; ---- Every send site's own origin ----

(ert-deftest agent-repl-input-origin-user-sent ()
  "`agent-repl-send' sends `:user-sent'."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl-send)
    (should (eq (plist-get (agent-repl-test-input--request) :origin) :user-sent))))

(ert-deftest agent-repl-input-origin-user-sent-and-hide ()
  "`agent-repl-send-and-hide' sends `:user-sent-and-hide'."
  (agent-repl-test-input--with
    (cl-letf (((symbol-function 'agent-repl--on-simple-close) (lambda (&optional _ws) nil)))
      (agent-repl-test-input--type "hello")
      (agent-repl-send-and-hide)
      (should (eq (plist-get (agent-repl-test-input--request) :origin)
                  :user-sent-and-hide)))))

(ert-deftest agent-repl-input-origin-user-sent-with-metaprompt ()
  "`agent-repl-send-with-metaprompt' sends `:user-sent-with-metaprompt'."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl-send-with-metaprompt)
    (should (eq (plist-get (agent-repl-test-input--request) :origin)
                :user-sent-with-metaprompt))))

(ert-deftest agent-repl-input-origin-user-sent-with-postfix ()
  "`agent-repl-send-with-postfix' sends `:user-sent-with-postfix'."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl-send-with-postfix)
    (should (eq (plist-get (agent-repl-test-input--request) :origin)
                :user-sent-with-postfix))))

(ert-deftest agent-repl-input-origin-user-sent-with-prefix ()
  "`agent-repl-send-with-prefix' sends `:user-sent-with-prefix'."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl-send-with-prefix)
    (should (eq (plist-get (agent-repl-test-input--request) :origin)
                :user-sent-with-prefix))))

(ert-deftest agent-repl-input-origin-metaprompt-read ()
  "`agent-repl--fire-metaprompt-read' sends `:metaprompt-read'."
  (agent-repl-test-input--with
    (agent-repl--fire-metaprompt-read "ws-one")
    (should (eq (plist-get (agent-repl-test-input--request) :origin) :metaprompt-read))))

(ert-deftest agent-repl-input-every-origin-has-one-site ()
  "The accepted vocabulary is exactly the fifteen Emacs send sites."
  (should (equal agent-repl--input-origins
                 '(:user-sent
                   :user-sent-and-hide
                   :user-sent-with-metaprompt
                   :user-sent-with-postfix
                   :user-sent-with-prefix
                   :metaprompt-read
                   :command-diff-analysis
                   :command-explain-context
                   :command-explain-prompt
                   :command-update-pr
                   :command-rebase
                   :command-create-or-update-pr
                   :deferred-prompt
                   :command-thread-background
                   :command-terminal-output))))

;;;; ---- Send-variant composition ----

(ert-deftest agent-repl-input-postfix-variant-appends-its-text ()
  "The postfix variant composes BEFORE submission, which is free."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl-send-with-postfix)
    (should (string-suffix-p agent-repl-send-postfix
                             (plist-get (plist-get (car (agent-repl-test-input--blocks))
                                                   :value)
                                        :text)))))

(ert-deftest agent-repl-input-prefix-variant-prepends-its-text ()
  "The prefix variant prepends its text to what was typed."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl-send-with-prefix)
    (should (string-prefix-p agent-repl-send-prefix
                             (plist-get (plist-get (car (agent-repl-test-input--blocks))
                                                   :value)
                                        :text)))))

(ert-deftest agent-repl-input-metaprompt-rides-inside-the-sentinel-markers ()
  "The read-directive is bracketed so the daemon strips it from the DRAWN row."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl-send-with-metaprompt)
    (let ((text (plist-get (plist-get (car (agent-repl-test-input--blocks)) :value) :text)))
      (should (string-prefix-p agent-repl--meta-open text))
      (should (string-match-p (regexp-quote agent-repl--meta-close) text))
      (should (string-suffix-p "hello" text)))))

(ert-deftest agent-repl-input-ordinary-send-carries-no-metaprompt ()
  "An ordinary send prepends nothing: the metaprompt is the system prompt."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl-send)
    (should (equal (plist-get (plist-get (car (agent-repl-test-input--blocks)) :value) :text)
                   "hello"))))

(ert-deftest agent-repl-input-metaprompt-skipped-for-a-slash-command ()
  "A slash command owns its own behavior, so the directive is not prepended."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "/clear")
    (agent-repl-send-with-metaprompt)
    (should (equal (plist-get (plist-get (car (agent-repl-test-input--blocks)) :value) :text)
                   "/clear"))))

;;;; ---- The answer arms ----

(ert-deftest agent-repl-input-turn-arm-clears-the-composer ()
  "A minted turn means the words are the daemon's now: the composer clears."
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--composer-text) ""))))

(ert-deftest agent-repl-input-turn-arm-runs-the-posthooks ()
  "The posthooks run on the minted-turn arm."
  (agent-repl-test-input--with
    (let* ((seen nil)
           (agent-repl-send-posthooks
            (list (cons "^hello$" (lambda (_ws raw) (setq seen raw))))))
      (agent-repl-test-input--type "hello")
      (agent-repl--send :user-sent)
      (should (equal seen "hello")))))

(ert-deftest agent-repl-input-command-panel-arm-clears-the-composer ()
  "A resolved panel is an ANSWER: nothing is awaited and the input clears."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :success
                       :value (:arm :command-panel :value (:arm :status :value nil)))))
    (agent-repl-test-input--type "/status")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--composer-text) ""))))

(ert-deftest agent-repl-input-command-panel-arm-runs-no-posthooks ()
  "No turn was minted, so there is nothing for a posthook to post-process."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :success
                       :value (:arm :command-panel :value (:arm :status :value nil)))))
    (let* ((ran nil)
           (agent-repl-send-posthooks
            (list (cons "" (lambda (_ws _raw) (setq ran t))))))
      (agent-repl-test-input--type "/status")
      (agent-repl--send :user-sent)
      (should-not ran))))

(ert-deftest agent-repl-input-command-refused-arm-clears-the-composer ()
  "A recognized-but-unsupported command is answered, so the input clears."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :success
                       :value (:arm :command-refused :value (:command "/agents")))))
    (agent-repl-test-input--type "/agents")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--composer-text) ""))))

(ert-deftest agent-repl-input-command-acted-arm-clears-the-composer ()
  "A session-acting command was acted on: answered, nothing awaited, so the
input clears."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :success :value (:arm :command-acted :value nil))))
    (agent-repl-test-input--type "/model opus")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--composer-text) ""))))

(ert-deftest agent-repl-input-command-acted-arm-runs-no-posthooks ()
  "No turn was minted, so there is nothing for a posthook to post-process."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :success :value (:arm :command-acted :value nil))))
    (let* ((ran nil)
           (agent-repl-send-posthooks
            (list (cons "" (lambda (_ws _raw) (setq ran t))))))
      (agent-repl-test-input--type "/model opus")
      (agent-repl--send :user-sent)
      (should-not ran))))

(ert-deftest agent-repl-input-duplicate-submission-restores-the-composer ()
  "A `duplicate_submission\\=' refusal restores the composer text.
The key was already accepted, so THIS submission was refused and its text
is owed back to the composer."
  ;; Arrange.
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :duplicate-submission :value nil)))))
    (agent-repl-test-input--type "hello")
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal (agent-repl-test-input--composer-text) "hello"))))

(ert-deftest agent-repl-input-duplicate-submission-holds-nothing ()
  "A duplicate key is an ANSWER, not an outage: nothing is queued for resend."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :duplicate-submission :value nil)))))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should-not agent-repl-test-input--queued)))

(ert-deftest agent-repl-input-duplicate-submission-states-the-key-was-accepted ()
  "The user is told plainly that the earlier submission stands."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :duplicate-submission :value nil)))))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (seq-some (lambda (text) (string-match-p "already accepted" text))
                      agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-duplicate-submission-routes-to-no-handover ()
  "It is a refusal about identity, not a handover: host.el is not involved."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :duplicate-submission :value nil)))))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should-not agent-repl-test-input--refusals)))

(ert-deftest agent-repl-input-bubble-refused-restores-the-composer ()
  "A `bubble_refused\\=' refusal restores the composer text.
The shim refused the bubble-addressed prompt, so nothing landed and the
user is left looking at exactly what they wrote."
  ;; Arrange.
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :not-deliverable :value nil)))))))
    (agent-repl-test-input--type "hello")
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal (agent-repl-test-input--composer-text) "hello"))))

(ert-deftest agent-repl-input-bubble-refused-holds-nothing ()
  "A re-drive would meet the same refusal, so nothing is queued."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :agent-busy :value nil)))))))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should-not agent-repl-test-input--queued)))

(ert-deftest agent-repl-input-bubble-refused-routes-to-no-handover ()
  "It is the shim's answer about an agent, not a handover: host.el is out."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :agent-busy :value nil)))))))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should-not agent-repl-test-input--refusals)))

(ert-deftest agent-repl-input-bubble-refused-not-deliverable-names-the-kind ()
  "The `not_deliverable' kind says there is no route to that agent."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :not-deliverable :value nil)))))))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (seq-some (lambda (text) (string-match-p "no route to that agent" text))
                      agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-bubble-refused-agent-busy-names-the-kind ()
  "The `agent_busy' kind says the addressed agent's own turn is running."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :agent-busy :value nil)))))))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (seq-some (lambda (text)
                        (string-match-p "that agent's own turn is running" text))
                      agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-bubble-refused-echoes-the-detail ()
  "The shim's own account rides into the echo area verbatim."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "no such agent kind" :kind (:arm :not-deliverable :value nil)))))))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (seq-some (lambda (text) (string-match-p "(no such agent kind)" text))
                      agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-bubble-refused-omits-an-empty-detail ()
  "An empty detail adds no empty parenthetical to the sentence."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :agent-busy :value nil)))))))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should-not (seq-some (lambda (text) (string-match-p "()" text))
                          agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-merging-error-restores-the-composer ()
  "A `merging\\=' refusal restores the composer text.
The prompt would have been orphaned by the merge, so the user resubmits it
once the merge resolves -- from the composer, where they left it."
  ;; Arrange.
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (agent-repl-test-input--type "hello")
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal (agent-repl-test-input--composer-text) "hello"))))

(ert-deftest agent-repl-input-merging-error-flashes-the-refusal ()
  "The merging refusal raises its own notice on the page."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--notice)
                   "refused: merge in flight"))))

(ert-deftest agent-repl-input-merging-error-does-not-queue ()
  "A REFUSAL is an answer, so it is not an outage to hold the prompt for."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should-not agent-repl-test-input--queued)))

(ert-deftest agent-repl-input-transferring-away-routes-to-the-host ()
  "The handover ordering is enforced BY REFUSAL on every per-workspace rpc."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :transferring-away
                                                   :value (:address "127.0.0.1:9100"))))))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (equal (nth 1 (car agent-repl-test-input--refusals))
                   '(:arm :transferring-away :value (:address "127.0.0.1:9100"))))))

(ert-deftest agent-repl-input-transferring-away-restores-the-composer ()
  "A `transferring_away\\=' handover refusal restores the composer text.
Same handover contract as `not_yet_adopted\\=': the prompt is held under its
own key and the words stay visible."
  ;; Arrange.
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :transferring-away
                                                   :value (:address "127.0.0.1:9100"))))))
    (agent-repl-test-input--type "hello")
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal (agent-repl-test-input--composer-text) "hello"))))

(ert-deftest agent-repl-input-transferring-away-draws-no-refusal-message ()
  "The one rollout that is supposed to be invisible must stay invisible."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :transferring-away
                                                   :value (:address "127.0.0.1:9100"))))))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not (seq-some (lambda (text) (string-match-p "refused" text))
                          agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-transferring-away-holds-the-prompt ()
  "The prompt was refused, not consumed: it is held for the retry."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :transferring-away
                                                   :value (:address "127.0.0.1:9100"))))))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (equal (length agent-repl-test-input--queued) 1))))

(ert-deftest agent-repl-input-transferring-away-holds-under-the-same-key ()
  "A re-drive is a RETRY of THIS submission, so the idempotency key rides."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :transferring-away
                                                   :value (:address "127.0.0.1:9100"))))))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (equal (nth 3 (car agent-repl-test-input--queued))
                   (plist-get (agent-repl-test-input--request) :idempotency-key)))))

(ert-deftest agent-repl-input-not-yet-adopted-routes-to-the-host ()
  "The successor has not taken the workspace over yet: host.el retries the adopt."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :not-yet-adopted :value nil)))))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (equal (nth 1 (car agent-repl-test-input--refusals))
                   '(:arm :not-yet-adopted :value nil)))))

(ert-deftest agent-repl-input-not-yet-adopted-restores-the-composer ()
  "A `not_yet_adopted\\=' handover refusal restores the composer text.
The queue holds the prompt for the re-drive; the composer still shows what
was written, because the handover is supposed to be invisible."
  ;; Arrange.
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :not-yet-adopted :value nil)))))
    (agent-repl-test-input--type "hello")
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal (agent-repl-test-input--composer-text) "hello"))))

(ert-deftest agent-repl-input-not-yet-adopted-holds-the-prompt ()
  "Held until the successor owns the workspace, then re-driven."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :not-yet-adopted :value nil)))))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (equal (length agent-repl-test-input--queued) 1))))

(ert-deftest agent-repl-input-not-yet-adopted-draws-no-refusal-message ()
  "INFO, not a report: the user is not told a rollout refused their prompt."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :not-yet-adopted :value nil)))))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not (seq-some (lambda (text) (string-match-p "refused" text))
                          agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-no-session-error-restores-the-composer ()
  "A `no_session\\=' refusal restores the composer text.
The daemon brings the session up itself; nothing is owed by the user but
their words, which come straight back."
  ;; Arrange.
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :no-session :value nil)))))
    (agent-repl-test-input--type "hello")
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal (agent-repl-test-input--composer-text) "hello"))))

(ert-deftest agent-repl-input-no-session-error-routes-to-no-handover ()
  "Only the two handover arms reach host.el; every other arm is a refusal."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :no-session :value nil)))))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not agent-repl-test-input--refusals)))

(ert-deftest agent-repl-input-feed-undecodable-error-holds-nothing ()
  "A refusal is an ANSWER, so a non-handover arm is not an outage to hold for."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :feed-undecodable :value nil)))))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not agent-repl-test-input--queued)))

(ert-deftest agent-repl-input-feed-undecodable-error-names-the-arm ()
  "An arm this composer has no treatment for is drawn naming the arm."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :feed-undecodable :value nil)))))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (seq-some (lambda (text) (string-match-p "feed-undecodable" text))
                      agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-transport-failure-clears-the-composer ()
  "A from-buffer submit was cleared optimistically at dispatch; nothing is lost
because the held-prompt ingress holds the said AND the RAW text sits in the history
ring (owner ruling overrides the old keep-the-text contract)."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer '(:failure (:kind :transport :message "gone")))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--composer-text) ""))))

(ert-deftest agent-repl-input-transport-failure-writes-the-held-prompt-ingress ()
  "A transport failure writes the prompt to the durable held-prompt ingress."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer '(:failure (:kind :transport :message "gone")))
    (agent-repl-test-input--type "hello")
    (agent-repl--send :user-sent)
    (should (equal (length agent-repl-test-input--queued) 1))
    (should (equal (nth 2 (car agent-repl-test-input--queued)) :user-sent))))

(ert-deftest agent-repl-input-transport-failure-holds-under-this-attempts-key ()
  "The entry carries THIS attempt\='s key: the re-drive is a retry of it."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer '(:failure (:kind :transport :message "gone")))
    (agent-repl-test-input--type "hello")
    (let ((key (agent-repl--send :user-sent)))
      (should (equal (nth 3 (car agent-repl-test-input--queued)) key)))))

(ert-deftest agent-repl-input-a-hold-that-cannot-be-written-is-an-error-naming-the-words ()
  "An ingress write that fails is an ERROR and a message carrying the text."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer '(:failure (:kind :transport :message "gone"))
          agent-repl-test-input--hold-error '(file-error "Disk full"))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (seq-some (lambda (text) (string-match-p "could not be saved.*hello" text))
                      agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-a-hold-that-cannot-be-written-does-not-claim-it-is-held ()
  "A failed ingress write never tells the user the prompt is held."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer '(:failure (:kind :transport :message "gone"))
          agent-repl-test-input--hold-error '(file-error "Disk full"))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not (seq-some (lambda (text) (string-match-p "the prompt is held" text))
                          agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-submit-reuses-a-supplied-key ()
  "A supplied key rides the wire instead of a freshly minted one."
  (agent-repl-test-input--with
    (agent-repl--input-submit "ws-1" (list :content (list :blocks nil))
                              :deferred-prompt "hello" "key-failed")
    (should (equal (plist-get (car agent-repl-test-input--submitted) :idempotency-key)
                   "key-failed"))))

(ert-deftest agent-repl-input-submit-mints-a-key-when-none-is-supplied ()
  "With no key supplied the composer mints one, as a first attempt must."
  (agent-repl-test-input--with
    (agent-repl--input-submit "ws-1" (list :content (list :blocks nil))
                              :user-sent "hello")
    (should (stringp (plist-get (car agent-repl-test-input--submitted)
                                :idempotency-key)))))

(ert-deftest agent-repl-input-a-first-send-carries-its-submit-instant ()
  "A person's send carries the instant it was submitted, for the echo timing."
  (agent-repl-test-input--with
    ;; Arrange
    (cl-letf (((symbol-function 'agent-repl--now-unix-ms) (lambda () 1700000000123)))
      ;; Act
      (agent-repl--input-submit "ws-1" (list :content (list :blocks nil))
                                :user-sent "hello"))
    ;; Assert
    (should (equal (plist-get (car agent-repl-test-input--submitted) :submitted-at-unix-ms)
                   1700000000123))))

(ert-deftest agent-repl-input-a-retry-carries-no-submit-instant ()
  "A retry's wait is not the prompt's echo, so it carries no submit instant."
  (agent-repl-test-input--with
    ;; Act
    (agent-repl--input-submit "ws-1" (list :content (list :blocks nil))
                              :deferred-prompt "hello" "key-failed")
    ;; Assert
    (should-not (plist-member (car agent-repl-test-input--submitted) :submitted-at-unix-ms))))

(ert-deftest agent-repl-input-a-first-send-closes-the-news-digest ()
  "Sending a prompt closes a standing news digest on the workspace's page."
  (agent-repl-test-input--with
    ;; Arrange
    (let ((dismissed nil))
      (cl-letf (((symbol-function 'agent-repl--input-dismiss-overlays)
                 (lambda (ws) (push ws dismissed))))
        ;; Act
        (agent-repl--input-submit "ws-1" (list :content (list :blocks nil))
                                  :user-sent "hello"))
      ;; Assert
      (should (equal dismissed '("ws-1"))))))

(ert-deftest agent-repl-input-a-retry-leaves-the-news-digest-alone ()
  "A retry re-drives an earlier send, so it closes nothing."
  (agent-repl-test-input--with
    ;; Arrange
    (let ((dismissed nil))
      (cl-letf (((symbol-function 'agent-repl--input-dismiss-overlays)
                 (lambda (ws) (push ws dismissed))))
        ;; Act
        (agent-repl--input-submit "ws-1" (list :content (list :blocks nil))
                                  :deferred-prompt "hello" "key-failed"))
      ;; Assert
      (should-not dismissed))))

(ert-deftest agent-repl-input-no-connection-writes-the-held-prompt-ingress ()
  "No connection at all is the same fact as a transport failure."
  (agent-repl-test-input--with
    (cl-letf (((symbol-function 'agent-repl-host-conn) (lambda (_ws) nil))
              ((symbol-function 'agent-repl-link-primary) (lambda () nil)))
      (agent-repl-test-input--type "hello")
      (agent-repl--send :user-sent)
      (should-not agent-repl-test-input--submitted)
      (should (equal (length agent-repl-test-input--queued) 1)))))

;;;; ---- Images in the composer ----

(defun agent-repl-test-input--image-block (path &optional media-type)
  "The `UserContentBlock' image arm a composer sends for PATH."
  (list :arm :image
        :value (list :location (list :arm :path :value (list :path path))
                     :media-type (or media-type "image/png"))))

(defun agent-repl-test-input--words-block (text)
  "The `UserContentBlock' text arm a composer sends for TEXT."
  (list :arm :text :value (list :text text)))

(defun agent-repl-test-input--compose (&rest parts)
  "Make the composer hold PARTS: strings typed, (PATH) lists attached."
  (with-current-buffer agent-repl-test-input--buffer
    (erase-buffer)
    (dolist (part parts)
      (if (stringp part)
          (insert part)
        (agent-repl-input-attach-image (car part) (or (cadr part) "image/png"))))))

(ert-deftest agent-repl-input-attach-is-read-back-with-path-and-media-type ()
  "An attached image is read back from the buffer, reference and MIME type."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose '("/tmp/a.png"))
    (should (equal (agent-repl-input-attachments "ws-one")
                   '((:path "/tmp/a.png" :media-type "image/png"))))))

(ert-deftest agent-repl-input-attach-attributes-the-record-to-the-composer-owner ()
  "Attachment diagnostics carry the composer buffer's workspace explicitly."
  ;; Arrange.
  (agent-repl-test-input--with
    (let (logged-workspace)
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (lambda (ws &rest _args) (setq logged-workspace ws))))
        ;; Act.
        (with-current-buffer agent-repl-test-input--buffer
          (agent-repl-input-attach-image "/tmp/a.png" "image/png"))
        ;; Assert.
        (should (equal logged-workspace "ws-one"))))))

(ert-deftest agent-repl-input-attach-refuses-outside-a-composer ()
  "Attaching is a composer act: there is no other buffer it could mean."
  (agent-repl-test-input--with
    (with-temp-buffer
      (should-error (agent-repl-input-attach-image "/tmp/a.png" "image/png")))))

(ert-deftest agent-repl-input-attachments-keep-buffer-order ()
  "Images are read in the order they stand in the composer."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose '("/tmp/a.png") "and" '("/tmp/b.png"))
    (should (equal (mapcar (lambda (a) (plist-get a :path))
                           (agent-repl-input-attachments "ws-one"))
                   '("/tmp/a.png" "/tmp/b.png")))))

(ert-deftest agent-repl-input-attachments-of-no-composer-are-none ()
  "A workspace with no composer holds no images."
  (agent-repl-test-input--with
    (cl-letf (((symbol-function 'agent-repl--input-buffer) (lambda (_ws) nil)))
      (should (null (agent-repl-input-attachments "ws-one"))))))

(ert-deftest agent-repl-input-a-yanked-copy-of-an-image-is-a-second-image ()
  "Two characters sharing one image's record are two images, not one."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose '("/tmp/a.png"))
    (with-current-buffer agent-repl-test-input--buffer
      (insert (buffer-substring (point-min) (point-max))))
    (should (equal (length (agent-repl-input-attachments "ws-one")) 2))))

(ert-deftest agent-repl-input-an-image-travels-as-an-image-block-after-the-words ()
  "Words then an image travel as a TextBlock then an ImageBlock{path, media_type}."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose "look" '("/tmp/a.png"))
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--blocks)
                   (list (agent-repl-test-input--words-block "look")
                         (agent-repl-test-input--image-block "/tmp/a.png"))))))

(ert-deftest agent-repl-input-images-travel-in-their-place-among-the-words ()
  "Images interspersed with words travel exactly where they stood."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose "before " '("/tmp/a.png") " between "
                                    '("/tmp/b.jpg" "image/jpeg") " after")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--blocks)
                   (list (agent-repl-test-input--words-block "before ")
                         (agent-repl-test-input--image-block "/tmp/a.png")
                         (agent-repl-test-input--words-block " between ")
                         (agent-repl-test-input--image-block "/tmp/b.jpg" "image/jpeg")
                         (agent-repl-test-input--words-block " after"))))))

(ert-deftest agent-repl-input-whitespace-between-two-images-sends-no-text-block ()
  "Only whitespace between two images carries no words, so no block."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose '("/tmp/a.png") " \n" '("/tmp/b.png"))
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--blocks)
                   (list (agent-repl-test-input--image-block "/tmp/a.png")
                         (agent-repl-test-input--image-block "/tmp/b.png"))))))

(ert-deftest agent-repl-input-an-image-marker-never-rides-the-text-block ()
  "The image's character is DRAWN, never submitted as words."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose "what is in this picture?" '("/tmp/a.png"))
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal (plist-get (plist-get (car (agent-repl-test-input--blocks)) :value) :text)
                   "what is in this picture?"))))

(ert-deftest agent-repl-input-a-deleted-image-is-not-sent ()
  "Deleting the image's character detaches the image: the buffer is the record."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose "keep my words" '("/tmp/a.png"))
    (with-current-buffer agent-repl-test-input--buffer
      (delete-char -1))
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--blocks)
                   (list (agent-repl-test-input--words-block "keep my words"))))))

(ert-deftest agent-repl-input-read-input-buffer-is-the-words-alone ()
  "A reader of the draft's words gets the words, every image left out."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose "my " '("/tmp/a.png") "words")
    (should (equal (agent-repl--read-input-buffer "ws-one") "my words"))))

(ert-deftest agent-repl-input-read-input-buffer-of-no-composer-is-nil ()
  "A workspace with no composer has no words to read."
  (agent-repl-test-input--with
    (cl-letf (((symbol-function 'agent-repl--input-buffer) (lambda (_ws) nil)))
      (should (null (agent-repl--read-input-buffer "ws-one"))))))

(ert-deftest agent-repl-input-history-records-the-composer-images-and-all ()
  "The ring records what the composer held, so a recalled entry brings its images."
  (agent-repl-test-input--with
    ;; Arrange.
    (let (pushed)
      (cl-letf (((symbol-function 'agent-repl--history-push)
                 (lambda (&optional text) (push text pushed))))
        (agent-repl-test-input--compose "remember " '("/tmp/a.png"))
        ;; Act.
        (agent-repl--send :user-sent)
        ;; Assert.
        (should (equal (length pushed) 1))
        (should (equal (get-text-property 9 agent-repl--input-image-marker-property (car pushed))
                       '(:path "/tmp/a.png" :media-type "image/png")))))))

(ert-deftest agent-repl-input-a-send-holding-a-missing-image-is-refused ()
  "An image whose file is gone stops the send, naming it, and nothing is submitted."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--gone '("/tmp/gone.png"))
    (agent-repl-test-input--compose "look " '("/tmp/gone.png"))
    ;; Act
    (let ((err (should-error (agent-repl--send :user-sent) :type 'user-error)))
      ;; Assert
      (should (string-match-p "this image is no longer available (gone.png); delete it to send"
                              (cadr err))))
    (should-not agent-repl-test-input--submitted)))

(ert-deftest agent-repl-input-a-refused-missing-image-send-keeps-the-composer ()
  "The refusal comes before the composer is cleared, so the draft stays whole."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--gone '("/tmp/gone.png"))
    (agent-repl-test-input--compose "look " '("/tmp/gone.png"))
    ;; Act
    (ignore-errors (agent-repl--send :user-sent))
    ;; Assert
    (should (equal (with-current-buffer agent-repl-test-input--buffer (agent-repl--input-parts))
                   '("look " (:path "/tmp/gone.png" :media-type "image/png"))))))

(ert-deftest agent-repl-input-a-refused-missing-image-send-is-recorded ()
  "The refusal is recorded at info with the missing paths."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--gone '("/tmp/gone.png"))
    (agent-repl-test-input--compose '("/tmp/a.png") '("/tmp/gone.png"))
    (let (recorded)
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into recorded)))
        ;; Act
        (ignore-errors (agent-repl--send :user-sent)))
      ;; Assert
      (should (member "elisp.input.send-refused-missing-images ws=ws-one paths=(\"/tmp/gone.png\")"
                      recorded)))))

(ert-deftest agent-repl-input-image-present-p-is-the-file-existing ()
  "An image is present exactly when its file exists."
  (let ((file (make-temp-file "agent-repl-present" nil ".png")))
    (unwind-protect
        (should (equal (list (agent-repl--input-image-present-p file)
                             (progn (delete-file file) (agent-repl--input-image-present-p file)))
                       '(t nil)))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest agent-repl-input-images-go-with-the-composer-after-a-turn ()
  "A from-buffer send clears the images with the words: the next send has none."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose "look" '("/tmp/a.png"))
    (agent-repl--send :user-sent)
    (should-not (agent-repl-input-attachments "ws-one"))))

(ert-deftest agent-repl-input-a-from-buffer-refusal-restores-the-images ()
  "A REFUSAL puts the images back with the words: the submission never landed."
  ;; Arrange.
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (agent-repl-test-input--compose "look" '("/tmp/a.png"))
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal (agent-repl-input-attachments "ws-one")
                   (list (list :path "/tmp/a.png" :media-type "image/png"))))))

(ert-deftest agent-repl-input-image-only-submission-carries-no-text-block ()
  "An image alone is a legitimate thing to say; an empty TextBlock is not."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose '("/tmp/a.png"))
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--blocks)
                   (list (agent-repl-test-input--image-block "/tmp/a.png"))))))

(ert-deftest agent-repl-input-the-metaprompt-goes-before-the-images ()
  "The read-directive goes before the first part and the images keep their places."
  (agent-repl-test-input--with
    (cl-letf (((symbol-function 'agent-repl--input-prefix)
               (lambda (_ws _raw &optional _force) "PREFIX ")))
      (agent-repl-test-input--compose '("/tmp/a.png") "words")
      (agent-repl--send :user-sent))
    (should (equal (agent-repl-test-input--blocks)
                   (list (agent-repl-test-input--words-block "PREFIX ")
                         (agent-repl-test-input--image-block "/tmp/a.png")
                         (agent-repl-test-input--words-block "words"))))))

(ert-deftest agent-repl-input-discard-saves-as-a-discard ()
  "`agent-repl-discard-input' saves through the discard-aware history push."
  (agent-repl-test-input--with
    (let ((calls nil))
      (cl-letf (((symbol-function 'agent-repl--history-push-discard)
                 (lambda () (push :discard calls))))
        (with-current-buffer agent-repl-test-input--buffer
          (insert "hello")
          (agent-repl-discard-input)))
      (should (equal calls '(:discard))))))

(ert-deftest agent-repl-input-discard-drops-the-images ()
  "Discarding the composer discards the images in it."
  (agent-repl-test-input--with
    (agent-repl-test-input--compose '("/tmp/a.png") "hello")
    (with-current-buffer agent-repl-test-input--buffer
      (agent-repl-discard-input))
    (should-not (agent-repl-input-attachments "ws-one"))))

(ert-deftest agent-repl-input-discard-empties-the-composer ()
  "Discarding leaves the composer empty."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "hello")
    ;; Act
    (with-current-buffer agent-repl-test-input--buffer
      (agent-repl-discard-input))
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) ""))))

(ert-deftest agent-repl-input-discard-submits-nothing ()
  "Discarding sends nothing to the daemon and holds nothing for it."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "hello")
    ;; Act
    (with-current-buffer agent-repl-test-input--buffer
      (agent-repl-discard-input))
    ;; Assert
    (should-not agent-repl-test-input--submitted)
    (should-not agent-repl-test-input--queued)))

;;;; ---- Input preparation ----

(ert-deftest agent-repl-input-prepare-input-is-the-prefix-before-the-words ()
  "`agent-repl--prepare-input' is exactly RAW behind `agent-repl--input-prefix'."
  (agent-repl-test-input--with
    (should (equal (agent-repl--prepare-input "ws-one" "fix it" t)
                   (concat (agent-repl--input-prefix "ws-one" "fix it" t) "fix it")))))

(ert-deftest agent-repl-input-prepare-input-parts-frames-like-prepare-input ()
  "Words alone composed as parts are exactly the words `agent-repl--prepare-input' composes."
  (agent-repl-test-input--with
    (should (equal (apply #'concat (agent-repl--prepare-input-parts "ws-one" (list "fix it") t))
                   (agent-repl--prepare-input "ws-one" "fix it" t)))))

(ert-deftest agent-repl-input-prepare-input-parts-keeps-images-behind-the-prefix ()
  "The prefix goes before the first part, and the images keep their places."
  (agent-repl-test-input--with
    (cl-letf (((symbol-function 'agent-repl--input-prefix)
               (lambda (_ws raw &optional _force) (format "<%s>" raw))))
      (should (equal (agent-repl--prepare-input-parts
                      "ws-one" (list "a" '(:path "/i.png" :media-type "image/png") "b"))
                     (list "<ab>" "a" '(:path "/i.png" :media-type "image/png") "b"))))))

(ert-deftest agent-repl-input-prefix-is-empty-unless-forced ()
  "An unforced submission carries no prefix."
  (agent-repl-test-input--with
    (should (equal (agent-repl--input-prefix "ws-one" "fix it") ""))))

(ert-deftest agent-repl-input-workspace-command-gets-no-source-tag ()
  "A workspace command is sent as typed: the agent API finds the asking
workspace from the working directory, so no source tag rides it."
  (agent-repl-test-input--with
    (should (equal (agent-repl--prepare-input "ws-one" "/agent-repl-workspaces create")
                   "/agent-repl-workspaces create"))
    (should-not (fboundp 'agent-repl--maybe-inject-source-ws))))

(ert-deftest agent-repl-input-non-wor-command-gets-no-tag ()
  "An ordinary prompt is not tagged."
  (agent-repl-test-input--with
    (should (equal (agent-repl--prepare-input "ws-one" "hello") "hello"))))

(ert-deftest agent-repl-input-skip-metaprompt-for-a-bare-numeral ()
  "A bare numeral is an answer to a prompt, not free-form work."
  (should (agent-repl--skip-metaprompt-p "2")))

(ert-deftest agent-repl-input-skip-metaprompt-for-an-exempt-string ()
  "An explicitly exempt input never carries the directive."
  (should (agent-repl--skip-metaprompt-p "/login")))

(ert-deftest agent-repl-input-does-not-skip-metaprompt-for-prose ()
  "Ordinary prose is exactly what the directive is for."
  (should-not (agent-repl--skip-metaprompt-p "please refactor this")))

(ert-deftest agent-repl-input-slash-command-p-rejects-a-path ()
  "A Unix path merely starting with `/' is not a slash command."
  (should-not (agent-repl--slash-command-p "/Users/foo/bar")))

(ert-deftest agent-repl-input-slash-command-p-accepts-a-bare-command ()
  "A lone `/name' is a slash command."
  (should (agent-repl--slash-command-p "/clear")))


;;;; ---- The composer notice ----------------------------------------------
;;
;; The composer has no mode line: a notice is handed to the page through the
;; web view host (`agent-repl--input-notify'), whose footer draws it as a
;; transient line and lets it lapse (webapp/test/footer/editor-notice.test.ts).

(ert-deftest agent-repl-input-mode-draws-the-border-as-its-mode-line ()
  "The composer's mode line is its border's bottom row and shows nothing else."
  ;; Arrange.
  (with-temp-buffer
    ;; Act.
    (agent-repl-input-mode)
    ;; Assert.
    (should (local-variable-p 'mode-line-format))
    (should (eq mode-line-format agent-repl--input-border-line-format))))

(ert-deftest agent-repl-input-mode-leaves-other-buffers-their-mode-line ()
  "Only the composer loses its mode line; every other buffer keeps its own."
  ;; Arrange.
  (let ((other (generate-new-buffer " *agent-repl-test-not-a-composer*")))
    (unwind-protect
        (progn
          ;; Act.
          (with-temp-buffer (agent-repl-input-mode))
          ;; Assert.
          (should (default-value 'mode-line-format))
          (should (buffer-local-value 'mode-line-format other)))
      (kill-buffer other))))

(ert-deftest agent-repl-input-mode-window-border-row-spans-its-window ()
  "Evaluated with the composer's window selected, as redisplay evaluates it, the border row spans that window."
  ;; Arrange.
  (let ((buffer (generate-new-buffer " *agent-repl-test-composer-window*"))
        (config (current-window-configuration)))
    (unwind-protect
        (progn
          (with-current-buffer buffer (agent-repl-input-mode))
          (delete-other-windows)
          (let ((win (split-window nil nil 'right)))
            ;; Act.
            (set-window-buffer win buffer)
            (let ((line (with-selected-window win (eval (cadr mode-line-format) t))))
              ;; Assert.
              (should (equal (get-text-property 0 'display line)
                             `(space :width (,(window-pixel-width win)) :height (1)))))))
      (set-window-configuration config)
      (kill-buffer buffer))))

(ert-deftest agent-repl-input-notify-hands-the-notice-to-the-page ()
  "A notice goes to the workspace's page and is recorded as sent."
  ;; Arrange.
  (let ((sent nil) (infos nil))
    (cl-letf (((symbol-function 'agent-repl-webhost-show-editor-notice)
               (lambda (ws text) (push (list ws text) sent) t))
              ((symbol-function 'agent-repl--emit-info)
               (agent-repl-test--record-into infos)))
      ;; Act.
      (agent-repl--input-notify "ws" "send: no daemon connection")
      ;; Assert.
      (should (equal sent '(("ws" "send: no daemon connection"))))
      (should (string-match-p "outcome=sent" (car infos))))))

(ert-deftest agent-repl-input-notify-records-a-workspace-with-no-page ()
  "A notice the host could not take is recorded, never an error."
  ;; Arrange.
  (let ((infos nil))
    (cl-letf (((symbol-function 'agent-repl-webhost-show-editor-notice) (lambda (_ws _text) nil))
              ((symbol-function 'agent-repl--emit-info)
               (agent-repl-test--record-into infos)))
      ;; Act.
      (agent-repl--input-notify "ws" "refused: merge in flight")
      ;; Assert.
      (should (string-match-p "outcome=no-page" (car infos))))))

(ert-deftest agent-repl-input-set-waiting-notifies-a-new-line ()
  "A new waiting line is recorded on the composer and told to the page."
  ;; Arrange.
  (let ((buffer (generate-new-buffer " *agent-repl-test-waiting*"))
        (sent nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-repl--input-buffer) (lambda (_ws) buffer))
                  ((symbol-function 'agent-repl--emit-log) #'ignore)
                  ((symbol-function 'agent-repl--emit-info) #'ignore)
                  ((symbol-function 'agent-repl-webhost-show-editor-notice)
                   (lambda (_ws text) (push text sent) t)))
          ;; Act.
          (agent-repl--input-set-waiting "ws" "2 prompts waiting for the daemon")
          ;; Assert.
          (should (equal (buffer-local-value 'agent-repl-input-waiting buffer)
                         "2 prompts waiting for the daemon"))
          (should (equal sent '("2 prompts waiting for the daemon"))))
      (kill-buffer buffer))))

(ert-deftest agent-repl-input-set-waiting-cleared-tells-the-page-nothing ()
  "A cleared waiting line tells the page nothing: its transient lapses alone."
  ;; Arrange.
  (let ((buffer (generate-new-buffer " *agent-repl-test-waiting*"))
        (sent nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-repl--input-buffer) (lambda (_ws) buffer))
                  ((symbol-function 'agent-repl--emit-log) #'ignore)
                  ((symbol-function 'agent-repl-webhost-show-editor-notice)
                   (lambda (_ws text) (push text sent) t)))
          ;; Act.
          (agent-repl--input-set-waiting "ws" nil)
          ;; Assert.
          (should (null (buffer-local-value 'agent-repl-input-waiting buffer)))
          (should (null sent)))
      (kill-buffer buffer))))

(ert-deftest agent-repl-input-mode-draws-the-border-as-its-header-line ()
  "The composer's header line is its border's top row, so no Settings or Help line tops it."
  ;; Arrange.
  (with-temp-buffer
    (setq-local header-line-format "stale")
    ;; Act.
    (agent-repl-input-mode)
    ;; Assert.
    (should (eq header-line-format agent-repl--input-border-line-format))))

;;;; ---- The composer's border ----

(ert-deftest agent-repl-input-border-color-is-the-ground-lifted ()
  "The dark ground #171717 lifted 5% toward white is the border's #232323."
  ;; Arrange.
  (let ((agent-repl-input-background "#171717"))
    ;; Act / Assert.
    (should (equal (agent-repl--input-border-color) "#232323"))))

(ert-deftest agent-repl-input-border-color-follows-the-ground ()
  "The border is derived from the ground alone: a black ground gives #0d0d0d."
  ;; Arrange.
  (let ((agent-repl-input-background "#000000"))
    ;; Act / Assert.
    (should (equal (agent-repl--input-border-color) "#0d0d0d"))))

(ert-deftest agent-repl-input-border-color-lifts-each-channel ()
  "Each channel is lifted on its own, as the webapp's srgb color-mix lifts it."
  ;; Arrange.
  (let ((agent-repl-input-background "#ff0000"))
    ;; Act / Assert.
    (should (equal (agent-repl--input-border-color) "#ff0d0d"))))

(ert-deftest agent-repl-input-border-color-refuses-a-ground-that-is-not-hex ()
  "A ground that is not #rrggbb breaks the defcustom's contract and signals."
  ;; Arrange.
  (let ((agent-repl-input-background "dark gray"))
    ;; Act / Assert.
    (should (equal (cadr (should-error (agent-repl--input-border-color)))
                   "agent-repl: input background \"dark gray\" is not a #rrggbb hex string"))))

(ert-deftest agent-repl-input-fill-color-is-the-ground-lifted-a-little ()
  "The dark ground #171717 lifted 3% toward white is the composer's #1e1e1e."
  ;; Arrange.
  (let ((agent-repl-input-background "#171717"))
    ;; Act / Assert.
    (should (equal (agent-repl--input-fill-color) "#1e1e1e"))))

(ert-deftest agent-repl-input-fill-color-sits-between-ground-and-border ()
  "The fill is lighter than the ground and no lighter than the border."
  ;; Arrange.
  (let ((agent-repl-input-background "#171717"))
    ;; Act.
    (let ((ground 23)
          (fill (string-to-number (substring (agent-repl--input-fill-color) 1 3) 16))
          (border (string-to-number (substring (agent-repl--input-border-color) 1 3) 16)))
      ;; Assert.
      (should (< ground fill))
      (should (<= fill border)))))

(ert-deftest agent-repl-input-fill-color-refuses-a-ground-that-is-not-hex ()
  "A ground that is not #rrggbb breaks the defcustom's contract and signals."
  ;; Arrange.
  (let ((agent-repl-input-background "dark gray"))
    ;; Act / Assert.
    (should (equal (cadr (should-error (agent-repl--input-fill-color)))
                   "agent-repl: input background \"dark gray\" is not a #rrggbb hex string"))))

(ert-deftest agent-repl-input-paint-wears-the-fill-not-the-ground ()
  "A composer's default and fringe wear the fill while the ground stays the shared color."
  ;; Arrange.
  (let ((agent-repl-input-background "#171717"))
    (with-temp-buffer
      ;; Act.
      (agent-repl-input-mode)
      ;; Assert.
      (should (equal (agent-repl-test--remapped-backgrounds 'default) '("#1e1e1e"))))))

(ert-deftest agent-repl-input-border-line-is-one-row-of-the-border-color ()
  "The border line is one pixel high, in the border's color, as wide as the window."
  ;; Arrange.
  (let ((agent-repl-input-background "#171717"))
    ;; Act.
    (let ((line (agent-repl--input-border-line)))
      ;; Assert.
      (should (equal (list (get-text-property 0 'face line) (get-text-property 0 'display line))
                     (list '(:background "#232323")
                           `(space :width (,(window-pixel-width)) :height (1))))))))

(ert-deftest agent-repl-input-mode-holds-its-fringes-at-the-border-width ()
  "The composer's fringes are the border's sides, held at one pixel through window changes."
  ;; Arrange.
  (let ((fixed nil))
    (cl-letf (((symbol-function 'agent-repl-dividers-fix-fringes)
               (lambda (buf width) (push (list buf width) fixed))))
      (with-temp-buffer
        ;; Act.
        (agent-repl-input-mode)
        ;; Assert.
        (should (equal fixed (list (list (current-buffer) 1))))))))

(ert-deftest agent-repl-input-mode-paints-its-fringes-the-border-color ()
  "The composer's fringes wear the border's color, over the ground's fringe remap."
  ;; Arrange.
  (let ((agent-repl-input-background "#171717"))
    (with-temp-buffer
      ;; Act.
      (agent-repl-input-mode)
      ;; Assert.
      (should (equal (cadr (assq 'fringe face-remapping-alist)) '(:background "#232323"))))))

(ert-deftest agent-repl-input-mode-insets-its-text-past-the-border ()
  "Every screen line starts with a stretch of ground, so the text sits eight pixels in."
  ;; Arrange.
  (with-temp-buffer
    ;; Act.
    (agent-repl-input-mode)
    ;; Assert.
    (should (equal (list (get-text-property 0 'display line-prefix)
                         (get-text-property 0 'display wrap-prefix))
                   '((space :width (7)) (space :width (7)))))))

(ert-deftest agent-repl-input-mode-logs-the-border ()
  "Drawing the border is recorded through the canonical log helper with its color and width."
  ;; Arrange.
  (let ((agent-repl-input-background "#171717")
        (logs nil))
    (cl-letf (((symbol-function 'agent-repl--emit-log) (agent-repl-test--record-into logs)))
      (with-temp-buffer
        ;; Act.
        (agent-repl-input-mode)))
    ;; Assert.
    (should (seq-some (lambda (line) (string-match-p "\\`elisp.input.border .*color=#232323 width=1" line))
                      logs))))

;;;; ---- The ground's one owner ----

(ert-deftest agent-repl-input-ground-is-set-through-its-owner ()
  "The ground's `:set' is its one owner."
  ;; Act + Assert
  (should (eq (get 'agent-repl-input-background 'custom-set) #'agent-repl--input-background-set)))

(ert-deftest agent-repl-input-ground-set-takes-the-new-value ()
  "Setting the ground through its owner leaves the new value in force."
  ;; Arrange
  (let ((agent-repl-input-background "#171717")
        (agent-repl-input-background-painters nil))
    (cl-letf (((symbol-function 'agent-repl--emit-info) #'ignore))
      ;; Act
      (agent-repl--input-background-set 'agent-repl-input-background "#000000")
      ;; Assert
      (should (equal agent-repl-input-background "#000000")))))

(ert-deftest agent-repl-input-ground-set-runs-every-painter-after-the-value ()
  "Each painter runs once the new ground is in force, so it paints the new color."
  ;; Arrange
  (let* ((seen nil)
         (agent-repl-input-background "#171717")
         (agent-repl-input-background-painters
          (list (lambda () (push agent-repl-input-background seen))
                (lambda () (push agent-repl-input-background seen)))))
    (cl-letf (((symbol-function 'agent-repl--emit-info) #'ignore))
      ;; Act
      (agent-repl--input-background-set 'agent-repl-input-background "#000000"))
    ;; Assert
    (should (equal seen '("#000000" "#000000")))))

(ert-deftest agent-repl-input-ground-set-logs-the-change ()
  "A change of the ground is recorded with the new color, the old one and the painters."
  ;; Arrange
  (let ((logs nil)
        (agent-repl-input-background "#171717")
        (agent-repl-input-background-painters (list #'ignore)))
    (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logs)))
      ;; Act
      (agent-repl--input-background-set 'agent-repl-input-background "#000000"))
    ;; Assert
    (should (equal logs
                   '("elisp.input.ground-set symbol=agent-repl-input-background color=#000000 from=\"#171717\" painters=(ignore)")))))

(ert-deftest agent-repl-input-ground-reevaluated-reaches-every-painter ()
  "A stale ground re-evaluated through Custom takes its default and runs every painter."
  ;; Arrange
  (let* ((ran 0)
         (agent-repl-input-background "#1a1a1a")
         (agent-repl-input-background-painters (list (lambda () (cl-incf ran)))))
    (cl-letf (((symbol-function 'agent-repl--emit-info) #'ignore))
      ;; Act
      (custom-reevaluate-setting 'agent-repl-input-background)
      ;; Assert
      (should (equal (list agent-repl-input-background ran)
                     (list (eval (car (get 'agent-repl-input-background 'standard-value)) t) 1))))))

(ert-deftest agent-repl-input-ground-painters-are-every-surface ()
  "The composers, the minibuffers and echo areas, and the hidden frames each repaint on a change."
  ;; Act + Assert
  (should (seq-set-equal-p (seq-filter (lambda (fn)
                                         (memq fn '(agent-repl--input-paint-all
                                                    agent-repl-minibuffer-ground-paint-all
                                                    agent-repl--dividers-repaint-all)))
                                       agent-repl-input-background-painters)
                           '(agent-repl--dividers-repaint-all
                             agent-repl-minibuffer-ground-paint-all
                             agent-repl--input-paint-all))))

(ert-deftest agent-repl-input-ground-set-repaints-a-composer-without-stacking ()
  "Each change leaves the composer exactly one ground remap and its border's fringe over it."
  ;; Arrange
  (let ((agent-repl-input-background "#171717")
        (agent-repl-input-background-painters (list #'agent-repl--input-paint-all)))
    (cl-letf (((symbol-function 'agent-repl--emit-info) #'ignore))
      (with-temp-buffer
        (agent-repl-input-mode)
        ;; Act
        (agent-repl--input-background-set 'agent-repl-input-background "#000000")
        (agent-repl--input-background-set 'agent-repl-input-background "#ff0000")
        ;; Assert
        (should (equal (list (agent-repl-test--remapped-backgrounds 'default)
                             (agent-repl-test--remapped-backgrounds 'fringe))
                       '(("#ff0808") ("#ff0d0d" "#ff0808"))))))))

(ert-deftest agent-repl-input-paint-repaints-a-composer-painted-a-stale-fill ()
  "A composer holding a fill the ground no longer derives is repainted with the current one."
  ;; Arrange
  (let ((agent-repl-input-background "#171717"))
    (with-temp-buffer
      (agent-repl-input-mode)
      (mapc #'face-remap-remove-relative (cdr agent-repl--input-painted))
      (setq agent-repl--input-painted
            (cons "#171717" (agent-repl--set-buffer-background "#171717")))
      ;; Act
      (agent-repl--input-paint)
      ;; Assert
      (should (equal (agent-repl-test--remapped-backgrounds 'default) '("#1e1e1e"))))))

(ert-deftest agent-repl-input-paint-in-the-same-ground-adds-nothing ()
  "A composer repainted in the ground it wears keeps its remaps and logs no paint."
  ;; Arrange
  (let ((agent-repl-input-background "#171717")
        (logs nil))
    (cl-letf (((symbol-function 'agent-repl--emit-log) (agent-repl-test--record-into logs)))
      (with-temp-buffer
        (agent-repl-input-mode)
        (let ((before (copy-tree face-remapping-alist)))
          (setq logs nil)
          ;; Act
          (agent-repl--input-paint-all)
          ;; Assert
          (should (equal face-remapping-alist before))
          (should-not (seq-some (lambda (line) (string-prefix-p "elisp.input.paint " line)) logs)))))))

(ert-deftest agent-repl-input-paint-logs-the-composer-and-colors ()
  "A composer's paint is recorded with its buffer, the new ground and the one it replaced."
  ;; Arrange
  (let ((agent-repl-input-background "#171717")
        (logs nil))
    (cl-letf (((symbol-function 'agent-repl--emit-log) (agent-repl-test--record-into logs)))
      (with-temp-buffer
        (rename-buffer " *test-input-paint*" t)
        (agent-repl-input-mode)
        (setq logs nil)
        ;; Act
        (let ((agent-repl-input-background "#000000"))
          (agent-repl--input-paint))
        ;; Assert
        (should (member "elisp.input.paint buffer= *test-input-paint* color=#080808 from=\"#1e1e1e\""
                        logs))))))

(ert-deftest agent-repl-input-paint-all-leaves-other-buffers ()
  "Only composer buffers are repainted: another buffer gains no remap."
  ;; Arrange
  (let ((agent-repl-input-background "#000000"))
    (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore))
      (with-temp-buffer
        ;; Act
        (agent-repl--input-paint-all)
        ;; Assert
        (should-not face-remapping-alist)))))

(ert-deftest agent-repl-input-draw-border-all-draws-a-composer-made-without-one ()
  "A composer made before the border (no header or mode line, frame fringes) gets the border."
  ;; Arrange
  (let ((agent-repl-input-background "#171717"))
    (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore)
              ((symbol-function 'agent-repl-dividers-fix-fringes) #'ignore))
      (with-temp-buffer
        (agent-repl-input-mode)
        (setq-local header-line-format nil
                    mode-line-format nil)
        (setq face-remapping-alist nil
              agent-repl--input-painted nil)
        ;; Act
        (agent-repl--input-draw-border-all)
        ;; Assert
        (should (equal (list header-line-format mode-line-format
                             (agent-repl-test--remapped-backgrounds 'fringe))
                       (list agent-repl--input-border-line-format
                             agent-repl--input-border-line-format
                             '("#232323" "#1e1e1e"))))))))

(ert-deftest agent-repl-input-draw-border-all-never-stacks-a-drawn-composer ()
  "Drawing a composer that already wears its border again adds no remap."
  ;; Arrange
  (let ((agent-repl-input-background "#171717"))
    (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore)
              ((symbol-function 'agent-repl-dividers-fix-fringes) #'ignore))
      (with-temp-buffer
        (agent-repl-input-mode)
        (let ((before (copy-tree face-remapping-alist)))
          ;; Act
          (agent-repl--input-draw-border-all)
          ;; Assert
          (should (equal face-remapping-alist before)))))))

(ert-deftest agent-repl-input-draw-border-all-leaves-other-buffers ()
  "Only composers are drawn: another buffer keeps its header line."
  ;; Arrange
  (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore))
    (with-temp-buffer
      (setq-local header-line-format "mine")
      ;; Act
      (agent-repl--input-draw-border-all)
      ;; Assert
      (should (equal header-line-format "mine")))))

(ert-deftest agent-repl-input-mode-enables-visual-line-mode ()
  "The composer turns on `visual-line-mode' so Evil moves by screen line."
  ;; Arrange.
  (with-temp-buffer
    ;; Act.
    (agent-repl-input-mode)
    ;; Assert.
    (should visual-line-mode)))

(ert-deftest agent-repl-input-mode-tells-the-pages-after-each-command ()
  "Every command in the composer, a key or a click, tells the pages it was used."
  ;; Arrange.
  (with-temp-buffer
    (agent-repl-input-mode)
    (let ((told 0))
      (cl-letf (((symbol-function 'agent-repl-webhost-composer-used) (lambda () (cl-incf told))))
        ;; Act.
        (run-hooks 'post-command-hook)
        ;; Assert.
        (should (local-variable-p 'post-command-hook))
        (should (= told 1))))))

(ert-deftest agent-repl-input-mode-leaves-other-buffers-commands-untold ()
  "A command outside the composer tells the pages nothing of the composer."
  ;; Arrange.
  (with-temp-buffer
    (agent-repl-input-mode))
  (with-temp-buffer
    ;; Assert.
    (should-not (memq #'agent-repl-webhost-composer-used (default-value 'post-command-hook)))
    (should-not (memq #'agent-repl-webhost-composer-used post-command-hook))))

(ert-deftest agent-repl-input-mode-paints-the-composer-background ()
  "The composer paints `agent-repl-input-background' lifted 3% behind its text."
  ;; Arrange.
  (let ((agent-repl-input-background "#123456")
        (remapped nil))
    (cl-letf (((symbol-function 'agent-repl--set-buffer-background)
               (lambda (color) (setq remapped color))))
      (with-temp-buffer
        ;; Act.
        (agent-repl-input-mode)
        ;; Assert.
        (should (equal remapped "#193a5b"))))))

(ert-deftest agent-repl-input-background-is-the-webapp-composer-color ()
  "The composer's default background is the webapp's dark `--sidebar-ground'.
That is the ground the sidebar, footer and composer share, #171717.
The ert suite may not read webapp/src/styles.css, so the shared value is
pinned on both sides: here, and in webapp/test/styles.test.ts."
  ;; Arrange / Act.
  (let ((background (eval (car (get 'agent-repl-input-background 'standard-value)))))
    ;; Assert.
    (should (equal background "#171717"))))

(ert-deftest agent-repl-input-mode-wraps-at-word-boundaries ()
  "The composer soft-wraps long lines at word boundaries."
  ;; Arrange.
  (with-temp-buffer
    ;; Act.
    (agent-repl-input-mode)
    ;; Assert.
    (should word-wrap)
    (should-not truncate-lines)))

;;;; ---- Only TAB takes a company completion ----

(defvar company-active-map)

(defmacro agent-repl-test-input--with-company (parent &rest body)
  "Run BODY in a composer whose company map was installed over PARENT.
Company itself is never loaded: PARENT stands in for its global
`company-active-map', and `company-mode-hook' is run as company runs it."
  (declare (indent 1))
  `(let ((company-active-map ,parent)
         (company-mode-hook nil))
     (with-temp-buffer
       (agent-repl-input-mode)
       (run-hooks 'company-mode-hook)
       ,@body)))

(ert-deftest agent-repl-input-company-map-is-installed-buffer-locally ()
  "Company switching on in a composer gives it its own `company-active-map'."
  ;; Arrange.
  (let ((parent (make-sparse-keymap)))
    ;; Act.
    (agent-repl-test-input--with-company parent
      ;; Assert.
      (should (local-variable-p 'company-active-map))
      (should (eq (keymap-parent company-active-map) parent)))))

(ert-deftest agent-repl-input-company-map-is-installed-once ()
  "Company switching on again keeps the composer's map it already has."
  ;; Arrange.
  (agent-repl-test-input--with-company (make-sparse-keymap)
    (let ((installed company-active-map))
      ;; Act.
      (run-hooks 'company-mode-hook)
      ;; Assert.
      (should (eq company-active-map installed)))))

(ert-deftest agent-repl-input-company-map-return-does-not-complete ()
  "`RET' with company's popup up runs the composer's `RET', not a completion."
  ;; Arrange.
  (let ((parent (make-sparse-keymap)))
    (define-key parent (kbd "RET") #'ignore)
    (define-key parent [return] #'ignore)
    ;; Act.
    (agent-repl-test-input--with-company parent
      ;; Assert.
      (should (eq (lookup-key company-active-map (kbd "RET"))
                  #'agent-repl-input-company-return))
      (should (eq (lookup-key company-active-map [return])
                  #'agent-repl-input-company-return)))))

(ert-deftest agent-repl-input-company-map-tab-completes-the-selection ()
  "`TAB' with company's popup up inserts the selected candidate."
  ;; Arrange.
  (let ((parent (make-sparse-keymap)))
    (define-key parent (kbd "TAB") #'ignore)
    (define-key parent [tab] #'ignore)
    ;; Act.
    (agent-repl-test-input--with-company parent
      ;; Assert.
      (should (eq (lookup-key company-active-map (kbd "TAB"))
                  #'company-complete-selection))
      (should (eq (lookup-key company-active-map [tab])
                  #'company-complete-selection)))))

(ert-deftest agent-repl-input-company-map-inherits-every-other-key ()
  "Every other company key still resolves through the global map."
  ;; Arrange.
  (let ((parent (make-sparse-keymap)))
    (define-key parent (kbd "C-n") #'ignore)
    ;; Act.
    (agent-repl-test-input--with-company parent
      (define-key parent (kbd "C-p") #'ding)
      ;; Assert.
      (should (eq (lookup-key company-active-map (kbd "C-n")) #'ignore))
      (should (eq (lookup-key company-active-map (kbd "C-p")) #'ding)))))

(ert-deftest agent-repl-input-company-return-aborts-then-sends ()
  "`agent-repl-input-company-return' closes the popup, then sends."
  ;; Arrange.
  (let ((calls nil))
    (cl-letf (((symbol-function 'company-abort) (lambda () (push 'abort calls)))
              ((symbol-function 'agent-repl-send)
               (lambda () (interactive) (push 'send calls)))
              ((symbol-function 'this-command-keys-vector) (lambda () (kbd "RET"))))
      (with-temp-buffer
        (agent-repl-input-mode)
        ;; Act.
        (agent-repl-input-company-return)
        ;; Assert.
        (should (equal (nreverse calls) '(abort send)))
        (should (eq this-command #'agent-repl-send))))))

(ert-deftest agent-repl-input-company-return-sends-from-the-return-event ()
  "A graphical frame's `<return>' event sends, though only `RET' is bound."
  ;; Arrange.
  (let ((sent nil))
    (cl-letf (((symbol-function 'company-abort) #'ignore)
              ((symbol-function 'agent-repl-send)
               (lambda () (interactive) (setq sent t)))
              ((symbol-function 'this-command-keys-vector) (lambda () [return])))
      (with-temp-buffer
        (agent-repl-input-mode)
        ;; Act.
        (agent-repl-input-company-return)
        ;; Assert.
        (should sent)))))

(ert-deftest agent-repl-input-company-return-fails-hard-without-a-command ()
  "A composer `RET' bound to no command is an invariant failure, not a no-op."
  ;; Arrange.
  (let ((sent nil))
    (cl-letf (((symbol-function 'company-abort) #'ignore)
              ((symbol-function 'agent-repl-send)
               (lambda () (interactive) (setq sent t)))
              ((symbol-function 'key-binding) (lambda (&rest _) nil)))
      (with-temp-buffer
        (agent-repl-input-mode)
        ;; Act / Assert.
        (should (string-match-p "no command" (cadr (should-error (agent-repl-input-company-return)))))
        (should-not sent)))))

;; THE ONE SHAPE of a composer key in company's popup is
;; `agent-repl--input-company-run-composer-key'.

(ert-deftest agent-repl-input-company-run-composer-key-aborts-then-runs-key ()
  "The helper closes the popup, then runs KEY's composer binding."
  ;; Arrange.
  (let ((calls nil))
    (cl-letf (((symbol-function 'company-abort) (lambda () (push 'abort calls)))
              ((symbol-function 'agent-repl-send)
               (lambda () (interactive) (push 'send calls))))
      (with-temp-buffer
        (agent-repl-input-mode)
        ;; Act.
        (agent-repl--input-company-run-composer-key (kbd "RET"))
        ;; Assert.
        (should (equal (nreverse calls) '(abort send)))
        (should (eq this-command #'agent-repl-send))))))

(ert-deftest agent-repl-input-company-run-composer-key-names-the-unbound-key ()
  "A KEY bound to no command fails hard, naming the key, and runs nothing."
  ;; Arrange.
  (cl-letf (((symbol-function 'company-abort) #'ignore)
            ((symbol-function 'key-binding) (lambda (&rest _) nil)))
    (with-temp-buffer
      (agent-repl-input-mode)
      ;; Act.
      (let ((err (should-error (agent-repl--input-company-run-composer-key (kbd "C-SPC")))))
        ;; Assert.
        (should (string-match-p "composer C-SPC resolves to no command" (cadr err)))))))

(ert-deftest agent-repl-input-company-keys-share-the-one-helper ()
  "Every composer key in company's map runs through the one helper."
  ;; Arrange.
  (let ((map (agent-repl--input-company-map (make-sparse-keymap)))
        (keys nil))
    (cl-letf (((symbol-function 'agent-repl--input-company-run-composer-key)
               (lambda (key) (push key keys))))
      ;; Act.
      (map-keymap (lambda (_event cmd)
                    (unless (eq cmd #'company-complete-selection)
                      (funcall cmd)))
                  map)
      ;; Assert.
      (should (equal (sort (mapcar #'key-description keys) #'string<)
                     '("C-SPC" "RET" "RET"))))))

(ert-deftest agent-repl-input-company-map-control-space-does-not-complete ()
  "`C-SPC' with company's popup up runs the composer's `C-SPC', not a completion."
  ;; Arrange.
  (let ((parent (make-sparse-keymap)))
    (define-key parent (kbd "C-SPC") #'ignore)
    ;; Act.
    (agent-repl-test-input--with-company parent
      ;; Assert.
      (should (eq (lookup-key company-active-map (kbd "C-SPC"))
                  #'agent-repl-input-company-control-space)))))

(ert-deftest agent-repl-input-company-control-space-opens-the-next-entry ()
  "`C-SPC' in the popup on a filled entry closes it and opens the next sibling."
  ;; Arrange.
  (let ((calls nil))
    (cl-letf (((symbol-function 'company-abort) (lambda () (push 'abort calls)))
              ((symbol-function 'agent-repl-prompt-entries--label-at-point)
               (lambda () "1.2 "))
              ((symbol-function 'agent-repl-prompt-entries-advance-or-open-sibling)
               (lambda () (interactive) (push 'advance calls))))
      (with-temp-buffer
        (agent-repl-input-mode)
        (let* ((ours (make-sparse-keymap))
               (minor-mode-map-alist (cons (cons t ours) minor-mode-map-alist)))
          (define-key ours (kbd "C-SPC")
                      (alist-get (kbd "C-SPC") agent-repl-prompt-entries--insert-entry-keys
                                 nil nil #'equal))
          ;; Act.
          (agent-repl-input-company-control-space))
        ;; Assert.
        (should (equal (nreverse calls) '(abort advance)))
        (should (eq this-command
                    #'agent-repl-prompt-entries-advance-or-open-sibling))))))

;;;; ---- The send edge is durable ----

;; A user's send is a once-per-action edge, so its record has to survive the
;; deployment's `info' threshold.  On the debug rung the send that produced a
;; turn could not be read back at all afterwards.

(defvar agent-repl-test-input--info nil
  "Messages the stubbed `agent-repl--info' rung received, newest first.")

(defvar agent-repl-test-input--debug nil
  "Messages the stubbed `agent-repl--log' (debug) rung received, newest first.")

(defvar agent-repl-test-input--warn nil
  "Messages the stubbed `agent-repl--warn' rung received, newest first.")

(defvar agent-repl-test-input--error nil
  "Messages the stubbed `agent-repl--error' rung received, newest first.")

(defmacro agent-repl-test-input--capturing-rungs (&rest body)
  "Run BODY with each logging rung captured separately.
The `error' and `warn' rungs are captured alongside `info' and debug
because a refusal the composer HAS a treatment for must be recorded at
WARN and must never reach the `unknown-error-arm' ERROR branch."
  (declare (indent 0))
  `(let ((agent-repl-test-input--info nil)
         (agent-repl-test-input--debug nil)
         (agent-repl-test-input--warn nil)
         (agent-repl-test-input--error nil))
     (cl-letf (((symbol-function 'agent-repl--emit-info)
                (agent-repl-test--record-into agent-repl-test-input--info))
               ((symbol-function 'agent-repl--emit-log)
                (agent-repl-test--record-into agent-repl-test-input--debug))
               ((symbol-function 'agent-repl--emit-warn)
                (agent-repl-test--record-into agent-repl-test-input--warn))
               ((symbol-function 'agent-repl--emit-error)
                (agent-repl-test--record-into agent-repl-test-input--error)))
       ,@body)))

(defun agent-repl-test-input--rung-has-p (messages prefix)
  "Return non-nil when some message in MESSAGES starts with PREFIX."
  (and (cl-find-if (lambda (m) (string-prefix-p prefix m)) messages) t))

(ert-deftest agent-repl-input-send-records-the-edge-at-info ()
  "The send a person made is recorded on the `info' rung."
  ;; Arrange.
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    ;; Act.
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      ;; Assert.
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--info "elisp.input.send ws=ws-one")))))

(ert-deftest agent-repl-input-send-is-never-recorded-on-the-debug-rung ()
  "The send record must not sit below the durable threshold."
  ;; Arrange.
  (agent-repl-test-input--with
    (agent-repl-test-input--type "hello")
    ;; Act.
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      ;; Assert.
      (should-not (agent-repl-test-input--rung-has-p
                   agent-repl-test-input--debug "elisp.input.send ws=")))))

(ert-deftest agent-repl-input-send-empty-records-the-edge-at-info ()
  "A send with nothing to say is still an action the person took."
  ;; Arrange.
  (agent-repl-test-input--with
    ;; Act.
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      ;; Assert.
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--info "elisp.input.send-empty ws=ws-one")))))

(ert-deftest agent-repl-input-send-empty-is-never-recorded-on-the-debug-rung ()
  "The empty-send record must not sit below the durable threshold."
  ;; Arrange.
  (agent-repl-test-input--with
    ;; Act.
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      ;; Assert.
      (should-not (agent-repl-test-input--rung-has-p
                   agent-repl-test-input--debug "elisp.input.send-empty ws=")))))

;;;; ---- The cold gate, and the session that is simply absent ----

;; Owner's report, 2026-09-14: three prompts to a workspace parked at its cold
;; gate were answered `no_session' and fell through this composer's catch-all,
;; which recorded `elisp.input.unknown-error-arm' at ERROR and echoed
;; "submission refused (:no-session)".  Both arms are ANSWERS with a place to
;; go -- the panel, and the daemon's own bring-up -- so both are handled here,
;; at WARN, without queueing and without costing the user their text.

(defconst agent-repl-test-input--cold-gate-detail
  "context cold -- 412k tokens would be re-read"
  "A cold gate's own account, as the daemon states it.")

(defun agent-repl-test-input--cold-gate-answer (detail)
  "Return a scripted `cold_gate' refusal carrying DETAIL."
  (list :response (list :arm :error
                        :value (list :reason (list :arm :cold-gate
                                                   :value (list :detail detail))))))

(defun agent-repl-test-input--model-refusal-answer (arm detail)
  "Return a scripted refused-`/model' answer under ARM carrying DETAIL."
  (list :response (list :arm :error
                        :value (list :reason (list :arm arm
                                                   :value (list :detail detail))))))

(ert-deftest agent-repl-input-model-refusal-shows-the-refusals-own-sentence ()
  "A refused `/model' act says why, in the refusal's own words."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          (agent-repl-test-input--model-refusal-answer
           :model-not-in-catalog "\"opus\" is not in this session's model catalog"))
    (agent-repl-test-input--type "/model opus")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (seq-some (lambda (text)
                        (string-match-p "model change refused -- \"opus\" is not in this session's model catalog"
                                        text))
                      agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-model-refusal-is-not-queued-as-an-outage ()
  "A refused `/model' act is an answer: nothing is held for a re-drive."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          (agent-repl-test-input--model-refusal-answer :model-refused "refused"))
    (agent-repl-test-input--type "/model opus")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not agent-repl-test-input--queued)))

(ert-deftest agent-repl-input-model-refusal-never-reaches-the-unknown-error-arm ()
  "Both model arms are HANDLED, so the catch-all's ERROR record must not fire."
  (dolist (arm '(:model-not-in-catalog :model-refused))
    (agent-repl-test-input--with
      ;; Arrange
      (setq agent-repl-test-input--answer
            (agent-repl-test-input--model-refusal-answer arm "refused"))
      (agent-repl-test-input--type "/model opus")
      ;; Act
      (agent-repl-test-input--capturing-rungs
        (agent-repl--send :user-sent)
        ;; Assert
        (should-not (agent-repl-test-input--rung-has-p
                     agent-repl-test-input--error
                     "elisp.input.unknown-error-arm"))))))

(defconst agent-repl-test-input--ask-answered-answer
  '(:response (:arm :success :value (:arm :ask-answered :value nil)))
  "A scripted `ask_answered' success: the send answered a standing ask.")

(ert-deftest agent-repl-input-ask-answered-arm-clears-the-composer ()
  "A typed answer to a standing ask landed: nothing awaited, so the input
clears."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--ask-answered-answer)
    (agent-repl-test-input--type "use OAuth")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--composer-text) ""))))

(ert-deftest agent-repl-input-ask-answered-arm-runs-no-posthooks ()
  "No turn was minted, so there is nothing for a posthook to post-process."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--ask-answered-answer)
    (let* ((ran nil)
           (agent-repl-send-posthooks
            (list (cons "" (lambda (_ws _raw) (setq ran t))))))
      (agent-repl-test-input--type "use OAuth")
      (agent-repl--send :user-sent)
      (should-not ran))))

(ert-deftest agent-repl-input-ask-answered-arm-is-recorded ()
  "The typed answer is recorded at INFO, never as an unknown success arm."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--ask-answered-answer)
    (agent-repl-test-input--type "use OAuth")
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--info "elisp.input.ask-answered"))
      (should-not (agent-repl-test-input--rung-has-p
                   agent-repl-test-input--error "elisp.input.unknown-success-arm")))))

(defconst agent-repl-test-input--response-revising-answer
  '(:response (:arm :success
               :value (:arm :response-revising :value (:row (:value "row-1")))))
  "A scripted `response_revising' success: the send revises a final
response whose words were highlighted.")

(ert-deftest agent-repl-input-response-revising-arm-clears-the-composer ()
  "A prompt that revises a highlighted response landed: nothing awaited,
so the input clears."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--response-revising-answer)
    (agent-repl-test-input--type "what does this mean")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--composer-text) ""))))

(ert-deftest agent-repl-input-response-revising-arm-runs-no-posthooks ()
  "No turn was minted, so there is nothing for a posthook to post-process."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--response-revising-answer)
    (let* ((ran nil)
           (agent-repl-send-posthooks
            (list (cons "" (lambda (_ws _raw) (setq ran t))))))
      (agent-repl-test-input--type "what does this mean")
      (agent-repl--send :user-sent)
      (should-not ran))))

(ert-deftest agent-repl-input-response-revising-arm-is-recorded ()
  "The revision is recorded at INFO, never as an unknown success arm."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--response-revising-answer)
    (agent-repl-test-input--type "what does this mean")
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--info "elisp.input.response-revising"))
      (should-not (agent-repl-test-input--rung-has-p
                   agent-repl-test-input--error "elisp.input.unknown-success-arm")))))

(defconst agent-repl-test-input--ask-not-standing-answer
  '(:response (:arm :error :value (:reason (:arm :ask-not-standing :value nil))))
  "A scripted `ask_not_standing' refusal: the ask settled first.")

(ert-deftest agent-repl-input-ask-not-standing-keeps-the-text ()
  "The typed answer reached nobody, so the composer keeps the text."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--ask-not-standing-answer)
    (agent-repl-test-input--type "use OAuth")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--composer-text) "use OAuth"))))

(ert-deftest agent-repl-input-ask-not-standing-is-not-queued ()
  "A re-drive would reach the session as a prompt the user never meant, so
nothing is held."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--ask-not-standing-answer)
    (agent-repl-test-input--type "use OAuth")
    (agent-repl--send :user-sent)
    (should-not agent-repl-test-input--queued)))

(ert-deftest agent-repl-input-ask-not-standing-flashes-and-records-it ()
  "The refusal says what happened and is recorded at INFO, not as an
unknown arm."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--ask-not-standing-answer)
    (agent-repl-test-input--type "use OAuth")
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      (should (equal (agent-repl-test-input--notice)
                     agent-repl--input-ask-not-standing-flash))
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--info "elisp.input.refused-ask-not-standing"))
      (should-not (agent-repl-test-input--rung-has-p
                   agent-repl-test-input--error "elisp.input.unknown-error-arm")))))


(defconst agent-repl-test-input--ask-session-ended-answer
  '(:response (:arm :error :value (:reason (:arm :ask-session-ended :value nil))))
  "A scripted `ask_session_ended' refusal: the ask's session is gone.")

(ert-deftest agent-repl-input-ask-session-ended-keeps-the-text ()
  "The typed answer reached nobody, so the composer keeps the text."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--ask-session-ended-answer)
    (agent-repl-test-input--type "use OAuth")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--composer-text) "use OAuth"))))

(ert-deftest agent-repl-input-ask-session-ended-reads-alike-typed-and-numbered ()
  "A typed answer and a numbered answer to a dead ask say the same sentence."
  (should (equal (agent-repl--input-answer-refusal-text (list :arm :ask-session-ended :value nil))
                 agent-repl--input-ask-session-ended-flash)))

(ert-deftest agent-repl-input-ask-session-ended-is-not-queued ()
  "The card was settled abandoned, so nothing is held for a re-drive."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--ask-session-ended-answer)
    (agent-repl-test-input--type "use OAuth")
    (agent-repl--send :user-sent)
    (should-not agent-repl-test-input--queued)))

(ert-deftest agent-repl-input-ask-session-ended-says-the-session-ended ()
  "The refusal says the ask's session ended, never that it was already
answered, and is recorded at INFO, not as an unknown arm."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--ask-session-ended-answer)
    (agent-repl-test-input--type "use OAuth")
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      (should (equal (agent-repl-test-input--notice)
                     "the question's session ended before it was answered; nothing was sent"))
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--info "elisp.input.refused-ask-session-ended"))
      (should-not (agent-repl-test-input--rung-has-p
                   agent-repl-test-input--error "elisp.input.unknown-error-arm")))))

(defconst agent-repl-test-input--thread-awaiting-answer
  '(:response (:arm :error :value (:reason (:arm :thread-awaiting-first-answer :value nil))))
  "A scripted `thread_awaiting_first_answer' refusal: the thread's first
answer has not landed yet.")

(ert-deftest agent-repl-input-thread-awaiting-first-answer-keeps-the-text ()
  "Nothing was sent, so the composer keeps the question for later."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--thread-awaiting-answer)
    (agent-repl-test-input--type "and then?")
    (agent-repl--send :user-sent)
    (should (equal (agent-repl-test-input--composer-text) "and then?"))))

(ert-deftest agent-repl-input-thread-awaiting-first-answer-is-not-queued ()
  "A re-drive would meet the same refusal until the answer lands, so
nothing is held."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--thread-awaiting-answer)
    (agent-repl-test-input--type "and then?")
    (agent-repl--send :user-sent)
    (should-not agent-repl-test-input--queued)))

(ert-deftest agent-repl-input-thread-awaiting-first-answer-flashes-and-records-it ()
  "The refusal says what happened and is recorded at INFO, not as an
unknown arm."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer agent-repl-test-input--thread-awaiting-answer)
    (agent-repl-test-input--type "and then?")
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      (should (equal (agent-repl-test-input--notice)
                     agent-repl--input-thread-awaiting-first-answer-flash))
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--info "elisp.input.refused-thread-awaiting-first-answer"))
      (should-not (agent-repl-test-input--rung-has-p
                   agent-repl-test-input--error "elisp.input.unknown-error-arm")))))

(ert-deftest agent-repl-input-say-refusal-flashes-and-echoes-the-sentence ()
  "The helper flashes the sentence in the composer and echoes it alone."
  (agent-repl-test-input--with
    (agent-repl--input-say-refusal "ws-one" "refused for a reason")
    (should (equal (agent-repl-test-input--notice)
                   "refused for a reason"))
    (should (member "agent-repl: refused for a reason" agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-say-refusal-appends-a-detail-verbatim ()
  "A non-empty detail rides the echo in parentheses, verbatim."
  (agent-repl-test-input--with
    (agent-repl--input-say-refusal "ws-one" "refused" "the daemon's words")
    (should (member "agent-repl: refused (the daemon's words)" agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-say-refusal-drops-an-empty-detail ()
  "An empty detail adds nothing, not an empty pair of parentheses."
  (agent-repl-test-input--with
    (agent-repl--input-say-refusal "ws-one" "refused" "")
    (should (member "agent-repl: refused" agent-repl-test-input--messages))))

(defconst agent-repl-test-input--no-session-answer
  '(:response (:arm :error :value (:reason (:arm :no-session :value nil))))
  "A scripted `no_session' refusal: a workspace with no session at all.")

(ert-deftest agent-repl-input-cold-gate-flashes-the-panel-sentence ()
  "The gate is answered in the panel, so the flash names the panel."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          (agent-repl-test-input--cold-gate-answer
           agent-repl-test-input--cold-gate-detail))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (equal (agent-repl-test-input--notice)
                   "cold gate: answer it in the panel (clear / compact / resume)"))))

(ert-deftest agent-repl-input-cold-gate-echoes-the-daemons-detail ()
  "The gate's own account rides into the echo area verbatim."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          (agent-repl-test-input--cold-gate-answer
           agent-repl-test-input--cold-gate-detail))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (seq-some (lambda (text)
                        (string-match-p
                         (regexp-quote
                          (format "(%s)" agent-repl-test-input--cold-gate-detail))
                         text))
                      agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-cold-gate-omits-an-empty-detail ()
  "An empty detail leaves the flash sentence alone, with no dangling parens."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer (agent-repl-test-input--cold-gate-answer ""))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not (seq-some (lambda (text) (string-match-p "()" text))
                          agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-cold-gate-records-at-warn ()
  "A standing the user answers is a WARN, under its own operation token."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          (agent-repl-test-input--cold-gate-answer
           agent-repl-test-input--cold-gate-detail))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      ;; Assert
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--warn
               "elisp.input.refused-cold-gate ws=ws-one")))))

(ert-deftest agent-repl-input-cold-gate-never-reaches-the-unknown-error-arm ()
  "The arm is HANDLED, so the catch-all's ERROR record must not fire."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          (agent-repl-test-input--cold-gate-answer
           agent-repl-test-input--cold-gate-detail))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      ;; Assert
      (should-not (agent-repl-test-input--rung-has-p
                   agent-repl-test-input--error
                   "elisp.input.unknown-error-arm")))))

(ert-deftest agent-repl-input-cold-gate-does-not-queue-the-prompt ()
  "A re-drive would meet the same gate, so nothing is held."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          (agent-repl-test-input--cold-gate-answer
           agent-repl-test-input--cold-gate-detail))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not agent-repl-test-input--queued)))

(ert-deftest agent-repl-input-cold-gate-restores-the-composer ()
  "A `cold_gate\\=' refusal restores the composer text.
The gate is answered in the panel and the prompt is resubmitted after, so
the words stay in front of the user rather than only in the ring."
  ;; Arrange.
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          (agent-repl-test-input--cold-gate-answer
           agent-repl-test-input--cold-gate-detail))
    (agent-repl-test-input--type "hello")
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal (agent-repl-test-input--composer-text) "hello"))))

(ert-deftest agent-repl-input-no-session-flashes-that-nothing-was-started ()
  "The arm is a session the daemon could not bring back, so the flash says so.
A session that is merely down is held and revived, never refused, so the
flash never claims a start is under way."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer agent-repl-test-input--no-session-answer)
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (equal (agent-repl-test-input--notice)
                   "no session, and the daemon could not start one; nothing was sent"))))

(ert-deftest agent-repl-input-no-session-echoes-the-sentence-plainly ()
  "The echo says the same thing the flash does, with nothing appended."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer agent-repl-test-input--no-session-answer)
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (member "agent-repl: no session, and the daemon could not start one; nothing was sent"
                    agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-no-session-echoes-the-daemons-account ()
  "The daemon's account of why it could not start a session follows the echo."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :no-session
                                                   :value (:detail "no revival is wired for this workspace"))))))
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (member "agent-repl: no session, and the daemon could not start one; nothing was sent (no revival is wired for this workspace)"
                    agent-repl-test-input--messages))))

(ert-deftest agent-repl-input-refusal-detail-reads-the-arms-detail ()
  "A refusal's `detail' is read off its value, and is \"\" when absent."
  (should (equal (list (agent-repl--input-refusal-detail '(:arm :no-session :value (:detail "why")))
                       (agent-repl--input-refusal-detail '(:arm :no-session :value nil)))
                 '("why" ""))))

(ert-deftest agent-repl-input-no-session-records-at-warn ()
  "A session the daemon could not bring back is a WARN, under its own token."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer agent-repl-test-input--no-session-answer)
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      ;; Assert
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--warn
               "elisp.input.refused-no-session ws=ws-one")))))

(ert-deftest agent-repl-input-no-session-never-reaches-the-unknown-error-arm ()
  "The owner's report was exactly this ERROR record; it must not fire."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer agent-repl-test-input--no-session-answer)
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl-test-input--capturing-rungs
      (agent-repl--send :user-sent)
      ;; Assert
      (should-not (agent-repl-test-input--rung-has-p
                   agent-repl-test-input--error
                   "elisp.input.unknown-error-arm")))))

(ert-deftest agent-repl-input-no-session-does-not-queue-the-prompt ()
  "It is an ANSWER, not an outage, so the hold queue is not involved."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer agent-repl-test-input--no-session-answer)
    (agent-repl-test-input--type "hello")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not agent-repl-test-input--queued)))

;;;; ---- Keybindings -----------------------------------------------------

(ert-deftest agent-repl-test-input-ck-interrupts-the-turn ()
  "`C-c C-k' in the composer is bound to the turn interrupt.
Bound with `define-key' (not the `map!' form, a no-op under `emacs -Q'),
so the binding itself is observable here -- restored on the very chord that
used to interrupt before the overhaul."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "C-c C-k"))
              #'agent-repl-interrupt-turn)))

(ert-deftest agent-repl-test-input-ret-sends-in-the-plain-map ()
  "`RET' in the composer's plain mode map sends, so emacs state can send.
The `map!' `:ni' entry reaches evil's normal and insert maps only."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "RET"))
              #'agent-repl-send)))

(ert-deftest agent-repl-test-input-s-ret-inserts-newline-in-the-plain-map ()
  "`S-RET' in the composer's plain mode map inserts a newline, without sending."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "S-RET"))
              #'newline)))

(ert-deftest agent-repl-test-input-interrupt-turn-is-a-command ()
  "The chord's target is a real interactive command, not a dead symbol."
  (should (commandp #'agent-repl-interrupt-turn)))

;;;; ---- Feed text zoom (C-+ / C--) --------------------------------------

(ert-deftest agent-repl-test-input-zoom-keys-are-planted-in-every-evil-state ()
  "Both zoom chords go into each Evil state map, where Doom's own would win."
  ;; Arrange
  (let ((planted nil)
        (map (make-sparse-keymap)))
    (cl-letf (((symbol-function 'evil-define-key*)
               (lambda (state _map key def)
                 (push (list state (key-description key) def) planted))))
      ;; Act
      (agent-repl-bind-feed-zoom-keys map))
    ;; Assert
    (should (= (length planted) (* 5 3)))
    (should (member '(normal "C-+" agent-repl-feed-text-scale-increase) planted))
    (should (member '(insert "C--" agent-repl-feed-text-scale-decrease) planted))))

(ert-deftest agent-repl-test-input-zoom-keys-bind-the-map-itself ()
  "The chords bind in the map itself too, observable under -Q."
  ;; Arrange
  (let ((map (make-sparse-keymap)))
    (cl-letf (((symbol-function 'evil-define-key*) #'ignore))
      ;; Act
      (agent-repl-bind-feed-zoom-keys map))
    ;; Assert
    (should (eq (lookup-key map (kbd "C-+")) #'agent-repl-feed-text-scale-increase))
    (should (eq (lookup-key map (kbd "C--")) #'agent-repl-feed-text-scale-decrease))))

(ert-deftest agent-repl-test-input-zoom-keys-plant-c-equal-as-increase ()
  "`C-=' goes into each Evil state map as the zoom-in command."
  ;; Arrange
  (let ((planted nil)
        (map (make-sparse-keymap)))
    (cl-letf (((symbol-function 'evil-define-key*)
               (lambda (state _map key def)
                 (push (list state (key-description key) def) planted))))
      ;; Act
      (agent-repl-bind-feed-zoom-keys map))
    ;; Assert
    (should (seq-every-p
             (lambda (state)
               (member (list state "C-=" #'agent-repl-feed-text-scale-increase) planted))
             '(normal motion visual insert emacs)))))

(ert-deftest agent-repl-test-input-zoom-keys-bind-c-equal-in-the-map-itself ()
  "`C-=' binds the zoom-in command in the map itself, observable under -Q."
  ;; Arrange
  (let ((map (make-sparse-keymap)))
    (cl-letf (((symbol-function 'evil-define-key*) #'ignore))
      ;; Act
      (agent-repl-bind-feed-zoom-keys map))
    ;; Assert
    (should (eq (lookup-key map (kbd "C-=")) #'agent-repl-feed-text-scale-increase))))

(ert-deftest agent-repl-test-input-feed-text-scale-increase-is-a-command ()
  "The zoom-in target is a real interactive command (so auto-repeat works)."
  (should (commandp #'agent-repl-feed-text-scale-increase)))

(ert-deftest agent-repl-test-input-feed-text-scale-decrease-is-a-command ()
  "The zoom-out target is a real interactive command (so auto-repeat works)."
  (should (commandp #'agent-repl-feed-text-scale-decrease)))

(ert-deftest agent-repl-test-input-c-plus-zooms-feed-in ()
  "`C-+' in the composer is bound to the feed zoom-in command.
Bound with `define-key' (not the `map!' no-op under `emacs -Q'), so the
override of Doom's global text-scale binding is observable here."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "C-+"))
              #'agent-repl-feed-text-scale-increase)))

(ert-deftest agent-repl-test-input-c-minus-zooms-feed-out ()
  "`C--' in the composer is bound to the feed zoom-out command."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "C--"))
              #'agent-repl-feed-text-scale-decrease)))

(ert-deftest agent-repl-test-input-c-equal-zooms-feed-in ()
  "`C-=' in the composer is bound to the feed zoom-in command, as `C-+' is."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "C-="))
              #'agent-repl-feed-text-scale-increase)))

(ert-deftest agent-repl-test-input-feed-text-scale-increase-sends-increase ()
  "Zoom-in asks the daemon for one INCREASE step."
  (agent-repl-test-input--with
    ;; Arrange
    (let (requests)
      (cl-letf (((symbol-function 'agent-repl-rpc-adjust-feed-text-scale)
                 (lambda (_conn request &rest keys)
                   (push request requests)
                   (funcall (plist-get keys :on-response) '(:scale 1.02)))))
        ;; Act
        (agent-repl-feed-text-scale-increase))
      ;; Assert
      (should (eq (plist-get (car requests) :direction) :increase)))))

(ert-deftest agent-repl-test-input-feed-text-scale-decrease-sends-decrease ()
  "Zoom-out asks the daemon for one DECREASE step."
  (agent-repl-test-input--with
    ;; Arrange
    (let (requests)
      (cl-letf (((symbol-function 'agent-repl-rpc-adjust-feed-text-scale)
                 (lambda (_conn request &rest keys)
                   (push request requests)
                   (funcall (plist-get keys :on-response) '(:scale 0.98)))))
        ;; Act
        (agent-repl-feed-text-scale-decrease))
      ;; Assert
      (should (eq (plist-get (car requests) :direction) :decrease)))))

;;;; ---- Feed selection (reply to a response, roll back to a prompt) -------

(defvar agent-repl-test-input--selection-kind nil
  "The selection kind the stubbed host watch reports for the composer's workspace.")

(defvar agent-repl-test-input--select-requests nil
  "Every `SelectFeedRow' request the stubbed rpc received, newest first.")

(defmacro agent-repl-test-input--with-select (answer &rest body)
  "Run BODY in a composer whose `SelectFeedRow' answers ANSWER.
ANSWER is `(:response PLIST)' or `(:failure DETAIL)'; nil answers nothing.
The host watch's selection kind is `agent-repl-test-input--selection-kind'."
  (declare (indent 1))
  `(agent-repl-test-input--with
     (let ((agent-repl-test-input--select-requests nil)
           (agent-repl-test-input--selection-kind nil)
           (answer ,answer))
       (cl-letf (((symbol-function 'agent-repl-host-selection)
                  (lambda (_ws) agent-repl-test-input--selection-kind))
                 ((symbol-function 'agent-repl-rpc-select-feed-row)
                  (lambda (_conn request &rest keys)
                    (push request agent-repl-test-input--select-requests)
                    (pcase (car answer)
                      (:response (funcall (plist-get keys :on-response) (cadr answer)))
                      (:failure (funcall (plist-get keys :on-failure) (cadr answer)))))))
         ,@body))))

(defmacro agent-repl-test-input--with-open-image (answer &rest body)
  "Run BODY in a composer whose `OpenFeedImage' answers ANSWER.
ANSWER is `(:response PLIST)' or `(:failure DETAIL)'.  Each request the
stubbed rpc received is pushed onto `requests'."
  (declare (indent 1))
  `(agent-repl-test-input--with
     (let ((requests nil)
           (answer ,answer))
       (cl-letf (((symbol-function 'agent-repl-rpc-open-feed-image)
                  (lambda (_conn request &rest keys)
                    (push request requests)
                    (pcase (car answer)
                      (:response (funcall (plist-get keys :on-response) (cadr answer)))
                      (:failure (funcall (plist-get keys :on-failure) (cadr answer)))))))
         ,@body))))

(ert-deftest agent-repl-test-input-open-feed-image-sends-the-composer-image ()
  "A composer image click sends the composer arm, the ImageBlock the send would carry."
  (agent-repl-test-input--with-open-image '(:response (:arm :success :value nil))
    ;; Act
    (agent-repl--input-open-feed-image "ws-one" '(:path "/w/clip.png" :media-type "image/png"))
    ;; Assert
    (should (equal (plist-get (car requests) :image)
                   '(:arm :composer
                     :value (:image (:location (:arm :path :value (:path "/w/clip.png"))
                                     :media-type "image/png")))))))

(ert-deftest agent-repl-test-input-open-feed-image-success-is-recorded-at-info ()
  "An opened image is recorded at INFO, naming its path."
  (agent-repl-test-input--with-open-image '(:response (:arm :success :value nil))
    (let ((infos nil))
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl--input-open-feed-image "ws-one" '(:path "/w/clip.png" :media-type "image/png")))
      ;; Assert
      (should (member "elisp.input.open-feed-image-answered ws=ws-one path=/w/clip.png" infos)))))

(ert-deftest agent-repl-test-input-open-feed-image-refusal-flashes-its-detail ()
  "An unservable image is refused, flashed with the daemon's detail."
  (agent-repl-test-input--with-open-image
      '(:response (:arm :error :value (:cause (:arm :unservable :value (:detail "not absolute")))))
    ;; Act
    (agent-repl--input-open-feed-image "ws-one" '(:path "clip.png" :media-type "image/png"))
    ;; Assert
    (should (string-match-p "image: cannot be shown (not absolute)" (or (agent-repl-test-input--notice) "")))))

(ert-deftest agent-repl-test-input-open-feed-image-failure-flashes ()
  "An open the daemon never answered flashes the composer."
  (agent-repl-test-input--with-open-image '(:failure (:kind :transport :message "down"))
    ;; Act
    (agent-repl--input-open-feed-image "ws-one" '(:path "/w/clip.png" :media-type "image/png"))
    ;; Assert
    (should (string-match-p "image: the daemon did not answer" (or (agent-repl-test-input--notice) "")))))

(defun agent-repl-test-input--select-outcome (arm)
  "A `SelectFeedRow' success answer whose outcome is ARM."
  (list :response
        (list :arm :success
              :value (list :outcome (list :arm arm :value nil)))))

(defconst agent-repl-test-input--select-refused
  '(:response (:arm :error :value (:cause (:arm :unknown-workspace :value nil))))
  "A `SelectFeedRow' refusal answer.")

(defun agent-repl-test-input--notice ()
  "Return the newest notice the composer handed its page, or nil."
  (car agent-repl-test-input--notices))

(defun agent-repl-test-input--last-move ()
  "Return the move of the last `SelectFeedRow' request sent."
  (plist-get (car agent-repl-test-input--select-requests) :move))

(ert-deftest agent-repl-test-input-turn-boundary-select-prev-is-a-command ()
  "The `M-s-k' target is a real interactive command."
  (should (commandp #'agent-repl-turn-boundary-select-prev)))

(ert-deftest agent-repl-test-input-turn-boundary-select-next-is-a-command ()
  "The `M-s-j' target is a real interactive command."
  (should (commandp #'agent-repl-turn-boundary-select-next)))

(ert-deftest agent-repl-test-input-selection-escape-is-a-command ()
  "The command-mode escape target is a real interactive command."
  (should (commandp #'agent-repl-input-selection-escape)))

(ert-deftest agent-repl-test-input-meta-super-k-steps-turn-boundaries-older ()
  "`M-s-k' in the composer is bound to the older (upward) step, in both states."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "M-s-k"))
              #'agent-repl-turn-boundary-select-prev)))

(ert-deftest agent-repl-test-input-meta-super-j-steps-turn-boundaries-newer ()
  "`M-s-j' in the composer is bound to the newer (downward) step, in both states."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "M-s-j"))
              #'agent-repl-turn-boundary-select-next)))

(ert-deftest agent-repl-test-input-old-selection-chords-are-unbound ()
  "The retired selection chords no longer step the selection in the composer."
  (dolist (key '("C-S-p" "C-S-n"))
    (should-not (lookup-key agent-repl-input-mode-map (kbd key)))))

(ert-deftest agent-repl-test-input-turn-boundary-select-prev-steps-older ()
  "`M-s-k' asks the daemon to step the turn boundaries OLDER."
  (agent-repl-test-input--with-select (agent-repl-test-input--select-outcome :selected)
    ;; Act
    (agent-repl-turn-boundary-select-prev)
    ;; Assert
    (should (equal (agent-repl-test-input--last-move)
                   '(:arm :turn-boundary :value (:direction :older))))))

(ert-deftest agent-repl-test-input-turn-boundary-select-next-steps-newer ()
  "`M-s-j' asks the daemon to step the turn boundaries NEWER."
  (agent-repl-test-input--with-select (agent-repl-test-input--select-outcome :selected)
    ;; Act
    (agent-repl-turn-boundary-select-next)
    ;; Assert
    (should (equal (agent-repl-test-input--last-move)
                   '(:arm :turn-boundary :value (:direction :newer))))))

(ert-deftest agent-repl-test-input-a-turn-boundary-step-reports-the-feed-navigated ()
  "A step through the feed\='s turn boundaries is the user moving through the feed."
  (agent-repl-test-input--with-select (agent-repl-test-input--select-outcome :selected)
    ;; Act
    (agent-repl-turn-boundary-select-next)
    ;; Assert
    (should (equal agent-repl-test-input--interactions '(("ws-one" :feed-navigated))))))

(ert-deftest agent-repl-test-input-select-addresses-this-workspace ()
  "A step names its workspace by the daemon-minted ref."
  (agent-repl-test-input--with-select (agent-repl-test-input--select-outcome :selected)
    ;; Act
    (agent-repl-turn-boundary-select-prev)
    ;; Assert
    (should (equal (plist-get (car agent-repl-test-input--select-requests) :workspace)
                   agent-repl-test-input--ref))))

(ert-deftest agent-repl-test-input-step-with-nothing-selectable-flashes ()
  "A step that finds no prompt or final response says so."
  (agent-repl-test-input--with-select
      (agent-repl-test-input--select-outcome :nothing-selectable)
    ;; Act
    (agent-repl-turn-boundary-select-prev)
    ;; Assert
    (should (equal (agent-repl-test-input--notice)
                   "selection: no prompt or final response to select"))))

(ert-deftest agent-repl-test-input-selected-step-flashes-nothing ()
  "A step that lands on a row leaves the composer quiet."
  (agent-repl-test-input--with-select (agent-repl-test-input--select-outcome :selected)
    ;; Act
    (agent-repl-turn-boundary-select-prev)
    ;; Assert
    (should-not (agent-repl-test-input--notice))))

(ert-deftest agent-repl-test-input-refused-step-flashes ()
  "A refused step flashes the composer under the selection prefix."
  (agent-repl-test-input--with-select agent-repl-test-input--select-refused
    ;; Act
    (agent-repl-turn-boundary-select-next)
    ;; Assert
    (should (equal (agent-repl-test-input--notice) "selection: selection refused"))))

;;;; ---- Focusing the composer for a reply ----

(defmacro agent-repl-test-input--focusing (shown &rest body)
  "Run BODY with the composer in a second window when SHOWN, else in none.
The window lookup is stubbed to answer that window (or nil), the other
window is selected first, and `evil-insert-state' records the buffer it
ran in onto `insert-buffers'; every INFO record lands on `infos'."
  (declare (indent 1))
  `(agent-repl-test-input--with
     (save-window-excursion
       (delete-other-windows)
       (let* ((composer-window (and ,shown (split-window)))
              (insert-buffers nil)
              (infos nil))
         (when composer-window
           (set-window-buffer composer-window agent-repl-test-input--buffer))
         (cl-letf (((symbol-function 'agent-repl-window--panel-window)
                    (lambda (kind ws &optional _frame)
                      (and (eq kind :input) (equal ws "ws-one") composer-window)))
                   ((symbol-function 'evil-insert-state)
                    (lambda (&optional _arg) (push (current-buffer) insert-buffers)))
                   ((symbol-function 'agent-repl--emit-info)
                    (agent-repl-test--record-into infos)))
           ,@body)))))

(ert-deftest agent-repl-test-input-focus-for-reply-selects-the-composer-window ()
  "A shown composer takes the keyboard."
  (agent-repl-test-input--focusing t
    ;; Act
    (agent-repl-input-focus-for-reply "ws-one")
    ;; Assert
    (should (eq (selected-window) composer-window))))

(ert-deftest agent-repl-test-input-focus-for-reply-enters-insert-state-in-the-composer ()
  "The composer is put in insert state, in its own buffer."
  (agent-repl-test-input--focusing t
    ;; Act
    (agent-repl-input-focus-for-reply "ws-one")
    ;; Assert
    (should (equal insert-buffers (list agent-repl-test-input--buffer)))))

(ert-deftest agent-repl-test-input-focus-for-reply-answers-the-composer-window ()
  "The window that took the keyboard is the answer."
  (agent-repl-test-input--focusing t
    ;; Act / Assert
    (should (eq (agent-repl-input-focus-for-reply "ws-one") composer-window))))

(ert-deftest agent-repl-test-input-focus-for-reply-is-recorded-at-info ()
  "Taking the keyboard leaves an INFO record naming the outcome."
  (agent-repl-test-input--focusing t
    ;; Act
    (agent-repl-input-focus-for-reply "ws-one")
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "elisp.input.focus-for-reply ws=ws-one outcome=focused" m))
                     infos))))

(ert-deftest agent-repl-test-input-focus-for-reply-without-a-composer-window-moves-nothing ()
  "No composer on the frame leaves the selected window and evil state alone."
  (agent-repl-test-input--focusing nil
    ;; Arrange
    (let ((before (selected-window)))
      ;; Act
      (should-not (agent-repl-input-focus-for-reply "ws-one"))
      ;; Assert
      (should (equal (list (selected-window) insert-buffers) (list before nil))))))

(ert-deftest agent-repl-test-input-focus-for-reply-without-a-composer-window-is-recorded ()
  "No composer on the frame is recorded at INFO, naming why nothing moved."
  (agent-repl-test-input--focusing nil
    ;; Act
    (agent-repl-input-focus-for-reply "ws-one")
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "focus-for-reply ws=ws-one outcome=no-composer-window" m))
                     infos))))

(ert-deftest agent-repl-test-input-refused-step-is-logged ()
  "A refused step is logged at WARN with its cause."
  (agent-repl-test-input--with-select agent-repl-test-input--select-refused
    ;; Arrange
    (let ((warned nil))
      (cl-letf (((symbol-function 'agent-repl--emit-warn)
                 (agent-repl-test--record-into warned)))
        ;; Act
        (agent-repl-turn-boundary-select-prev))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "select-feed-row-refused.*unknown-workspace" m))
                       warned)))))

(ert-deftest agent-repl-test-input-failed-step-flashes ()
  "A step the daemon never answered flashes the composer."
  (agent-repl-test-input--with-select '(:failure (:kind :transport :message "down"))
    ;; Act
    (agent-repl-turn-boundary-select-prev)
    ;; Assert
    (should (equal (agent-repl-test-input--notice) "selection: the daemon did not answer"))))

(ert-deftest agent-repl-test-input-failed-step-is-logged ()
  "A step the daemon never answered is logged at WARN with the detail."
  (agent-repl-test-input--with-select '(:failure (:kind :transport :message "down"))
    ;; Arrange
    (let ((warned nil))
      (cl-letf (((symbol-function 'agent-repl--emit-warn)
                 (agent-repl-test--record-into warned)))
        ;; Act
        (agent-repl-turn-boundary-select-next))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "select-feed-row-failure.*down" m))
                       warned)))))

(ert-deftest agent-repl-test-input-unknown-answer-arm-is-logged-as-error ()
  "An answer arm the composer does not know is an ERROR, never silence."
  (agent-repl-test-input--with-select '(:response (:arm :accepted :value nil))
    ;; Arrange
    (let ((errors nil))
      (cl-letf (((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into errors)))
        ;; Act
        (agent-repl-turn-boundary-select-next))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "select-feed-row-unknown-arm" m))
                       errors)))))

(ert-deftest agent-repl-test-input-step-without-a-ref-sends-nothing ()
  "A workspace not registered yet sends no step."
  (agent-repl-test-input--with-select (agent-repl-test-input--select-outcome :selected)
    ;; Arrange
    (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (_ws) nil)))
      ;; Act
      (agent-repl-turn-boundary-select-prev))
    ;; Assert
    (should-not agent-repl-test-input--select-requests)))

(ert-deftest agent-repl-test-input-step-without-a-ref-flashes ()
  "A workspace not registered yet says so under the step's prefix."
  (agent-repl-test-input--with-select (agent-repl-test-input--select-outcome :selected)
    ;; Arrange
    (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (_ws) nil)))
      ;; Act
      (agent-repl-turn-boundary-select-prev))
    ;; Assert
    (should (equal (agent-repl-test-input--notice) "selection: workspace not ready"))))

(ert-deftest agent-repl-test-input-step-without-a-connection-flashes ()
  "No daemon connection says so under the step's prefix."
  (agent-repl-test-input--with-select (agent-repl-test-input--select-outcome :selected)
    ;; Arrange
    (cl-letf (((symbol-function 'agent-repl-host-conn) (lambda (_ws) nil))
              ((symbol-function 'agent-repl-link-primary) (lambda () nil)))
      ;; Act
      (agent-repl-turn-boundary-select-prev))
    ;; Assert
    (should (equal (agent-repl-test-input--notice) "selection: no daemon connection"))))

(ert-deftest agent-repl-test-input-submit-carries-no-reply-target ()
  "A submit names no reply target: the daemon applies its own selection."
  (agent-repl-test-input--with-select nil
    ;; Arrange
    (setq agent-repl-test-input--selection-kind :response)
    (agent-repl-test-input--type "reply text")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not (plist-member (agent-repl-test-input--request)
                              :reference-response-feedid))))

(ert-deftest agent-repl-test-input-successful-submit-sends-no-clear ()
  "An accepted submit leaves ending the selection to the daemon."
  (agent-repl-test-input--with-select nil
    ;; Arrange
    (setq agent-repl-test-input--selection-kind :response)
    (agent-repl-test-input--type "reply")
    ;; Act (harness answers with a minted turn)
    (agent-repl--send :user-sent)
    ;; Assert
    (should-not agent-repl-test-input--select-requests)))

(ert-deftest agent-repl-test-input-escape-without-selection-delegates ()
  "Escape keeps its ordinary meaning when nothing is selected."
  (agent-repl-test-input--with-select nil
    ;; Arrange
    (setq agent-repl-test-input--selection-kind :none)
    (let ((defaulted 0))
      (cl-letf (((symbol-function 'agent-repl--input-escape-default)
                 (lambda () (cl-incf defaulted))))
        ;; Act
        (let ((last-command 'agent-repl-input-selection-escape))
          (agent-repl-input-selection-escape)))
      ;; Assert
      (should (= defaulted 1)))))

(ert-deftest agent-repl-test-input-escape-before-any-push-delegates ()
  "With no selection push yet, escape keeps its ordinary meaning."
  (agent-repl-test-input--with-select nil
    ;; Arrange
    (setq agent-repl-test-input--selection-kind nil)
    (let ((defaulted 0))
      (cl-letf (((symbol-function 'agent-repl--input-escape-default)
                 (lambda () (cl-incf defaulted))))
        ;; Act
        (agent-repl-input-selection-escape))
      ;; Assert
      (should (= defaulted 1)))))

(ert-deftest agent-repl-test-input-first-escape-warns ()
  "The first command-mode escape over a selection only WARNS."
  (agent-repl-test-input--with-select nil
    ;; Arrange
    (setq agent-repl-test-input--selection-kind :prompt)
    ;; Act -- the preceding command was a step, not another escape.
    (let ((last-command 'agent-repl-turn-boundary-select-prev))
      (agent-repl-input-selection-escape))
    ;; Assert
    (should (member "selection: press escape again to clear the selection"
                    agent-repl-test-input--messages))))

(ert-deftest agent-repl-test-input-first-escape-is-recorded-at-info ()
  "The armed first escape is a user's act: recorded at INFO, never WARN."
  (agent-repl-test-input--with-select nil
    ;; Arrange
    (setq agent-repl-test-input--selection-kind :prompt)
    (agent-repl-test-input--capturing-rungs
      ;; Act
      (let ((last-command 'agent-repl-turn-boundary-select-prev))
        (agent-repl-input-selection-escape))
      ;; Assert
      (should (cl-some (lambda (m) (string-prefix-p "elisp.input.selection-escape-armed" m))
                       agent-repl-test-input--info))
      (should-not agent-repl-test-input--warn))))

(ert-deftest agent-repl-test-input-first-escape-sends-nothing ()
  "The first command-mode escape over a selection clears nothing."
  (agent-repl-test-input--with-select nil
    ;; Arrange
    (setq agent-repl-test-input--selection-kind :response)
    ;; Act
    (let ((last-command 'agent-repl-turn-boundary-select-prev))
      (agent-repl-input-selection-escape))
    ;; Assert
    (should-not agent-repl-test-input--select-requests)))

(ert-deftest agent-repl-test-input-second-consecutive-escape-sends-clear ()
  "Two consecutive escapes over a selection send CLEAR."
  (agent-repl-test-input--with-select (agent-repl-test-input--select-outcome :none)
    ;; Arrange
    (setq agent-repl-test-input--selection-kind :prompt)
    ;; Act -- the preceding command was the escape itself.
    (let ((last-command 'agent-repl-input-selection-escape))
      (agent-repl-input-selection-escape))
    ;; Assert
    (should (equal (agent-repl-test-input--last-move) '(:arm :clear :value nil)))))

(ert-deftest agent-repl-test-input-refused-clear-flashes ()
  "A refused clear flashes the composer under the selection prefix."
  (agent-repl-test-input--with-select agent-repl-test-input--select-refused
    ;; Arrange
    (setq agent-repl-test-input--selection-kind :response)
    ;; Act
    (let ((last-command 'agent-repl-input-selection-escape))
      (agent-repl-input-selection-escape))
    ;; Assert
    (should (equal (agent-repl-test-input--notice) "selection: selection refused"))))

(ert-deftest agent-repl-test-input-non-consecutive-escape-rearms ()
  "A command-mode key between two escapes resets the consecutive count.
The second escape is treated as a FIRST again -- it warns, never clears."
  (agent-repl-test-input--with-select nil
    ;; Arrange
    (setq agent-repl-test-input--selection-kind :response)
    ;; Act -- an intervening command ran as `last-command'.
    (let ((last-command 'agent-repl-turn-boundary-select-next))
      (agent-repl-input-selection-escape))
    ;; Assert
    (should-not agent-repl-test-input--select-requests)))

;;;; ---- The shared history save and composer fill -----------------------

(ert-deftest agent-repl-test-input-save-to-history-pushes-resets-and-saves ()
  "The shared save pushes the composer's text, resets browsing, and persists."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "draft")
    (let (calls)
      (cl-letf (((symbol-function 'agent-repl--history-push)
                 (lambda (&optional _text) (push (list :push (buffer-string)) calls)))
                ((symbol-function 'agent-repl--history-reset) (lambda () (push :reset calls)))
                ((symbol-function 'agent-repl--history-save) (lambda (ws) (push (list :save ws) calls))))
        ;; Act
        (with-current-buffer agent-repl-test-input--buffer
          (agent-repl--input-save-to-history "ws-one")))
      ;; Assert
      (should (equal (nreverse calls) '((:push "draft") :reset (:save "ws-one")))))))

(ert-deftest agent-repl-test-input-discard-saves-through-the-shared-save ()
  "The discard saves the composer through the one shared save."
  (agent-repl-test-input--with
    ;; Arrange
    (let (saved)
      (cl-letf (((symbol-function 'agent-repl--input-save-to-history)
                 (lambda (ws &optional discard) (push (list ws discard) saved))))
        ;; Act
        (with-current-buffer agent-repl-test-input--buffer
          (agent-repl-discard-input)))
      ;; Assert: saved once, as a discard.
      (should (equal saved '(("ws-one" t)))))))

(defun agent-repl-test-input--said (&rest blocks)
  "A decoded UserSaid holding BLOCKS."
  (list :content (list :blocks blocks)))

(defun agent-repl-test-input--text-block (text)
  "A decoded text block saying TEXT."
  (list :arm :text :value (list :text text)))

(defun agent-repl-test-input--path-image (path)
  "A decoded image block at host PATH."
  (list :arm :image :value (list :location (list :arm :path :value (list :path path))
                                 :media-type "image/png")))

(defun agent-repl-test-input--url-image (url)
  "A decoded image block by URL."
  (list :arm :image :value (list :location (list :arm :url :value (list :url url))
                                 :media-type "image/png")))

(ert-deftest agent-repl-test-input-said-parts-joins-adjacent-text-blocks ()
  "Two adjacent text blocks are one run of words, joined by a newline."
  (should (equal (agent-repl--input-said-parts
                  (agent-repl-test-input--said (agent-repl-test-input--text-block "one")
                                               (agent-repl-test-input--text-block "two")))
                 '(:parts ("one\ntwo") :dropped 0))))

(ert-deftest agent-repl-test-input-said-parts-drops-a-reply-quote ()
  "The daemon's quote of a replied-to bubble is not put back; it is counted dropped."
  (should (equal (agent-repl--input-said-parts
                  '(:content (:blocks ((:arm :quote :value (:text "> hi" :quoted-row "r1"))
                                       (:arm :text :value (:text "and this"))))))
                 '(:parts ("and this") :dropped 1))))

(ert-deftest agent-repl-test-input-said-parts-keeps-images-between-the-words ()
  "A path image is a part in its place, splitting the words around it."
  (should (equal (agent-repl--input-said-parts
                  (agent-repl-test-input--said (agent-repl-test-input--text-block "one")
                                               (agent-repl-test-input--path-image "/a.png")
                                               (agent-repl-test-input--text-block "two")))
                 '(:parts ("one" (:path "/a.png" :media-type "image/png") "two") :dropped 0))))

(ert-deftest agent-repl-test-input-said-parts-counts-url-images-dropped ()
  "An image by URL cannot go in the composer: it is counted as dropped."
  (should (equal (agent-repl--input-said-parts
                  (agent-repl-test-input--said (agent-repl-test-input--url-image "https://x/i.png")))
                 '(:parts nil :dropped 1))))

(ert-deftest agent-repl-test-input-said-parts-counts-unsupported-dropped ()
  "A block the schema does not model is counted as dropped."
  (should (equal (plist-get (agent-repl--input-said-parts
                             (agent-repl-test-input--said '(:arm :unsupported :value (:kind "x"))))
                            :dropped)
                 1)))

(ert-deftest agent-repl-test-input-a-said-round-trips-through-the-composer ()
  "What the composer sends, refilled into it, is what it held: one shape both ways."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--compose "one " '("/tmp/a.png") " two")
    (let ((held (with-current-buffer agent-repl-test-input--buffer (agent-repl--input-parts))))
      ;; Act
      (agent-repl--input-fill-said "ws-one" agent-repl-test-input--buffer
                                   (agent-repl--input-said held)
                                   (plist-get (agent-repl--input-said-parts
                                               (agent-repl--input-said held))
                                              :parts))
      ;; Assert
      (should (equal (with-current-buffer agent-repl-test-input--buffer (agent-repl--input-parts))
                     held)))))

;;;; ---- Rollback --------------------------------------------------------

(defvar agent-repl-test-input--plan-answer nil
  "What the stubbed PlanRollback answers: (:response R), (:failure DETAIL).")

(defvar agent-repl-test-input--roll-back-answer nil
  "What the stubbed RollBack answers: (:response R) or (:failure DETAIL).")

(defvar agent-repl-test-input--rollback-calls nil
  "Every rollback rpc the stubs received, newest first: (VERB REQUEST).")

(defvar agent-repl-test-input--list-answer nil
  "What the stubbed ListRollbackPrompts answers: (:response R) or (:failure DETAIL).")

(defvar agent-repl-test-input--asked nil
  "The y/n question the stubbed `y-or-n-p' was asked.")

(defvar agent-repl-test-input--warned nil
  "Messages the stubbed `agent-repl--warn' received, newest first.")

(defmacro agent-repl-test-input--with-rollback (plan confirm roll-back &rest body)
  "Run BODY in a composer whose PlanRollback answers PLAN.
CONFIRM is what the y/n question answers; ROLL-BACK is RollBack's answer."
  (declare (indent 3))
  `(agent-repl-test-input--with
     (let ((agent-repl-test-input--plan-answer ,plan)
           (agent-repl-test-input--roll-back-answer ,roll-back)
           (agent-repl-test-input--rollback-calls nil)
           (agent-repl-test-input--asked nil)
           (agent-repl-test-input--warned nil)
           (confirm ,confirm))
       (cl-letf (((symbol-function 'agent-repl-rpc-plan-rollback-sync)
                  (lambda (_conn request &optional _timeout)
                    (push (list :plan request) agent-repl-test-input--rollback-calls)
                    (pcase (car agent-repl-test-input--plan-answer)
                      (:response (cadr agent-repl-test-input--plan-answer))
                      (:failure (signal 'agent-repl-connect-error
                                        (cadr agent-repl-test-input--plan-answer))))))
                 ((symbol-function 'agent-repl-rpc-list-rollback-prompts-sync)
                  (lambda (_conn request &optional _timeout)
                    (push (list :list request) agent-repl-test-input--rollback-calls)
                    (pcase (car agent-repl-test-input--list-answer)
                      (:response (cadr agent-repl-test-input--list-answer))
                      (:failure (signal 'agent-repl-connect-error
                                        (cadr agent-repl-test-input--list-answer))))))
                 ((symbol-function 'agent-repl-rpc-roll-back)
                  (lambda (_conn request &rest keys)
                    (push (list :roll-back request) agent-repl-test-input--rollback-calls)
                    (pcase (car agent-repl-test-input--roll-back-answer)
                      (:response (funcall (plist-get keys :on-response)
                                          (cadr agent-repl-test-input--roll-back-answer)))
                      (:failure (funcall (plist-get keys :on-failure)
                                         (cadr agent-repl-test-input--roll-back-answer))))))
                 ((symbol-function 'y-or-n-p)
                  (lambda (prompt) (setq agent-repl-test-input--asked prompt) confirm))
                 ((symbol-function 'agent-repl--emit-warn)
                  (agent-repl-test--record-into agent-repl-test-input--warned)))
         ,@body))))

(defun agent-repl-test-input--plan (&rest overrides)
  "A decoded plan, with OVERRIDES (a plist) replacing its fields."
  (let ((plan (list :token '(:value "tok-1")
                    :target '(:chosen :latest :excerpt "fix the bug" :prompts-dropped 1)
                    :files '(:arm :kept :value nil)
                    :interrupt nil
                    :drop-queued nil)))
    (while overrides
      (setq plan (plist-put plan (pop overrides) (pop overrides))))
    plan))

(defun agent-repl-test-input--plan-answer (plan)
  "A PlanRollback success answering PLAN."
  (list :response (list :arm :success :value (list :outcome (list :arm :plan :value plan)))))

(defun agent-repl-test-input--done (said &optional files)
  "A RollBack success handing back SAID, FILES restored when non-nil."
  (list :response (list :arm :success
                        :value (list :prompt said
                                     :files-restored (and files (list :files files))))))

(defun agent-repl-test-input--refusal (arm &optional value)
  "A refusal answer of ARM carrying VALUE."
  (list :response (list :arm :error :value (list :cause (list :arm arm :value value)))))

(defun agent-repl-test-input--roll-back-sent ()
  "The RollBack request sent, or nil."
  (cadr (assq :roll-back agent-repl-test-input--rollback-calls)))

(defun agent-repl-test-input--face-of (text sub)
  "The face TEXT wears where SUB begins in it."
  (let ((at (string-search sub text)))
    (and at (get-text-property at 'face text))))

(ert-deftest agent-repl-test-input-rollback-keep-files-is-a-command ()
  "The `C-c C-RET' target is a real interactive command."
  (should (commandp #'agent-repl-rollback-keep-files)))

(ert-deftest agent-repl-test-input-rollback-restore-files-is-a-command ()
  "The `C-c M-RET' target is a real interactive command."
  (should (commandp #'agent-repl-rollback-restore-files)))

(ert-deftest agent-repl-test-input-c-c-c-return-rolls-back-keeping-files ()
  "`C-c C-RET' in the composer rolls back keeping files."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "C-c C-<return>"))
              #'agent-repl-rollback-keep-files)))

(ert-deftest agent-repl-test-input-c-c-m-return-rolls-back-restoring-files ()
  "`C-c M-RET' in the composer rolls back restoring files."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "C-c M-<return>"))
              #'agent-repl-rollback-restore-files)))

(ert-deftest agent-repl-test-input-rollback-leaves-c-c-c-k-alone ()
  "`C-c C-k' still only interrupts."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "C-c C-k"))
              #'agent-repl-interrupt-turn)))

(ert-deftest agent-repl-test-input-rollback-keep-plans-keep-files ()
  "`C-c C-RET' asks for a plan that keeps files."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) nil nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal (plist-get (cadr (assq :plan agent-repl-test-input--rollback-calls)) :files)
                   '(:arm :keep-files :value nil)))))

(ert-deftest agent-repl-test-input-rollback-restore-plans-restore-files ()
  "`C-c M-RET' asks for a plan that restores files."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) nil nil
    ;; Act
    (agent-repl-rollback-restore-files)
    ;; Assert
    (should (equal (plist-get (cadr (assq :plan agent-repl-test-input--rollback-calls)) :files)
                   '(:arm :restore-files :value nil)))))

(ert-deftest agent-repl-test-input-rollback-nothing-flashes ()
  "Nothing to roll back says so and asks nothing."
  (agent-repl-test-input--with-rollback
      '(:response (:arm :success :value (:outcome (:arm :nothing-to-roll-back :value nil))))
      t nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal (list (agent-repl-test-input--notice) agent-repl-test-input--asked)
                   '("rollback: no prompt to roll back to" nil)))))

(ert-deftest agent-repl-test-input-rollback-confirm-latest-opens-on-the-files-sentence ()
  "With nothing selected the question opens on the files sentence, naming no prompt."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) nil nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal agent-repl-test-input--asked
                   "Files are not restored (C-c M-RET restores them). Roll back? "))))

(ert-deftest agent-repl-test-input-rollback-confirm-selected-opens-on-the-files-sentence ()
  "With a prompt selected the question opens on the files sentence, naming no prompt."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer
       (agent-repl-test-input--plan
        :target '(:chosen :selected :excerpt "add tests" :prompts-dropped 3)))
      nil nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal agent-repl-test-input--asked
                   "Files are not restored (C-c M-RET restores them). Roll back? "))))

(ert-deftest agent-repl-test-input-rollback-confirm-keep-arm-is-the-files-sentence-alone ()
  "Keeping files, the question opens on its files sentence and ends on \"Roll back? \", with no excerpt."
  (let ((asked (agent-repl--input-rollback-confirmation
                (agent-repl-test-input--plan
                 :target '(:chosen :selected :excerpt "add tests" :prompts-dropped 3)))))
    (should (string-prefix-p "Files are not restored (C-c M-RET restores them)." asked))
    (should-not (string-search "add tests" asked))
    (should-not (string-search "Roll back to before" asked))
    (should (string-suffix-p "Roll back? " asked))))

(ert-deftest agent-repl-test-input-rollback-confirm-restore-arm-is-the-files-sentence-alone ()
  "Restoring files, the question opens on its files sentence and ends on \"Roll back? \", with no excerpt."
  (let ((asked (agent-repl--input-rollback-confirmation
                (agent-repl-test-input--plan
                 :target '(:chosen :named :excerpt "add tests" :prompts-dropped 3)
                 :files '(:arm :restored :value (:cancel-detached nil))))))
    (should (string-prefix-p "Files the agent's edit tools changed are restored; shell changes and git commits are not (C-c C-RET leaves files alone)."
                             asked))
    (should-not (string-search "add tests" asked))
    (should-not (string-search "Roll back to before" asked))
    (should (string-suffix-p "Roll back? " asked))))

(ert-deftest agent-repl-test-input-rollback-confirm-side-effect-follows-the-files-sentence ()
  "A side effect comes after the files sentence and before \"Roll back? \"."
  (should (equal (substring-no-properties
                  (agent-repl--input-rollback-confirmation
                   (agent-repl-test-input--plan :interrupt t)))
                 "Files are not restored (C-c M-RET restores them). The running turn will be interrupted. Roll back? ")))

(ert-deftest agent-repl-test-input-rollback-extras-empty-without-side-effects ()
  "A plan that destroys nothing more, and no resend, adds nothing."
  (should (equal (agent-repl--input-rollback-extras (agent-repl-test-input--plan) nil) "")))

(ert-deftest agent-repl-test-input-rollback-extras-lists-side-effects-then-resend ()
  "Side effects come in order, each led by a space, the resend note last."
  (should (equal (substring-no-properties
                  (agent-repl--input-rollback-extras
                   (agent-repl-test-input--plan :interrupt t :drop-queued '(:prompts 2))
                   (agent-repl-test-input--resend-of "x")))
                 " The running turn will be interrupted. 2 queued prompts will be dropped. The composer's words are sent in its place.")))

(ert-deftest agent-repl-test-input-rollback-extras-side-effects-in-red-resend-not ()
  "The side effects wear the `error' face and the resend note does not."
  (let ((extras (agent-repl--input-rollback-extras
                 (agent-repl-test-input--plan :interrupt t)
                 (agent-repl-test-input--resend-of "x"))))
    (should (eq (agent-repl-test-input--face-of extras "The running turn") 'error))
    (should-not (agent-repl-test-input--face-of extras "The composer's words"))))

(ert-deftest agent-repl-test-input-rollback-confirm-keep-names-the-other-key ()
  "Keeping files says so and names the key that restores them."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) nil nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (string-search "Files are not restored (C-c M-RET restores them)."
                           agent-repl-test-input--asked))))

(ert-deftest agent-repl-test-input-rollback-confirm-restore-names-the-other-key ()
  "Restoring files states its limits and names the key that leaves them."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer
       (agent-repl-test-input--plan :files '(:arm :restored :value (:cancel-detached nil))))
      nil nil
    ;; Act
    (agent-repl-rollback-restore-files)
    ;; Assert
    (should (string-search "Files the agent's edit tools changed are restored; shell changes and git commits are not (C-c C-RET leaves files alone)."
                           agent-repl-test-input--asked))))

(ert-deftest agent-repl-test-input-rollback-confirm-interrupt-in-red ()
  "An interrupt is stated, in the `error' face."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan :interrupt t)) nil nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (eq (agent-repl-test-input--face-of
                 agent-repl-test-input--asked "The running turn will be interrupted.")
                'error))))

(ert-deftest agent-repl-test-input-rollback-confirm-drop-queued-in-red ()
  "Queued prompts dropped are counted, in the `error' face."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan :drop-queued '(:prompts 2)))
      nil nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (eq (agent-repl-test-input--face-of
                 agent-repl-test-input--asked "2 queued prompts will be dropped.")
                'error))))

(ert-deftest agent-repl-test-input-rollback-confirm-cancel-detached-in-red ()
  "Detached work stopped by a restore is counted, in the `error' face."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer
       (agent-repl-test-input--plan :files '(:arm :restored :value (:cancel-detached (:items 1)))))
      nil nil
    ;; Act
    (agent-repl-rollback-restore-files)
    ;; Assert
    (should (eq (agent-repl-test-input--face-of
                 agent-repl-test-input--asked
                 "1 background agent or shell started since then will be stopped.")
                'error))))

(ert-deftest agent-repl-test-input-rollback-confirm-files-sentence-not-red ()
  "The files sentence is not a side effect and wears no red."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan :interrupt t)) nil nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should-not (agent-repl-test-input--face-of agent-repl-test-input--asked "Files are not"))))

(ert-deftest agent-repl-test-input-rollback-confirm-without-side-effects-has-no-red ()
  "A plan with no side effects lists none."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) nil nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should-not (text-property-any 0 (length agent-repl-test-input--asked)
                                   'face 'error agent-repl-test-input--asked))))

(ert-deftest agent-repl-test-input-rollback-declined-sends-nothing ()
  "A no sends no RollBack."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) nil nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should-not (agent-repl-test-input--roll-back-sent))))

(ert-deftest agent-repl-test-input-rollback-declined-says-cancelled ()
  "A no says the rollback was cancelled."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) nil nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (member "rollback: cancelled" agent-repl-test-input--messages))))

(ert-deftest agent-repl-test-input-rollback-confirmed-echoes-the-token ()
  "A yes sends RollBack with the plan's token, verbatim."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--done (agent-repl-test-input--said))
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal (agent-repl-test-input--roll-back-sent)
                   (list :workspace agent-repl-test-input--ref :token '(:value "tok-1"))))))

(ert-deftest agent-repl-test-input-rollback-done-saves-the-draft-to-history ()
  "The composer's contents are saved to its history before the refill."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--done
       (agent-repl-test-input--said (agent-repl-test-input--text-block "old prompt")))
    ;; Arrange -- the harness stubs the history ring itself, so the shared
    ;; save is observed with what the composer held when it ran.
    (agent-repl-test-input--type "my draft")
    (let (saved)
      (cl-letf (((symbol-function 'agent-repl--input-save-to-history)
                 (lambda (ws) (push (list ws (buffer-string)) saved))))
        ;; Act
        (agent-repl-rollback-keep-files))
      ;; Assert
      (should (equal saved '(("ws-one" "my draft")))))))

(ert-deftest agent-repl-test-input-rollback-done-refills-the-composer ()
  "The composer holds the rolled-back prompt's words."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--done
       (agent-repl-test-input--said (agent-repl-test-input--text-block "line one")
                                    (agent-repl-test-input--text-block "line two")))
    ;; Arrange
    (agent-repl-test-input--type "my draft")
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) "line one\nline two"))))

(ert-deftest agent-repl-test-input-rollback-done-puts-path-images-in-their-place ()
  "The rolled-back prompt's path images return to the composer among its words."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--done
       (agent-repl-test-input--said (agent-repl-test-input--text-block "see")
                                    (agent-repl-test-input--path-image "/tmp/a.png")
                                    (agent-repl-test-input--text-block "this")))
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal (with-current-buffer agent-repl-test-input--buffer (agent-repl--input-parts))
                   '("see" (:path "/tmp/a.png" :media-type "image/png") "this")))))

(ert-deftest agent-repl-test-input-rollback-done-says-done ()
  "A rollback that restored no files says it is done."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--done (agent-repl-test-input--said))
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (member "rollback: done" agent-repl-test-input--messages))))

(ert-deftest agent-repl-test-input-rollback-done-counts-files-restored ()
  "A restore says how many files it changed back."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer
       (agent-repl-test-input--plan :files '(:arm :restored :value (:cancel-detached nil))))
      t (agent-repl-test-input--done (agent-repl-test-input--said) 3)
    ;; Act
    (agent-repl-rollback-restore-files)
    ;; Assert
    (should (member "rollback: done, 3 files restored" agent-repl-test-input--messages))))

(ert-deftest agent-repl-test-input-rollback-done-drops-a-url-image-with-a-flash ()
  "An image by URL cannot be attached: the composer says it was dropped."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--done
       (agent-repl-test-input--said (agent-repl-test-input--url-image "https://x/i.png")))
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal (agent-repl-test-input--notice)
                   "rollback: 1 image could not be attached and was dropped"))))

(ert-deftest agent-repl-test-input-rollback-done-logs-a-dropped-url-image ()
  "A dropped URL image is logged at WARN."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--done
       (agent-repl-test-input--said (agent-repl-test-input--url-image "https://x/i.png")))
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "rollback-attachments-dropped.*count=1" m))
                     agent-repl-test-input--warned))))

(defconst agent-repl-test-input--rollback-refusal-flashes
  '((:unknown-workspace nil "rollback: the daemon does not know this workspace")
    (:workspace-ref-mismatch (:registry-dir "/w")
     "rollback: the daemon holds this workspace under another directory")
    (:transferring-away (:address "127.0.0.1:9")
     "rollback: the workspace is moving to another daemon; press the key again")
    (:not-yet-adopted nil "rollback: the daemon is still taking this workspace over; press the key again")
    (:plan-stale nil "rollback: the conversation changed; press the key again")
    (:no-session nil "rollback: there is no running session to roll back")
    (:prompt-not-recorded nil "rollback: the conversation holds no record of that prompt")
    (:first-prompt nil "rollback: the first prompt can't be rolled back; /clear starts over")
    (:unseen-prompt nil "rollback: a later prompt the feed never showed would be dropped")
    (:files-not-restorable (:vendor-message "no checkpoint")
     "rollback: files can't be restored to that prompt: no checkpoint"))
  "Each RollBack refusal arm, its payload, and the flash it must draw.")

(ert-deftest agent-repl-test-input-rollback-each-roll-back-refusal-flashes-its-arm ()
  "Every RollBack refusal flashes the composer with its arm in plain words."
  (dolist (case agent-repl-test-input--rollback-refusal-flashes)
    (agent-repl-test-input--with-rollback
        (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
        (agent-repl-test-input--refusal (nth 0 case) (nth 1 case))
      ;; Act
      (agent-repl-rollback-keep-files)
      ;; Assert
      (should (equal (agent-repl-test-input--notice) (nth 2 case))))))

(ert-deftest agent-repl-test-input-rollback-roll-back-refusal-is-logged ()
  "A RollBack refusal is logged at WARN with its cause."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--refusal :plan-stale)
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "rollback-refused.*verb=roll-back.*plan-stale" m))
                     agent-repl-test-input--warned))))

(ert-deftest agent-repl-test-input-rollback-refused-leaves-the-composer ()
  "A refused rollback leaves the composer as it was."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--refusal :first-prompt)
    ;; Arrange
    (agent-repl-test-input--type "my draft")
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) "my draft"))))

(ert-deftest agent-repl-test-input-rollback-plan-refusal-flashes ()
  "A PlanRollback refusal flashes its arm in plain words."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--refusal :not-yet-adopted) t nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal (agent-repl-test-input--notice)
                   "rollback: the daemon is still taking this workspace over; press the key again"))))

(ert-deftest agent-repl-test-input-rollback-plan-refusal-asks-nothing ()
  "A refused plan asks no question."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--refusal :unknown-workspace) t nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should-not agent-repl-test-input--asked)))

(ert-deftest agent-repl-test-input-rollback-plan-transport-failure-flashes ()
  "A plan the daemon never answered flashes the composer."
  (agent-repl-test-input--with-rollback
      '(:failure (:kind :transport :message "down")) t nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal (agent-repl-test-input--notice) "rollback: the daemon did not answer"))))

(ert-deftest agent-repl-test-input-rollback-plan-transport-failure-is-logged ()
  "A plan the daemon never answered is logged at WARN with the detail."
  (agent-repl-test-input--with-rollback
      '(:failure (:kind :transport :message "down")) t nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "rollback-failure.*verb=plan.*down" m))
                     agent-repl-test-input--warned))))

(ert-deftest agent-repl-test-input-rollback-roll-back-transport-failure-flashes ()
  "A RollBack the daemon never answered flashes the composer."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      '(:failure (:kind :transport :message "down"))
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal (agent-repl-test-input--notice) "rollback: the daemon did not answer"))))

(ert-deftest agent-repl-test-input-rollback-without-a-ref-asks-nothing-of-the-daemon ()
  "A workspace not registered yet plans nothing, and says so."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t nil
    ;; Arrange
    (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (_ws) nil)))
      ;; Act
      (agent-repl-rollback-keep-files))
    ;; Assert
    (should (equal (list (agent-repl-test-input--notice) agent-repl-test-input--rollback-calls)
                   '("rollback: workspace not ready" nil)))))

(ert-deftest agent-repl-test-input-rollback-without-a-connection-says-so ()
  "No daemon connection plans nothing, and says so."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t nil
    ;; Arrange
    (cl-letf (((symbol-function 'agent-repl-host-conn) (lambda (_ws) nil))
              ((symbol-function 'agent-repl-link-primary) (lambda () nil)))
      ;; Act
      (agent-repl-rollback-keep-files))
    ;; Assert
    (should (equal (agent-repl-test-input--notice) "rollback: no daemon connection"))))

(ert-deftest agent-repl-test-input-rollback-unknown-plan-arm-is-an-error ()
  "A PlanRollback answer arm the composer does not know is logged at ERROR."
  (agent-repl-test-input--with-rollback
      '(:response (:arm :accepted :value nil)) t nil
    ;; Arrange
    (let ((errors nil))
      (cl-letf (((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into errors)))
        ;; Act
        (agent-repl-rollback-keep-files))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "rollback-unknown-arm.*verb=plan" m))
                       errors)))))

;;;; ---- The stop key's second press: the rollback offer -----------------

(defun agent-repl-test-input--entry (row text &optional sent-at-ms tokens fill)
  "A decoded RollbackPromptEntry for ROW."
  (list :prompt (list :value row) :text text
        :sent-at-ms sent-at-ms :context-tokens tokens :window-fill fill))

(defun agent-repl-test-input--listed (&rest entries)
  "A ListRollbackPrompts success answering ENTRIES."
  (list :response (list :arm :success :value (list :prompts entries))))

(defmacro agent-repl-test-input--picking (line &rest body)
  "Run BODY with `completing-read' answering the candidate starting with LINE.
The candidates offered are kept in `agent-repl-test-input--offered'."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'completing-read)
              (lambda (_prompt table &rest _)
                (setq agent-repl-test-input--offered (all-completions "" table))
                (cl-find-if (lambda (c) (string-prefix-p ,line c))
                            agent-repl-test-input--offered))))
     ,@body))

(defvar agent-repl-test-input--offered nil
  "The candidates the stubbed `completing-read' was offered.")

(ert-deftest agent-repl-test-input-rollback-offer-immediate-rolls-back-at-once ()
  "An immediate offer sends RollBack with its token and asks nothing."
  (agent-repl-test-input--with-rollback nil nil
      (agent-repl-test-input--done (agent-repl-test-input--said))
    ;; Act
    (agent-repl--input-rollback-offer "ws-one" '(:arm :immediate :value (:token (:value "tok-9"))))
    ;; Assert
    (should (equal (agent-repl-test-input--roll-back-sent)
                   (list :workspace agent-repl-test-input--ref :token '(:value "tok-9"))))
    (should-not agent-repl-test-input--asked)
    (should-not (assq :plan agent-repl-test-input--rollback-calls))))

(ert-deftest agent-repl-test-input-rollback-offer-immediate-refills-the-composer ()
  "The immediately rolled-back prompt lands in the composer."
  (agent-repl-test-input--with-rollback nil nil
      (agent-repl-test-input--done
       (agent-repl-test-input--said (agent-repl-test-input--text-block "fix it")))
    ;; Act
    (agent-repl--input-rollback-offer "ws-one" '(:arm :immediate :value (:token (:value "tok-9"))))
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) "fix it"))))

(ert-deftest agent-repl-test-input-rollback-offer-immediate-stale-flashes ()
  "A token the daemon finds stale flashes its refusal."
  (agent-repl-test-input--with-rollback nil nil
      (agent-repl-test-input--refusal :plan-stale)
    ;; Act
    (agent-repl--input-rollback-offer "ws-one" '(:arm :immediate :value (:token (:value "tok-9"))))
    ;; Assert
    (should (equal (agent-repl-test-input--notice)
                   "rollback: the conversation changed; press the key again"))))

(ert-deftest agent-repl-test-input-rollback-offer-immediate-without-a-ref-sends-nothing ()
  "A workspace not registered yet rolls nothing back, and says so."
  (agent-repl-test-input--with-rollback nil nil nil
    ;; Arrange
    (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (_ws) nil)))
      ;; Act
      (agent-repl--input-rollback-offer "ws-one" '(:arm :immediate :value (:token (:value "t")))))
    ;; Assert
    (should (equal (list (agent-repl-test-input--notice) agent-repl-test-input--rollback-calls)
                   '("rollback: workspace not ready" nil)))))

(ert-deftest agent-repl-test-input-rollback-offer-unknown-arm-is-an-error ()
  "An offer arm the composer does not know is logged at ERROR."
  (agent-repl-test-input--with-rollback nil nil nil
    (let ((errors nil))
      (cl-letf (((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into errors)))
        ;; Act
        (agent-repl--input-rollback-offer "ws-one" '(:arm :later :value nil)))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "rollback-unknown-offer.*:later" m)) errors))
      (should-not agent-repl-test-input--rollback-calls))))

(ert-deftest agent-repl-test-input-rollback-offer-choose-plans-the-pick-by-name ()
  "Choosing lists the prompts, and the pick is planned by naming its row."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer
       (agent-repl-test-input--plan :target '(:chosen :named :excerpt "older" :prompts-dropped 2)))
      t (agent-repl-test-input--done (agent-repl-test-input--said))
    (let ((agent-repl-test-input--list-answer
           (agent-repl-test-input--listed (agent-repl-test-input--entry "p2" "newer")
                                          (agent-repl-test-input--entry "p1" "older"))))
      (agent-repl-test-input--picking " 2"
        ;; Act
        (agent-repl--input-rollback-offer "ws-one" '(:arm :choose :value nil))))
    ;; Assert
    (should (equal (plist-get (cadr (assq :plan agent-repl-test-input--rollback-calls)) :prompt)
                   '(:value "p1")))
    (should (string-prefix-p "Files are not restored (C-c M-RET restores them)."
                             agent-repl-test-input--asked))
    (should (agent-repl-test-input--roll-back-sent))))

;; A QUIT IN THE PICKER IS THE READER CANCELLING (2026-11-16: escape in the
;; picker surfaced as "error in process sentinel: quit").
(ert-deftest agent-repl-test-input-rollback-offer-a-quit-in-the-picker-cancels-the-rollback ()
  "A quit while picking is said, with its record as the detail, plans nothing, and is never raised."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer
       (agent-repl-test-input--plan :target '(:chosen :named :excerpt "older" :prompts-dropped 2)))
      t (agent-repl-test-input--done (agent-repl-test-input--said))
    (let ((agent-repl-test-input--list-answer
           (agent-repl-test-input--listed (agent-repl-test-input--entry "p1" "older")))
          (said nil))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (signal 'quit nil)))
                ((symbol-function 'agent-repl--user-message)
                 (lambda (ws fmt args &rest keys) (push (list ws (apply #'format fmt args) (plist-get keys :detail)) said))))
        ;; Act
        (agent-repl--input-rollback-offer "ws-one" '(:arm :choose :value nil)))
      ;; Assert
      (should (equal said '(("ws-one" "rollback cancelled" "elisp.input.rollback-dismissed ws=ws-one arm=:choose"))))
      (should-not (assq :plan agent-repl-test-input--rollback-calls)))))

(ert-deftest agent-repl-test-input-rollback-choose-offers-newest-first ()
  "The picker lists the prompts in the daemon's order, newest at the top."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) nil nil
    (let ((agent-repl-test-input--list-answer
           (agent-repl-test-input--listed (agent-repl-test-input--entry "p2" "newer")
                                          (agent-repl-test-input--entry "p1" "older"))))
      (agent-repl-test-input--picking " 1"
        ;; Act
        (agent-repl--input-rollback-choose "ws-one")))
    ;; Assert
    (should (equal (mapcar (lambda (c) (car (last (split-string c "  +"))))
                           agent-repl-test-input--offered)
                   '("newer" "older")))))

(ert-deftest agent-repl-test-input-rollback-choose-with-nothing-listed-flashes ()
  "An empty list reads nothing and says there is no prompt."
  (agent-repl-test-input--with-rollback nil nil nil
    (let ((agent-repl-test-input--list-answer (agent-repl-test-input--listed))
          (read nil))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (setq read t) nil)))
        ;; Act
        (agent-repl--input-rollback-choose "ws-one"))
      ;; Assert
      (should-not read)
      (should (equal (agent-repl-test-input--notice) "rollback: no prompt to roll back to")))))

(ert-deftest agent-repl-test-input-rollback-choose-refusal-flashes-and-warns ()
  "A ListRollbackPrompts refusal flashes and is logged at WARN."
  (agent-repl-test-input--with-rollback nil nil nil
    (let ((agent-repl-test-input--list-answer
           (agent-repl-test-input--refusal :unknown-workspace)))
      ;; Act
      (agent-repl--input-rollback-choose "ws-one"))
    ;; Assert
    (should (equal (agent-repl-test-input--notice)
                   "rollback: the daemon does not know this workspace"))
    (should (cl-some (lambda (m) (string-match-p "rollback-refused.*verb=list" m))
                     agent-repl-test-input--warned))))

(ert-deftest agent-repl-test-input-rollback-choose-transport-failure-flashes ()
  "A ListRollbackPrompts the daemon never answers flashes and warns."
  (agent-repl-test-input--with-rollback nil nil nil
    (let ((agent-repl-test-input--list-answer '(:failure (:kind :transport :message "down"))))
      ;; Act
      (agent-repl--input-rollback-choose "ws-one"))
    ;; Assert
    (should (equal (agent-repl-test-input--notice) "rollback: the daemon did not answer"))
    (should (cl-some (lambda (m) (string-match-p "rollback-failure.*verb=list" m))
                     agent-repl-test-input--warned))))

(ert-deftest agent-repl-test-input-rollback-choose-unknown-arm-is-an-error ()
  "A ListRollbackPrompts answer arm the composer does not know is logged at ERROR."
  (agent-repl-test-input--with-rollback nil nil nil
    (let ((agent-repl-test-input--list-answer '(:response (:arm :accepted :value nil)))
          (errors nil))
      (cl-letf (((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into errors)))
        ;; Act
        (agent-repl--input-rollback-choose "ws-one"))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "rollback-unknown-arm.*verb=list" m)) errors)))))

(ert-deftest agent-repl-test-input-rollback-prompt-not-reachable-reads-plainly ()
  "A named prompt no longer reachable is said in plain words."
  (should (equal (agent-repl--input-rollback-refusal-text
                  '(:arm :prompt-not-reachable :value (:prompt (:value "p1"))))
                 "rollback: that prompt can no longer be rolled back to; press the key again")))

(defvar ivy-format-functions-alist nil
  "Stands in for ivy's own definition, which these batch tests never load.")

(ert-deftest agent-repl-test-input-rollback-tokens-text ()
  "The context column is short, and a missing figure is a dash."
  (dolist (case '((nil "-") (0 "0") (999 "999") (1000 "1k") (42400 "42k")
                  (999400 "999k") (1250000 "1.2M")))
    (should (equal (agent-repl--input-rollback-tokens-text (car case)) (cadr case)))))

(ert-deftest agent-repl-test-input-rollback-candidate-columns ()
  "A picker line is index, time since sent, context and text."
  (let ((now 1000.0))
    (should (equal (agent-repl--input-rollback-candidate
                    3 (agent-repl-test-input--entry "p" "fix it" (* 1000 (- 1000 600)) 42000) now)
                   " 3  10m ago          42k  fix it"))))

(ert-deftest agent-repl-test-input-rollback-candidate-without-figures-shows-dashes ()
  "A prompt with no send time and no context figure shows dashes."
  (should (equal (agent-repl--input-rollback-candidate
                  1 (agent-repl-test-input--entry "p" "adopted") 1000.0)
                 " 1  -                  -  adopted")))

(ert-deftest agent-repl-test-input-rollback-candidate-keeps-the-whole-text ()
  "A long prompt is never cut: every word of it is on the line."
  (let ((text (string-join (make-list 40 "every word counts") " ")))
    (should (string-suffix-p
             text (agent-repl--input-rollback-candidate
                   1 (agent-repl-test-input--entry "p" text) 1000.0)))))

(ert-deftest agent-repl-test-input-rollback-candidate-folds-the-text-onto-one-line ()
  "A multi-line prompt's whitespace folds to single spaces on its one line."
  (should (equal (agent-repl--input-rollback-candidate
                  1 (agent-repl-test-input--entry "p" "fix it\n\n  then  test") 1000.0)
                 " 1  -                  -  fix it then test")))

(ert-deftest agent-repl-test-input-rollback-candidate-colors-only-the-tokens ()
  "A prompt with a context figure wears its fill's pressure color on the figure alone."
  (let* ((line (agent-repl--input-rollback-candidate
                1 (agent-repl-test-input--entry "p" "fix it" nil 950000 0.95) 1000.0))
         (tokens (string-match "950k" line)))
    (should (equal (get-text-property tokens 'face line)
                   (list :foreground (agent-repl--input-window-fill-color 0.95))))
    (should-not (get-text-property (string-match "fix it" line) 'face line))))

(ert-deftest agent-repl-test-input-rollback-candidate-dims-the-index-and-time ()
  "The index and the time since sent are dimmed metadata."
  (let ((line (agent-repl--input-rollback-candidate
               7 (agent-repl-test-input--entry "p" "x" (* 1000 (- 1000 600)) 42000 0.1) 1000.0)))
    (should (eq (get-text-property (string-match "7" line) 'face line) 'shadow))
    (should (eq (get-text-property (string-match "10m ago" line) 'face line) 'shadow))))

(ert-deftest agent-repl-test-input-rollback-candidate-without-a-figure-is-uncolored ()
  "A prompt with no context figure leaves its tokens cell uncolored: no honest color exists."
  (let ((line (agent-repl--input-rollback-candidate
               1 (agent-repl-test-input--entry "p" "x") 1000.0)))
    (should-not (get-text-property (string-match "-  x" line) 'face line))))

(ert-deftest agent-repl-test-input-rollback-header-names-the-columns ()
  "The header names each column over the column it heads."
  (should (equal agent-repl--input-rollback-header
                 " #  Sent          Tokens  Prompt")))

(ert-deftest agent-repl-test-input-rollback-header-aligns-with-the-lines ()
  "Each column name ends where its column's cell ends on a line."
  (let ((line (agent-repl--input-rollback-candidate
               3 (agent-repl-test-input--entry "p" "fix it" (* 1000 (- 1000 600)) 42000) 1000.0)))
    (should (= (string-match "#" agent-repl--input-rollback-header) (string-match "3" line)))
    (should (= (string-match "Sent" agent-repl--input-rollback-header) (string-match "10m" line)))
    (should (= (progn (string-match "Tokens" agent-repl--input-rollback-header) (match-end 0))
               (progn (string-match "42k" line) (match-end 0))))
    (should (= (string-match "Prompt" agent-repl--input-rollback-header)
               (string-match "fix it" line)))))

(ert-deftest agent-repl-test-input-rollback-header-is-bold-and-dim ()
  "The column names are bold and dimmed."
  (should (equal (get-text-property 0 'face agent-repl--input-rollback-header)
                 '(:inherit shadow :weight bold))))

(ert-deftest agent-repl-test-input-rollback-ivy-format-heads-the-lines ()
  "The ivy formatter draws the column names over the lines ivy's own would draw."
  (let ((format (agent-repl--input-rollback-ivy-format
                 (lambda (candidates) (string-join candidates "\n")))))
    (should (equal (funcall format '("a" "b"))
                   (concat agent-repl--input-rollback-header "\na\nb")))))

(ert-deftest agent-repl-test-input-pressure-hue-follows-the-chip-stops ()
  "The hue is green below 15, yellow at 30, orange at 50, red at 75."
  (dolist (case '((0 140) (14 140) (15 140) (30 60) (40 45.0) (50 30)
                  (62.5 15.0) (75 0) (100 0)))
    (should (= (agent-repl--input-pressure-hue (car case)) (cadr case)))))

(ert-deftest agent-repl-test-input-window-fill-color-is-the-chip-hsl ()
  "A fill's color is its whole percent's hue at 80% saturation, 45% lightness."
  (dolist (case '((0.0 "#16ce54") (0.3 "#cece16") (0.75 "#ce1616")))
    (should (equal (agent-repl--input-window-fill-color (car case)) (cadr case)))))

(ert-deftest agent-repl-test-input-window-fill-color-refuses-an-out-of-range-fill ()
  "A fill outside [0, 1] breaks the daemon's contract and signals."
  (should-error (agent-repl--input-window-fill-color 1.5))
  (should-error (agent-repl--input-window-fill-color -0.1)))

(ert-deftest agent-repl-test-input-rollback-read-entry-asks-plainly ()
  "The picker's prompt is the plain question."
  (let (asked)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt table &rest _)
                 (setq asked prompt)
                 (car (all-completions "" table)))))
      ;; Act
      (agent-repl--input-rollback-read-entry (list (agent-repl-test-input--entry "p1" "a")))
      ;; Assert
      (should (equal asked "Rollback to before prompt: ")))))

(ert-deftest agent-repl-test-input-rollback-read-entry-keeps-the-daemon-order ()
  "The completion table tells every backend not to re-sort it."
  (let (metadata)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (setq metadata (funcall table "" nil 'metadata))
                 (car (all-completions "" table)))))
      ;; Act
      (let ((entry (agent-repl--input-rollback-read-entry
                    (list (agent-repl-test-input--entry "p2" "b")
                          (agent-repl-test-input--entry "p1" "a")))))
        ;; Assert
        (should (equal (plist-get entry :prompt) '(:value "p2")))
        (should (eq (alist-get 'display-sort-function (cdr metadata)) 'identity))
        (should (eq (alist-get 'cycle-sort-function (cdr metadata)) 'identity))))))

(ert-deftest agent-repl-test-input-rollback-read-entry-heads-ivys-list ()
  "Under ivy the read draws the column names over ivy's own formatter."
  ;; Arrange
  (let ((ivy-format-functions-alist (list (cons t (lambda (c) (string-join c "|")))))
        (drawn nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (setq drawn (funcall (alist-get t ivy-format-functions-alist) '("a" "b")))
                 (car (all-completions "" table)))))
      ;; Act
      (agent-repl--input-rollback-read-entry (list (agent-repl-test-input--entry "p1" "a"))))
    ;; Assert
    (should (equal drawn (concat agent-repl--input-rollback-header "\na|b")))))

(ert-deftest agent-repl-test-input-rollback-read-entry-without-ivy ()
  "Without ivy the read is a plain `completing-read' that leaves ivy's alist unbound."
  ;; Arrange
  (let ((ivy-format-functions-alist nil))
    (makunbound 'ivy-format-functions-alist)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _) (car (all-completions "" table)))))
      ;; Act
      (let ((entry (agent-repl--input-rollback-read-entry
                    (list (agent-repl-test-input--entry "p1" "a")))))
        ;; Assert
        (should (equal (plist-get entry :prompt) '(:value "p1")))
        (should-not (boundp 'ivy-format-functions-alist))))))

(ert-deftest agent-repl-test-input-rollback-endpoints-answer-ref-and-conn ()
  "With a ref and a connection the guard answers both and flashes nothing."
  (agent-repl-test-input--with-rollback nil nil nil
    ;; Act
    (let ((endpoints (agent-repl--input-rollback-endpoints "ws-one" nil)))
      ;; Assert
      (should (equal (car endpoints) agent-repl-test-input--ref))
      (should (cdr endpoints))
      (should-not (agent-repl-test-input--notice)))))

(ert-deftest agent-repl-test-input-rollback-endpoints-without-a-connection-warn ()
  "No daemon connection is answered nil, flashed and logged at WARN."
  (agent-repl-test-input--with-rollback nil nil nil
    (cl-letf (((symbol-function 'agent-repl-host-conn) (lambda (_ws) nil))
              ((symbol-function 'agent-repl-link-primary) (lambda () nil)))
      ;; Act
      (should-not (agent-repl--input-rollback-endpoints "ws-one" '(:offer :choose))))
    ;; Assert
    (should (equal (agent-repl-test-input--notice) "rollback: no daemon connection"))
    (should (cl-some (lambda (m) (string-match-p "rollback-no-conn.*:choose" m))
                     agent-repl-test-input--warned))))

(ert-deftest agent-repl-test-input-rollback-every-entry-point-shares-the-guard ()
  "The planned, immediate and chosen rollbacks all send behind one guard."
  (agent-repl-test-input--with-rollback nil nil nil
    (let ((guarded nil))
      (cl-letf (((symbol-function 'agent-repl--input-rollback-endpoints)
                 (lambda (_ws context) (push context guarded) nil)))
        ;; Act
        (agent-repl-rollback-keep-files)
        (agent-repl--input-rollback-offer "ws-one" '(:arm :immediate :value (:token (:value "t"))))
        (agent-repl--input-rollback-choose "ws-one"))
      ;; Assert
      (should (= (length guarded) 3))
      (should-not agent-repl-test-input--rollback-calls))))

;;;; ---- Handover refusals route to host.el ------------------------------

(ert-deftest agent-repl-test-input-select-transferring-away-routes-the-handover ()
  "A SelectFeedRow `transferring_away' goes to host.el's handover walk."
  (agent-repl-test-input--with-select
      (agent-repl-test-input--refusal :transferring-away '(:address "127.0.0.1:9"))
    ;; Act
    (agent-repl-turn-boundary-select-prev)
    ;; Assert
    (should (equal agent-repl-test-input--refusals
                   '(("ws-one" (:arm :transferring-away :value (:address "127.0.0.1:9"))))))))

(ert-deftest agent-repl-test-input-select-handover-still-flashes ()
  "The routed move still did not happen, so the composer still says so."
  (agent-repl-test-input--with-select
      (agent-repl-test-input--refusal :not-yet-adopted)
    ;; Act
    (agent-repl-turn-boundary-select-prev)
    ;; Assert
    (should (equal (agent-repl-test-input--notice) "selection: selection refused"))))

(ert-deftest agent-repl-test-input-select-handover-is-not-a-warning ()
  "A handover refusal is news, never logged as a refused move."
  (agent-repl-test-input--with-select
      (agent-repl-test-input--refusal :not-yet-adopted)
    ;; Arrange
    (let ((warned nil))
      (cl-letf (((symbol-function 'agent-repl--emit-warn)
                 (agent-repl-test--record-into warned)))
        ;; Act
        (agent-repl-turn-boundary-select-prev))
      ;; Assert
      (should-not warned))))

(ert-deftest agent-repl-test-input-select-other-refusal-routes-nothing ()
  "A refusal that is not a handover is not handed to host.el."
  (agent-repl-test-input--with-select agent-repl-test-input--select-refused
    ;; Act
    (agent-repl-turn-boundary-select-prev)
    ;; Assert
    (should-not agent-repl-test-input--refusals)))

(ert-deftest agent-repl-test-input-plan-transferring-away-routes-the-handover ()
  "A PlanRollback `transferring_away' goes to host.el's handover walk."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--refusal :transferring-away '(:address "127.0.0.1:9")) t nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal agent-repl-test-input--refusals
                   '(("ws-one" (:arm :transferring-away :value (:address "127.0.0.1:9"))))))))

(ert-deftest agent-repl-test-input-plan-handover-is-not-a-warning ()
  "A PlanRollback handover refusal is not logged as a refused rollback."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--refusal :not-yet-adopted) t nil
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should-not agent-repl-test-input--warned)))

(ert-deftest agent-repl-test-input-roll-back-not-yet-adopted-routes-the-handover ()
  "A RollBack `not_yet_adopted' goes to host.el's handover walk."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--refusal :not-yet-adopted)
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal agent-repl-test-input--refusals
                   '(("ws-one" (:arm :not-yet-adopted :value nil)))))))

(ert-deftest agent-repl-test-input-roll-back-handover-still-flashes ()
  "The routed rollback did not happen, so the composer still says so."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--refusal :transferring-away '(:address "127.0.0.1:9"))
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should (equal (agent-repl-test-input--notice)
                   "rollback: the workspace is moving to another daemon; press the key again"))))

(ert-deftest agent-repl-test-input-roll-back-other-refusal-routes-nothing ()
  "A RollBack refusal that is not a handover is not handed to host.el."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--refusal :plan-stale)
    ;; Act
    (agent-repl-rollback-keep-files)
    ;; Assert
    (should-not agent-repl-test-input--refusals)))

;;;; ---- The selection mode ----

(defvar agent-repl-test-input--host-kind nil
  "The selection kind the stubbed host watch reports.")

(defmacro agent-repl-test-input--with-host-selection (kind &rest body)
  "Run BODY in a composer whose host watch reports KIND selected."
  (declare (indent 1))
  `(agent-repl-test-input--with
     (let ((agent-repl-test-input--host-kind ,kind))
       (cl-letf (((symbol-function 'agent-repl-host-selection)
                  (lambda (_ws) agent-repl-test-input--host-kind)))
         ,@body))))

(defun agent-repl-test-input--mode-on-p ()
  "Whether the composer's selection mode stands."
  (buffer-local-value 'agent-repl-input-selection-mode agent-repl-test-input--buffer))

(ert-deftest agent-repl-test-input-selection-changed-turns-the-mode-on ()
  "A selected bubble turns the composer's selection mode on."
  (agent-repl-test-input--with-host-selection :bubble
    ;; Act
    (agent-repl--input-selection-changed "ws-one")
    ;; Assert
    (should (agent-repl-test-input--mode-on-p))))

(ert-deftest agent-repl-test-input-selection-changed-turns-the-mode-off ()
  "Nothing selected turns the composer's selection mode off."
  (agent-repl-test-input--with-host-selection :bubble
    ;; Arrange
    (agent-repl--input-selection-changed "ws-one")
    (setq agent-repl-test-input--host-kind :none)
    ;; Act
    (agent-repl--input-selection-changed "ws-one")
    ;; Assert
    (should-not (agent-repl-test-input--mode-on-p))))

(ert-deftest agent-repl-test-input-selection-changed-without-a-composer-is-logged ()
  "A workspace with no composer has nothing to follow, and says so."
  (agent-repl-test-input--with-host-selection :response
    ;; Arrange
    (let (logged)
      (cl-letf (((symbol-function 'agent-repl--input-buffer) (lambda (_ws) nil))
                ((symbol-function 'agent-repl--emit-log)
                 (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl--input-selection-changed "ws-one"))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "selection-changed.*composer=nil" m)) logged)))))

(defun agent-repl-test-input--evil-bindings ()
  "Run the selection mode's key binder; return every `evil-define-key*' call."
  (let (bound)
    (cl-letf (((symbol-function 'evil-define-key*)
               (lambda (state keymap &rest bindings)
                 (push (list state keymap bindings) bound))))
      (agent-repl--input-selection-bind-keys))
    (nreverse bound)))

(ert-deftest agent-repl-test-input-selection-mode-binds-only-return-in-evil ()
  "`RET' is the selection mode's one Evil binding, in normal and insert state.
`/', `?' and `C-s' keep the composer's own meaning while a row is selected."
  ;; Act
  (let ((bound (agent-repl-test-input--evil-bindings)))
    ;; Assert
    (should (equal bound
                   (list (list '(normal insert) agent-repl-input-selection-mode-map
                               (list (kbd "RET") #'agent-repl-input-selection-return)))))))

(ert-deftest agent-repl-test-input-selection-mode-binds-return-in-emacs-state ()
  "`RET' acts on the selection in the plain map, which emacs state reads."
  (should (eq (lookup-key agent-repl-input-selection-mode-map (kbd "RET"))
              #'agent-repl-input-selection-return)))

(ert-deftest agent-repl-test-input-selection-mode-leaves-c-s-to-the-composer ()
  "The plain map binds no `C-s', so the composer's own search runs."
  (should-not (lookup-key agent-repl-input-selection-mode-map (kbd "C-s"))))

(defmacro agent-repl-test-input--with-return-stubs (&rest body)
  "Run BODY with the rollback and send commands recording which one ran.
The record is bound as `ran'."
  (declare (indent 0))
  `(let (ran)
     (cl-letf (((symbol-function 'agent-repl-rollback-keep-files)
                (lambda () (interactive) (push :rollback-keep-files ran)))
               ((symbol-function 'agent-repl-send)
                (lambda () (interactive) (push :send ran))))
       ,@body)))

(ert-deftest agent-repl-test-input-selection-return-acts-on-the-selected-kind ()
  "`RET' rolls back to a selected prompt and sends a reply to anything else."
  (dolist (case '((:prompt :rollback-keep-files)
                  (:response :send)
                  (:bubble :send)))
    (agent-repl-test-input--with-host-selection (car case)
      (agent-repl-test-input--with-return-stubs
        ;; Act
        (agent-repl-input-selection-return)
        ;; Assert
        (should (equal ran (cdr case)))))))

(ert-deftest agent-repl-test-input-selection-return-is-recorded-at-info ()
  "`RET' over a selection records which kind it acted on."
  (agent-repl-test-input--with-host-selection :prompt
    (agent-repl-test-input--with-return-stubs
      (agent-repl-test-input--capturing-rungs
        ;; Act
        (agent-repl-input-selection-return)
        ;; Assert
        (should (cl-some (lambda (m) (string-match-p "elisp.input.selection-return.*:prompt" m))
                         agent-repl-test-input--info))))))

(ert-deftest agent-repl-test-input-a-bubble-selection-is-active ()
  "A selected `:bubble' counts as a selection for escape and the mode."
  (agent-repl-test-input--with-host-selection :bubble
    (should (agent-repl--input-selection-active-p "ws-one"))))



;;;; ---- Tests: escape closes the news digest ----

(ert-deftest agent-repl-test-input-escape-asks-the-page-to-close-its-digest ()
  "Command-state escape asks the host to close the workspace page's digest."
  (agent-repl-test--with-clean-state
    ;; Arrange
    (let ((asked nil))
      (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () "ws"))
                ((symbol-function 'agent-repl-webhost-dismiss-overlays) (lambda (ws) (push ws asked)))
                ((symbol-function 'agent-repl--input-selection-active-p) (lambda (_) nil))
                ((symbol-function 'agent-repl--input-escape-default) #'ignore))
        ;; Act
        (agent-repl-input-selection-escape)
        ;; Assert
        (should (equal asked '("ws")))))))

(ert-deftest agent-repl-test-input-insert-escape-closes-the-digest-then-leaves-insert ()
  "Insert-state escape asks for the close, then leaves insert state as ever."
  (agent-repl-test--with-clean-state
    ;; Arrange
    (let ((events nil))
      (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () "ws"))
                ((symbol-function 'agent-repl-webhost-dismiss-overlays) (lambda (&rest _) (push 'dismiss events)))
                ((symbol-function 'evil-normal-state) (lambda (&rest _) (push 'normal events))))
        ;; Act
        (agent-repl-input-insert-escape)
        ;; Assert
        (should (equal (reverse events) '(dismiss normal)))))))

(ert-deftest agent-repl-test-input-escape-without-a-workspace-asks-nothing ()
  "Standing in no workspace, there is no page to ask."
  (agent-repl-test--with-clean-state
    ;; Arrange
    (let ((asked nil))
      (cl-letf (((symbol-function 'agent-repl-webhost-dismiss-overlays) (lambda (ws) (push ws asked))))
        ;; Act
        (agent-repl--input-dismiss-overlays nil)
        ;; Assert
        (should-not asked)))))

;;;; ---- Tests: every RET closes the overlays over the feed ----

(defmacro agent-repl-test-input--asking (asked &rest body)
  "Run BODY in workspace \"ws\" with no dismissal asked, pushing each page asked into ASKED."
  (declare (indent 1))
  `(agent-repl-test--with-clean-state
     (let ((,asked nil)
           (agent-repl--input-overlays-dismissed nil))
       (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () "ws"))
                 ((symbol-function 'agent-repl-webhost-dismiss-overlays) (lambda (ws) (push ws ,asked))))
         ,@body))))

(ert-deftest agent-repl-test-input-return-asks-the-page-to-close-its-overlays ()
  "A `RET' about to run in the composer asks the page to close its overlays."
  (agent-repl-test-input--asking asked
    ;; Arrange
    (let ((last-command-event 13))
      ;; Act
      (agent-repl--input-return-dismisses)
      ;; Assert
      (should (equal asked '("ws"))))))

(ert-deftest agent-repl-test-input-return-key-reads-both-spellings ()
  "`RET' is the character 13 or the `return' function key, and nothing else."
  (should (equal (mapcar (lambda (e) (and (agent-repl--input-return-key-p e) t)) (list 13 'return ?a 'C-return))
                 '(t t nil nil))))

(ert-deftest agent-repl-test-input-another-key-asks-nothing ()
  "A key that is not `RET' asks the page nothing."
  (agent-repl-test-input--asking asked
    ;; Arrange
    (let ((last-command-event ?a))
      ;; Act
      (agent-repl--input-return-dismisses)
      ;; Assert
      (should-not asked))))

(ert-deftest agent-repl-test-input-a-return-send-asks-once ()
  "Within one command, the send a `RET' runs finds the page already asked."
  (agent-repl-test-input--asking asked
    ;; Arrange
    (let ((last-command-event 13)
          (this-command 'agent-repl-send))
      ;; Act
      (agent-repl--input-return-dismisses)
      (agent-repl--input-dismiss-overlays "ws")
      ;; Assert
      (should (equal asked '("ws"))))))

(ert-deftest agent-repl-test-input-another-workspace-is-asked-in-the-same-command ()
  "Within one command, a second workspace's page is still asked."
  (agent-repl-test-input--asking asked
    ;; Arrange
    (let ((this-command 'agent-repl-send))
      ;; Act
      (agent-repl--input-dismiss-overlays "ws")
      (agent-repl--input-dismiss-overlays "other")
      ;; Assert
      (should (equal asked '("other" "ws"))))))

(ert-deftest agent-repl-test-input-the-next-key-asks-again ()
  "A later key sequence asks the same page again."
  (agent-repl-test-input--asking asked
    ;; Arrange
    (let ((this-command 'agent-repl-send))
      (agent-repl--input-dismiss-overlays "ws")
      ;; Act
      (let ((num-input-keys (1+ num-input-keys)))
        (agent-repl--input-dismiss-overlays "ws"))
      ;; Assert
      (should (equal asked '("ws" "ws"))))))

(ert-deftest agent-repl-test-input-outside-a-command-always-asks ()
  "Outside any command (a timer's send) every ask reaches the page."
  (agent-repl-test-input--asking asked
    ;; Arrange
    (let ((this-command nil))
      ;; Act
      (agent-repl--input-dismiss-overlays "ws")
      (agent-repl--input-dismiss-overlays "ws")
      ;; Assert
      (should (equal asked '("ws" "ws"))))))

(ert-deftest agent-repl-input-mode-runs-the-return-dismissal-before-each-command ()
  "The composer asks for the dismissal before each command, in its own buffer alone."
  ;; Arrange.
  (with-temp-buffer
    ;; Act.
    (agent-repl-input-mode)
    ;; Assert.
    (should (memq #'agent-repl--input-return-dismisses pre-command-hook))
    (should-not (memq #'agent-repl--input-return-dismisses (default-value 'pre-command-hook)))))

(provide 'test-input)


;;;; ---- The refusal restore (owner ruling) ----
;;
;; The optimistic clear erases the composer at dispatch.  A REFUSAL says the
;; prompt did not land, so every trace of that clear is undone.  One edge
;; case per test.

(ert-deftest agent-repl-input-unknown-refusal-arm-restores-the-composer ()
  "An arm the composer has no treatment for still restores the text.
The restore is keyed on the response being an ERROR at all, not on which
arm it carries, so a refusal nobody anticipated cannot cost the user their
words."
  ;; Arrange.
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :unknown-workspace :value nil)))))
    (agent-repl-test-input--type "hello")
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal (agent-repl-test-input--composer-text) "hello"))))

(ert-deftest agent-repl-input-refusal-un-pushes-the-history-entry ()
  "A refused prompt is never left in the history ring.
The optimistic clear pushes RAW at dispatch; the restore puts the ring back
to exactly what it held before, so history-prev never recalls a prompt the
daemon rejected as though it had been delivered."
  ;; Arrange.
  (agent-repl-test-input--with
    (cl-letf (((symbol-function 'agent-repl--history-push)
               (lambda (&optional text) (push text agent-repl--input-history))))
      (setq agent-repl-test-input--answer
            '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
      (with-current-buffer agent-repl-test-input--buffer
        (setq agent-repl--input-history (list "sentinel-untouched")))
      (agent-repl-test-input--type "hello")
      ;; Act.
      (agent-repl--send :user-sent)
      ;; Assert.
      (should (equal (buffer-local-value 'agent-repl--input-history
                                         agent-repl-test-input--buffer)
                     (list "sentinel-untouched"))))))

(ert-deftest agent-repl-input-refusal-restores-point ()
  "The restore puts point back where the user had it, not at the buffer end."
  ;; Arrange.
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (agent-repl-test-input--type "hello")
    (with-current-buffer agent-repl-test-input--buffer (goto-char 3))
    ;; Act.
    (agent-repl--send :user-sent)
    ;; Assert.
    (should (equal (with-current-buffer agent-repl-test-input--buffer (point)) 3))))

(ert-deftest agent-repl-input-refusal-of-a-canned-send-leaves-the-draft-alone ()
  "A refused CANNED send restores nothing: it never cleared anything.
A canned command composes its own text and leaves the user\\='s half-written
draft in place, so there is no snapshot and the draft must survive the
refusal untouched rather than being overwritten by the canned prompt."
  ;; Arrange.
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (agent-repl-test-input--type "my draft")
    ;; Act.
    (agent-repl--send :command-rebase "canned text")
    ;; Assert.
    (should (equal (agent-repl-test-input--composer-text) "my draft"))))


;;;; ---- A held-prompt edit ----

(defmacro agent-repl-test-input--editing (&rest body)
  "Run BODY with the composer standing in a held-prompt edit.
The edit's own module is recorded rather than run: this suite pins only
that the send and the discard branch to it."
  (declare (indent 0))
  `(let ((commits nil) (cancels nil))
     (cl-letf (((symbol-function 'agent-repl-held-edit-active-p) (lambda (_ws) t))
               ((symbol-function 'agent-repl-held-edit-commit)
                (lambda (ws said snapshot) (push (list ws said snapshot) commits)))
               ((symbol-function 'agent-repl-held-edit-cancel)
                (lambda (ws) (push ws cancels))))
       ,@body)))

(ert-deftest agent-repl-input-an-edit-mode-send-commits-the-edit ()
  "While a held prompt is edited, the composer's send is the edit's commit."
  (agent-repl-test-input--with
    (agent-repl-test-input--editing
      ;; Arrange
      (agent-repl-test-input--type "the revision")
      ;; Act
      (agent-repl--send :user-sent)
      ;; Assert
      (should (equal (plist-get (plist-get (car (plist-get (plist-get (nth 1 (car commits)) :content) :blocks))
                                           :value)
                                :text)
                     "the revision")))))

(ert-deftest agent-repl-input-an-edit-mode-send-submits-no-new-prompt ()
  "The commit replaces the held prompt; nothing new is submitted."
  (agent-repl-test-input--with
    (agent-repl-test-input--editing
      ;; Arrange
      (agent-repl-test-input--type "the revision")
      ;; Act
      (agent-repl--send :user-sent)
      ;; Assert
      (should (null agent-repl-test-input--submitted)))))

(ert-deftest agent-repl-input-an-edit-mode-send-clears-the-composer ()
  "The commit clears and records exactly as a send does."
  (agent-repl-test-input--with
    (agent-repl-test-input--editing
      ;; Arrange
      (agent-repl-test-input--type "the revision")
      ;; Act
      (agent-repl--send :user-sent)
      ;; Assert
      (should (equal (agent-repl-test-input--composer-text) "")))))

(ert-deftest agent-repl-input-an-edit-mode-canned-send-still-submits ()
  "A caller-composed send is not the composer's, so it is not a commit."
  (agent-repl-test-input--with
    (agent-repl-test-input--editing
      ;; Act
      (agent-repl--send :command-rebase "rebase please")
      ;; Assert
      (should (and agent-repl-test-input--submitted (null commits))))))

(ert-deftest agent-repl-input-an-edit-mode-discard-cancels-the-edit ()
  "`C-c C-c' while a held prompt is edited cancels the edit."
  (agent-repl-test-input--with
    (agent-repl-test-input--editing
      ;; Arrange
      (agent-repl-test-input--type "the revision")
      ;; Act
      (with-current-buffer agent-repl-test-input--buffer
        (agent-repl-discard-input))
      ;; Assert
      (should (equal cancels '("ws-one"))))))

(ert-deftest agent-repl-input-a-discard-with-no-edit-cancels-nothing ()
  "An ordinary discard is only a discard."
  (agent-repl-test-input--with
    (let ((cancels nil))
      (cl-letf (((symbol-function 'agent-repl-held-edit-active-p) (lambda (_ws) nil))
                ((symbol-function 'agent-repl-held-edit-cancel) (lambda (ws) (push ws cancels))))
        ;; Act
        (with-current-buffer agent-repl-test-input--buffer
          (agent-repl-discard-input))
        ;; Assert
        (should (null cancels))))))

;;;; ---- A deferred submission (SubmitPromptDelivery.DEFERRED) ----------

(defun agent-repl-test-input--submit-deferred ()
  "Submit one deferred prompt through the composer's ONE submit path."
  (agent-repl--input-submit "ws-one" (list :content (list :blocks nil))
                            :deferred-prompt "later" nil nil nil :deferred))

(ert-deftest agent-repl-input-a-deferred-submission-asks-for-its-delivery ()
  "The request carries `:delivery :deferred' for the codec to spell."
  (agent-repl-test-input--with
    ;; Act
    (agent-repl-test-input--submit-deferred)
    ;; Assert
    (should (eq (plist-get (car agent-repl-test-input--submitted) :delivery) :deferred))))

(ert-deftest agent-repl-input-an-ordinary-submission-names-no-delivery ()
  "An ordinary submission leaves the field absent: absence is ordinary."
  (agent-repl-test-input--with
    ;; Act
    (agent-repl--input-submit "ws-one" (list :content (list :blocks nil)) :user-sent "now")
    ;; Assert
    (should-not (plist-member (car agent-repl-test-input--submitted) :delivery))))

(ert-deftest agent-repl-input-a-deferred-submission-is-held-through-a-standing-refusal ()
  "A merge, a cold gate or a session coming up HOLD a deferral on disk.
An ordinary prompt is refused by each; a deferred one already asked for
later, so it goes to the ingress with its delivery and the daemon's retry
holds it until the condition clears."
  (dolist (arm '(:merging :cold-gate :no-session))
    (agent-repl-test-input--with
      ;; Arrange
      (setq agent-repl-test-input--answer
            `(:response (:arm :error :value (:reason (:arm ,arm :value nil)))))
      ;; Act
      (agent-repl-test-input--submit-deferred)
      ;; Assert
      (should (equal (length agent-repl-test-input--queued) 1))
      (should (eq (car agent-repl-test-input--held-deliveries) :deferred)))))

(ert-deftest agent-repl-input-a-deferred-hold-through-a-refusal-is-info ()
  "Holding a deferral through a standing condition is an answer, never a warning."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (let ((warned nil))
      (cl-letf (((symbol-function 'agent-repl--emit-warn)
                 (agent-repl-test--record-into warned)))
        ;; Act
        (agent-repl-test-input--submit-deferred))
      ;; Assert
      (should-not warned))))

(ert-deftest agent-repl-input-a-deferred-duplicate-is-not-held ()
  "Only a standing condition holds a deferral: a duplicate is still the answer it is."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :duplicate-submission :value nil)))))
    ;; Act
    (agent-repl-test-input--submit-deferred)
    ;; Assert
    (should-not agent-repl-test-input--queued)))

(ert-deftest agent-repl-input-a-deferred-transport-failure-is-held-deferred ()
  "A deferral the daemon never answered is held on disk still deferred."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer '(:failure (:kind :transport :message "gone")))
    ;; Act
    (agent-repl-test-input--submit-deferred)
    ;; Assert
    (should (eq (car agent-repl-test-input--held-deliveries) :deferred))))

(ert-deftest agent-repl-input-a-deferred-handover-refusal-is-held-deferred ()
  "A deferral refused by a handover is held on disk still deferred."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :not-yet-adopted :value nil)))))
    ;; Act
    (agent-repl-test-input--submit-deferred)
    ;; Assert
    (should (eq (car agent-repl-test-input--held-deliveries) :deferred))))

;;; test-input.el ends here

;;;; ---- Unsent input across an Emacs restart ---------------------------

(defmacro agent-repl-test-input--with-composers (names &rest body)
  "Run BODY with a real composer and history directory for each of NAMES.
Inside BODY, `composers' is an alist (NAME . BUFFER).  The history
functions are the real ones, writing under a fresh temp directory per
workspace, so a save and a later restore meet on disk."
  (declare (indent 1))
  `(agent-repl-test--with-clean-state
     (let ((composers nil)
           (dirs nil))
       (unwind-protect
           (progn
             (dolist (name ,names)
               (let ((dir (make-temp-file "test-unsent-" t))
                     (buf (generate-new-buffer (format " *test-unsent-%s*" name))))
                 (push dir dirs)
                 (with-current-buffer buf
                   (agent-repl-input-mode)
                   (setq-local agent-repl--owning-workspace name))
                 (agent-repl--ws-put name :project-dir dir)
                 (agent-repl--ws-put name :input-buffer buf)
                 (push (cons name buf) composers)))
             (setq composers (nreverse composers))
             ,@body)
         (dolist (pair composers)
           (when (buffer-live-p (cdr pair)) (kill-buffer (cdr pair))))
         (dolist (dir dirs) (delete-directory dir t))))))

(defun agent-repl-test-input--reborn-composer (name)
  "Replace NAME's composer with a fresh one whose history is read from disk.
This is what an Emacs restart does to it.  Returns the new buffer."
  (let ((old (agent-repl--ws-get name :input-buffer))
        (buf (generate-new-buffer (format " *test-unsent-reborn-%s*" name))))
    (kill-buffer old)
    (with-current-buffer buf
      (agent-repl-input-mode)
      (setq-local agent-repl--owning-workspace name)
      (agent-repl--ws-put name :input-buffer buf)
      (agent-repl--history-restore name))
    buf))

(ert-deftest agent-repl-input-shutdown-saves-every-workspaces-composer ()
  "The shutdown save records each workspace's composer as its unsent head."
  (agent-repl-test-input--with-composers '("ws-a" "ws-b")
    (agent-repl-test-input--capturing-rungs
      ;; Arrange
      (with-current-buffer (alist-get "ws-a" composers nil nil #'equal) (insert "draft a"))
      (with-current-buffer (alist-get "ws-b" composers nil nil #'equal) (insert "draft b"))
      ;; Act
      (agent-repl-input-save-all-on-shutdown)
      ;; Assert
      (should (equal (with-current-buffer (alist-get "ws-a" composers nil nil #'equal)
                       (agent-repl--history-unsent-head))
                     "draft a"))
      (should (equal (with-current-buffer (alist-get "ws-b" composers nil nil #'equal)
                       (agent-repl--history-unsent-head))
                     "draft b")))))

(ert-deftest agent-repl-input-shutdown-save-goes-through-the-discard-save ()
  "The shutdown save is the discard's own save, not a copy of it."
  (agent-repl-test-input--with-composers '("ws-a")
    (agent-repl-test-input--capturing-rungs
      (let ((calls nil))
        ;; Arrange
        (with-current-buffer (cdar composers) (insert "draft"))
        (cl-letf (((symbol-function 'agent-repl--input-save-to-history)
                   (lambda (ws discard) (push (list ws discard) calls))))
          ;; Act
          (agent-repl-input-save-all-on-shutdown))
        ;; Assert
        (should (equal calls '(("ws-a" t))))))))

(ert-deftest agent-repl-input-shutdown-save-skips-an-empty-composer ()
  "An empty composer records nothing at shutdown."
  (agent-repl-test-input--with-composers '("ws-a")
    (agent-repl-test-input--capturing-rungs
      ;; Act
      (should (eq (agent-repl--input-save-unsent "ws-a") 'empty))
      ;; Assert
      (should (null (buffer-local-value 'agent-repl--input-history (cdar composers))))
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--debug "elisp.input.save-unsent ws=ws-a outcome=empty")))))

(ert-deftest agent-repl-input-shutdown-save-skips-a-whitespace-only-composer ()
  "A composer holding only whitespace counts as empty."
  (agent-repl-test-input--with-composers '("ws-a")
    (agent-repl-test-input--capturing-rungs
      ;; Arrange
      (with-current-buffer (cdar composers) (insert "  \n "))
      ;; Act, Assert
      (should (eq (agent-repl--input-save-unsent "ws-a") 'empty)))))

(ert-deftest agent-repl-input-shutdown-save-skips-a-workspace-with-no-composer ()
  "A workspace whose composer is gone has nothing to save."
  (agent-repl-test-input--with-composers '("ws-a")
    (agent-repl-test-input--capturing-rungs
      ;; Arrange
      (kill-buffer (cdar composers))
      ;; Act, Assert
      (should (eq (agent-repl--input-save-unsent "ws-a") 'no-composer)))))

(ert-deftest agent-repl-input-shutdown-save-failure-is-logged-and-the-rest-saved ()
  "One workspace failing to save is an error record; the next still saves."
  (agent-repl-test-input--with-composers '("ws-a" "ws-b")
    (agent-repl-test-input--capturing-rungs
      ;; Arrange: ws-a has lost its project directory, so its save errors.
      (with-current-buffer (alist-get "ws-a" composers nil nil #'equal) (insert "draft a"))
      (with-current-buffer (alist-get "ws-b" composers nil nil #'equal) (insert "draft b"))
      (agent-repl--ws-put "ws-a" :project-dir nil)
      ;; Act
      (agent-repl-input-save-all-on-shutdown)
      ;; Assert
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--error "elisp.input.shutdown-save-failed ws=ws-a"))
      (should (equal (with-current-buffer (alist-get "ws-b" composers nil nil #'equal)
                       (agent-repl--history-unsent-head))
                     "draft b")))))

(ert-deftest agent-repl-input-restore-unsent-fills-the-reborn-composer ()
  "What the composer held at shutdown is in it again after a restart."
  (agent-repl-test-input--with-composers '("ws-a")
    (agent-repl-test-input--capturing-rungs
      ;; Arrange
      (with-current-buffer (cdar composers) (insert "half a thought"))
      (agent-repl-input-save-all-on-shutdown)
      (let ((buf (agent-repl-test-input--reborn-composer "ws-a")))
        ;; Act
        (should (eq (agent-repl--input-restore-unsent "ws-a") 'restored))
        ;; Assert
        (should (equal (with-current-buffer buf (buffer-string)) "half a thought"))))))

(ert-deftest agent-repl-input-restore-unsent-sends-nothing ()
  "Putting the unsent words back never submits them."
  (agent-repl-test-input--with-composers '("ws-a")
    (agent-repl-test-input--capturing-rungs
      (let ((submits nil))
        ;; Arrange
        (with-current-buffer (cdar composers) (insert "half a thought"))
        (agent-repl-input-save-all-on-shutdown)
        (agent-repl-test-input--reborn-composer "ws-a")
        (cl-letf (((symbol-function 'agent-repl--input-submit)
                   (lambda (&rest args) (push args submits))))
          ;; Act
          (agent-repl--input-restore-unsent "ws-a"))
        ;; Assert
        (should (null submits))))))

(ert-deftest agent-repl-input-restore-unsent-leaves-standing-text-alone ()
  "A composer that already holds text is not overwritten, and that is logged."
  (agent-repl-test-input--with-composers '("ws-a")
    (agent-repl-test-input--capturing-rungs
      ;; Arrange
      (with-current-buffer (cdar composers) (insert "the old draft"))
      (agent-repl-input-save-all-on-shutdown)
      (let ((buf (agent-repl-test-input--reborn-composer "ws-a")))
        (with-current-buffer buf (insert "typed since"))
        ;; Act
        (should (eq (agent-repl--input-restore-unsent "ws-a") 'occupied))
        ;; Assert
        (should (equal (with-current-buffer buf (buffer-string)) "typed since"))
        (should (agent-repl-test-input--rung-has-p
                 agent-repl-test-input--info "elisp.input.restore-unsent ws=ws-a outcome=occupied"))))))

(ert-deftest agent-repl-input-restore-unsent-never-restores-a-sent-prompt ()
  "A discard later sent word for word is recorded, so it is never put back."
  (agent-repl-test-input--with-composers '("ws-a")
    (agent-repl-test-input--capturing-rungs
      ;; Arrange: discard, then send the same words (the send's history push).
      (with-current-buffer (cdar composers)
        (insert "do the thing")
        (agent-repl-discard-input)
        (agent-repl--history-push "do the thing")
        (agent-repl--history-save "ws-a"))
      (let ((buf (agent-repl-test-input--reborn-composer "ws-a")))
        ;; Act
        (should (eq (agent-repl--input-restore-unsent "ws-a") 'none))
        ;; Assert
        (should (equal (with-current-buffer buf (buffer-string)) ""))))))

(ert-deftest agent-repl-input-restore-unsent-skips-a-discard-buried-by-a-send ()
  "A discard followed by a different sent prompt is no longer the unsent head."
  (agent-repl-test-input--with-composers '("ws-a")
    (agent-repl-test-input--capturing-rungs
      ;; Arrange
      (with-current-buffer (cdar composers)
        (insert "abandoned")
        (agent-repl-discard-input)
        (agent-repl--history-push "something else")
        (agent-repl--history-save "ws-a"))
      (agent-repl-test-input--reborn-composer "ws-a")
      ;; Act, Assert
      (should (eq (agent-repl--input-restore-unsent "ws-a") 'none)))))

(ert-deftest agent-repl-input-restore-unsent-with-no-composer-warns ()
  "Asked to restore into a composer that is gone: a warning, nothing else."
  (agent-repl-test-input--with-composers '("ws-a")
    (agent-repl-test-input--capturing-rungs
      ;; Arrange
      (kill-buffer (cdar composers))
      ;; Act
      (should (eq (agent-repl--input-restore-unsent "ws-a") 'no-composer))
      ;; Assert
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--warn "elisp.input.restore-unsent ws=ws-a outcome=no-composer")))))

(ert-deftest agent-repl-input-refusal-restore-puts-the-unsent-marker-back ()
  "A refused send of the unsent words leaves them unsent, as before the send."
  (agent-repl-test-input--with-composers '("ws-a")
    (agent-repl-test-input--capturing-rungs
      (let ((buf (cdar composers)))
        ;; Arrange
        (cl-letf (((symbol-function 'agent-repl-input-clear-attachments) #'ignore))
          (with-current-buffer buf
            (insert "retry me")
            (agent-repl-discard-input)
            (insert "retry me"))
          (let ((snapshot (agent-repl--input-optimistic-clear "ws-a" "retry me")))
            ;; Act
            (agent-repl--input-restore "ws-a" snapshot)))
        ;; Assert
        (should (equal (with-current-buffer buf (agent-repl--history-unsent-head))
                       "retry me"))))))

(ert-deftest agent-repl-test-input-mode-installs-slash-command-completion ()
  "The composer's mode puts slash-command completion on its own capf list."
  (with-temp-buffer
    (agent-repl-input-mode)
    (should (memq #'agent-repl-command-completion-at-point completion-at-point-functions))
    (should (local-variable-p 'completion-at-point-functions))))

(ert-deftest agent-repl-test-input-mode-installs-workspace-name-marking ()
  "The composer's mode marks open workspaces' names on every edit, buffer-locally."
  (with-temp-buffer
    (agent-repl-input-mode)
    (should (memq #'agent-repl--workspace-completion-on-change after-change-functions))
    (should (local-variable-p 'after-change-functions))))

;;;; ---- The composer verb call (`agent-repl--input-call') -----------------

(defvar agent-repl-test-input--call-log nil
  "Every (LEVEL . MESSAGE) the stubbed logging ladder received, newest first.")

(defvar agent-repl-test-input--verb-answer nil
  "What the stubbed verb answers: `(:response PLIST)' or `(:failure DETAIL)'.")

(defmacro agent-repl-test-input--with-call (&rest body)
  "Run BODY in a composer with the logging ladder recorded.
The stubbed verb answers `agent-repl-test-input--verb-answer' and pushes
its requests onto `agent-repl-test-input--select-requests'."
  (declare (indent 0))
  `(agent-repl-test-input--with
     (let ((agent-repl-test-input--select-requests nil)
           (agent-repl-test-input--call-log nil))
       (cl-letf (((symbol-function 'agent-repl--emit-warn)
                  (lambda (_ws fmt &rest args)
                    (push (cons :warn (agent-repl-log-site-render fmt args)) agent-repl-test-input--call-log)))
                 ((symbol-function 'agent-repl--emit-error)
                  (lambda (_ws fmt &rest args)
                    (push (cons :error (agent-repl-log-site-render fmt args)) agent-repl-test-input--call-log)))
                 ((symbol-function 'agent-repl--emit-info)
                  (lambda (_ws fmt &rest args)
                    (push (cons :info (agent-repl-log-site-render fmt args)) agent-repl-test-input--call-log))))
         ,@body))))

(defun agent-repl-test-input--stub-verb (conn request &rest keys)
  "The stubbed verb: record CONN's REQUEST and answer per the bound `answer'."
  (ignore conn)
  (push request agent-repl-test-input--select-requests)
  (pcase (car agent-repl-test-input--verb-answer)
    (:response (funcall (plist-get keys :on-response) (cadr agent-repl-test-input--verb-answer)))
    (:failure (funcall (plist-get keys :on-failure) (cadr agent-repl-test-input--verb-answer)))))

(defun agent-repl-test-input--call (&optional on-success)
  "Call the stubbed verb `probe' through `agent-repl--input-call'.
ON-SUCCESS receives the success value; it defaults to ignoring it."
  (agent-repl--input-call
   "ws-one" :op "probe" :prefix "probe" :detail-name "what" :detail 'thing
   :rpc #'agent-repl-test-input--stub-verb
   :request (lambda (ref) (list :workspace ref))
   :on-success (or on-success #'ignore)
   :on-refused (lambda (cause) (format "refused %s" (plist-get cause :arm)))))

(defun agent-repl-test-input--call-logged-p (level regexp)
  "Return non-nil when a LEVEL record matching REGEXP was logged."
  (cl-some (lambda (entry) (and (eq (car entry) level) (string-match-p regexp (cdr entry))))
           agent-repl-test-input--call-log))

(ert-deftest agent-repl-test-input-call-sends-the-request-for-the-ref ()
  "The request is built from the daemon-minted ref and the send is logged."
  (agent-repl-test-input--with-call
    (let ((agent-repl-test-input--verb-answer '(:response (:arm :success :value nil))))
      (agent-repl-test-input--call))
    (should (equal agent-repl-test-input--select-requests
                   (list (list :workspace agent-repl-test-input--ref))))
    (should (agent-repl-test-input--call-logged-p :info "elisp.input.probe ws=ws-one what=thing"))))

(ert-deftest agent-repl-test-input-call-hands-the-success-value-on ()
  "A success's value reaches ON-SUCCESS and the composer stays quiet."
  (agent-repl-test-input--with-call
    (let ((got nil))
      (let ((agent-repl-test-input--verb-answer '(:response (:arm :success :value (:outcome 7)))))
        (agent-repl-test-input--call (lambda (value) (setq got value))))
      (should (equal got '(:outcome 7)))
      (should-not (agent-repl-test-input--notice)))))

(ert-deftest agent-repl-test-input-call-refusal-is-logged-and-flashed ()
  "A refusal is logged at WARN with its cause and flashes ON-REFUSED's text."
  (agent-repl-test-input--with-call
    (let ((agent-repl-test-input--verb-answer '(:response (:arm :error :value (:cause (:arm :ask-not-standing :value nil))))))
      (agent-repl-test-input--call))
    (should (agent-repl-test-input--call-logged-p :warn "elisp.input.probe-refused .*what=thing.*ask-not-standing"))
    (should (equal (agent-repl-test-input--notice) "probe: refused :ask-not-standing"))))

(ert-deftest agent-repl-test-input-call-handover-refusal-is-routed-not-warned ()
  "A handover arm goes to the handover walk, never logged as a refusal."
  (agent-repl-test-input--with-call
    (let ((routed nil))
      (cl-letf (((symbol-function 'agent-repl-host-route-handover)
                 (lambda (_ws cause slug) (setq routed (list cause slug)) t)))
        (let ((agent-repl-test-input--verb-answer '(:response (:arm :error :value (:cause (:arm :transferring-away :value nil))))))
          (agent-repl-test-input--call)))
      (should (equal routed '((:arm :transferring-away :value nil) "elisp.input.probe-handover-refusal")))
      (should-not (agent-repl-test-input--call-logged-p :warn "probe-refused")))))

(ert-deftest agent-repl-test-input-call-unknown-arm-is-an-error ()
  "An answer arm the composer does not know is logged at ERROR."
  (agent-repl-test-input--with-call
    (let ((agent-repl-test-input--verb-answer '(:response (:arm :accepted :value nil))))
      (agent-repl-test-input--call))
    (should (agent-repl-test-input--call-logged-p :error "elisp.input.probe-unknown-arm .*:accepted"))))

(ert-deftest agent-repl-test-input-call-failure-is-logged-and-flashed ()
  "A transport failure is logged at WARN with the detail and flashed."
  (agent-repl-test-input--with-call
    (let ((agent-repl-test-input--verb-answer '(:failure (:kind :transport :message "down"))))
      (agent-repl-test-input--call))
    (should (agent-repl-test-input--call-logged-p :warn "elisp.input.probe-failure .*down"))
    (should (equal (agent-repl-test-input--notice) "probe: the daemon did not answer"))))

(ert-deftest agent-repl-test-input-call-without-a-ref-sends-nothing ()
  "No daemon-minted ref: nothing is sent, the miss is logged and flashed."
  (agent-repl-test-input--with-call
    (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (_ws) nil)))
      (let ((agent-repl-test-input--verb-answer '(:response (:arm :success :value nil))))
        (agent-repl-test-input--call)))
    (should-not agent-repl-test-input--select-requests)
    (should (agent-repl-test-input--call-logged-p :warn "elisp.input.probe-no-ref"))
    (should (equal (agent-repl-test-input--notice) "probe: workspace not ready"))))

(ert-deftest agent-repl-test-input-call-without-a-connection-sends-nothing ()
  "No connection: nothing is sent, the miss is logged and flashed."
  (agent-repl-test-input--with-call
    (cl-letf (((symbol-function 'agent-repl-host-conn-or-primary) (lambda (_ws) nil)))
      (let ((agent-repl-test-input--verb-answer '(:response (:arm :success :value nil))))
        (agent-repl-test-input--call)))
    (should-not agent-repl-test-input--select-requests)
    (should (agent-repl-test-input--call-logged-p :warn "elisp.input.probe-no-conn"))
    (should (equal (agent-repl-test-input--notice) "probe: no daemon connection"))))

;;;; ---- Numbered answers ---------------------------------------------------

(defvar agent-repl-test-input--standing-ask nil
  "The `HostAsk' plist the stubbed host view reports for the composer's workspace.")

(defvar agent-repl-test-input--answer-requests nil
  "Every (VERB . REQUEST) a stubbed answer rpc received, newest first.")

(defun agent-repl-test-input--question-ask (selection labels)
  "A standing question ask whose shown question is SELECTION over LABELS."
  (list :row '(:value "row-q")
        :kind (list :arm :question
                    :value (list :question-text "Which?"
                                 :selection (list :arm selection
                                                  :value (list :options
                                                               (mapcar (lambda (l) (list :label l)) labels)))))))

(defun agent-repl-test-input--permission-ask (standing)
  "A standing permission ask, offering a standing form when STANDING."
  (list :row '(:value "row-p")
        :kind (list :arm :permission :value (list :standing-offered standing))))

(defmacro agent-repl-test-input--with-ask (ask &rest body)
  "Run BODY in a composer whose standing ask is ASK and whose answer rpcs succeed."
  (declare (indent 1))
  `(agent-repl-test-input--with
     (let ((agent-repl-test-input--standing-ask ,ask)
           (agent-repl-test-input--answer-requests nil)
           (agent-repl-test-input--verb-answer '(:response (:arm :success :value nil))))
       (cl-letf (((symbol-function 'agent-repl-host-standing-ask)
                  (lambda (_ws) agent-repl-test-input--standing-ask))
                 ((symbol-function 'agent-repl-rpc-update-question-draft)
                  (lambda (conn request &rest keys)
                    (push (cons :update-question-draft request) agent-repl-test-input--answer-requests)
                    (apply #'agent-repl-test-input--stub-verb conn request keys)))
                 ((symbol-function 'agent-repl-rpc-answer-permission)
                  (lambda (conn request &rest keys)
                    (push (cons :answer-permission request) agent-repl-test-input--answer-requests)
                    (apply #'agent-repl-test-input--stub-verb conn request keys))))
         (with-current-buffer agent-repl-test-input--buffer
           ,@body)))))

(defun agent-repl-test-input--type-digit (char)
  "Type CHAR into the current composer through the digit command."
  (let ((last-command-event char))
    (agent-repl-input-digit)))

(ert-deftest agent-repl-test-input-permission-buttons-follow-the-drawn-order ()
  "Allow once, always allow only when offered, then deny."
  (should (equal (agent-repl--input-permission-buttons '(:standing-offered nil))
                 '(:allow-once :deny)))
  (should (equal (agent-repl--input-permission-buttons '(:standing-offered t))
                 '(:allow-once :allow-standing :deny))))

(ert-deftest agent-repl-test-input-question-choices-are-its-options-in-order ()
  "A question's choices are picks of its options, in the served order."
  (should (equal (agent-repl--input-ask-choices
                  (agent-repl-test-input--question-ask :single-select '("a" "b")))
                 '((:verb :pick :row (:value "row-q") :question-text "Which?" :label "a")
                   (:verb :pick :row (:value "row-q") :question-text "Which?" :label "b")))))

(ert-deftest agent-repl-test-input-permission-choices-are-its-buttons ()
  "A permission's choices are its buttons, naming the card's row."
  (should (equal (agent-repl--input-ask-choices (agent-repl-test-input--permission-ask t))
                 '((:verb :permission :row (:value "row-p") :answer :allow-once)
                   (:verb :permission :row (:value "row-p") :answer :allow-standing)
                   (:verb :permission :row (:value "row-p") :answer :deny)))))

(ert-deftest agent-repl-test-input-an-unknown-ask-kind-fails-loudly ()
  "An ask kind the composer cannot number is an error, never silence."
  (should-error (agent-repl--input-ask-choices '(:row (:value "r") :kind (:arm :survey :value nil)))))

(ert-deftest agent-repl-test-input-numbered-choice-cases ()
  "A digit names a choice only from a blank composer, in range, with an ask standing."
  (dolist (case `(("no ask" nil "" ?1 nil)
                  ("in range" ,(agent-repl-test-input--question-ask :single-select '("a" "b")) "" ?2 "b")
                  ("after whitespace" ,(agent-repl-test-input--question-ask :single-select '("a" "b")) "  \n " ?1 "a")
                  ("after text" ,(agent-repl-test-input--question-ask :single-select '("a" "b")) "x" ?1 nil)
                  ("out of range" ,(agent-repl-test-input--question-ask :single-select '("a" "b")) "" ?3 nil)
                  ("zero" ,(agent-repl-test-input--question-ask :single-select '("a" "b")) "" ?0 nil)
                  ("not a digit" ,(agent-repl-test-input--question-ask :single-select '("a" "b")) "" ?a nil)))
    (pcase-let ((`(,name ,ask ,text ,char ,want) case))
      (agent-repl-test-input--with-ask ask
        (insert text)
        (should (equal (list name (plist-get (agent-repl--input-numbered-choice "ws-one" char) :label))
                       (list name want)))))))

(ert-deftest agent-repl-test-input-a-digit-answers-a-single-select-at-once ()
  "A digit in an empty composer picks the option, sends nothing else, inserts nothing."
  (agent-repl-test-input--with-ask (agent-repl-test-input--question-ask :single-select '("a" "b"))
    (agent-repl-test-input--type-digit ?2)
    (should (equal agent-repl-test-input--answer-requests
                   `((:update-question-draft
                      :workspace ,agent-repl-test-input--ref :question (:value "row-q")
                      :edit (:arm :pick :value (:question-text "Which?" :label "b"))))))
    (should (equal (agent-repl-test-input--composer-text) ""))
    (should-not agent-repl-test-input--submitted)))

(ert-deftest agent-repl-test-input-a-digit-toggles-a-multi-select-option ()
  "On a multi-select the digit is the same pick, which the daemon reads as a toggle."
  (agent-repl-test-input--with-ask (agent-repl-test-input--question-ask :multi-select '("a" "b"))
    (agent-repl-test-input--type-digit ?1)
    (should (equal (plist-get (cdar agent-repl-test-input--answer-requests) :edit)
                   '(:arm :pick :value (:question-text "Which?" :label "a"))))))

(ert-deftest agent-repl-test-input-a-digit-presses-a-permission-button ()
  "On a permission the digit presses the button in drawn order."
  (dolist (case '((nil ?2 :deny) (t ?2 :allow-standing) (t ?3 :deny) (nil ?1 :allow-once)))
    (pcase-let ((`(,standing ,char ,want) case))
      (agent-repl-test-input--with-ask (agent-repl-test-input--permission-ask standing)
        (agent-repl-test-input--type-digit char)
        (should (equal agent-repl-test-input--answer-requests
                       `((:answer-permission
                          :workspace ,agent-repl-test-input--ref :permission (:value "row-p")
                          :answer ,want))))))))

(ert-deftest agent-repl-test-input-a-digit-with-no-card-is-typed ()
  "With no card standing the digit is inserted and nothing is sent."
  (agent-repl-test-input--with-ask nil
    (agent-repl-test-input--type-digit ?1)
    (should (equal (agent-repl-test-input--composer-text) "1"))
    (should-not agent-repl-test-input--answer-requests)))

(ert-deftest agent-repl-test-input-a-digit-after-text-is-typed ()
  "A digit after other text is part of the text, even with a card standing."
  (agent-repl-test-input--with-ask (agent-repl-test-input--question-ask :single-select '("a" "b"))
    (insert "x")
    (agent-repl-test-input--type-digit ?1)
    (should (equal (agent-repl-test-input--composer-text) "x1"))
    (should-not agent-repl-test-input--answer-requests)))

(ert-deftest agent-repl-test-input-a-digit-out-of-range-is-typed ()
  "A digit naming no choice of the card is typed."
  (agent-repl-test-input--with-ask (agent-repl-test-input--permission-ask nil)
    (agent-repl-test-input--type-digit ?3)
    (should (equal (agent-repl-test-input--composer-text) "3"))
    (should-not agent-repl-test-input--answer-requests)))

(ert-deftest agent-repl-test-input-control-return-confirms-a-multi-select ()
  "`C-RET' from an empty composer confirms the shown multi-select."
  (agent-repl-test-input--with-ask (agent-repl-test-input--question-ask :multi-select '("a" "b"))
    (agent-repl-input-control-return)
    (should (equal agent-repl-test-input--answer-requests
                   `((:update-question-draft
                      :workspace ,agent-repl-test-input--ref :question (:value "row-q")
                      :edit (:arm :confirm :value (:question-text "Which?"))))))
    (should-not agent-repl-test-input--submitted)))

(ert-deftest agent-repl-test-input-control-return-from-an-empty-composer-sends-held-now ()
  "`C-RET' from an empty composer with no multi-select standing sends the held prompt now."
  (dolist (ask (list (agent-repl-test-input--question-ask :single-select '("a"))
                     (agent-repl-test-input--permission-ask nil)
                     nil))
    (agent-repl-test-input--with-ask ask
      (let ((held nil) (now nil))
        (cl-letf (((symbol-function 'agent-repl-send-held-now) (lambda () (setq held t)))
                  ((symbol-function 'agent-repl-send-now) (lambda (&optional _ws) (setq now t))))
          (agent-repl-input-control-return))
        (should held)
        (should-not now)
        (should-not agent-repl-test-input--answer-requests)))))

(ert-deftest agent-repl-test-input-control-return-with-text-sends-it-now ()
  "`C-RET' over words sends them now, a multi-select standing or not."
  (dolist (ask (list (agent-repl-test-input--question-ask :multi-select '("a")) nil))
    (agent-repl-test-input--with-ask ask
      (insert "words")
      (let ((held nil) (now nil))
        (cl-letf (((symbol-function 'agent-repl-send-held-now) (lambda () (setq held t)))
                  ((symbol-function 'agent-repl-send-now) (lambda (&optional ws) (push ws now))))
          (agent-repl-input-control-return))
        (should (equal now (list (agent-repl--ws-current-name))))
        (should-not held)
        (should-not agent-repl-test-input--answer-requests)))))

(ert-deftest agent-repl-test-input-send-now-asks-for-the-now-delivery ()
  "`agent-repl-send-now' submits the composer's words as a user send, delivered now."
  (agent-repl-test-input--with
    (with-current-buffer agent-repl-test-input--buffer
      (insert "do this now")
      ;; Act
      (agent-repl-send-now)
      ;; Assert
      (let ((request (car agent-repl-test-input--submitted)))
        (should (eq (plist-get request :delivery) :now))
        (should (eq (plist-get request :origin) :user-sent))
        (should (equal (buffer-string) ""))))))

(ert-deftest agent-repl-test-input-send-now-from-an-empty-composer-sends-nothing ()
  "`agent-repl-send-now' over nothing submits nothing, as `RET' does."
  (agent-repl-test-input--with
    (with-current-buffer agent-repl-test-input--buffer
      (cl-letf (((symbol-function 'agent-repl-verb-retry-vendor-error) #'ignore))
        ;; Act
        (agent-repl-send-now))
      ;; Assert
      (should-not agent-repl-test-input--submitted))))

(defmacro agent-repl-test-input--with-release (answer &rest body)
  "Run BODY with `agent-repl-verbs--send' stubbed to record its requests and answer ANSWER."
  (declare (indent 1))
  `(let ((agent-repl-test-input--release-requests nil)
         (agent-repl--input-last-sent-turns (make-hash-table :test #'equal)))
     (cl-letf (((symbol-function 'agent-repl-verbs--conn) (lambda (&optional _ws) 'conn))
               ((symbol-function 'agent-repl-host-ref) (lambda (_ws) '(:id "ws-id")))
               ((symbol-function 'agent-repl-verbs--send)
                (lambda (rpc _conn request &rest keys)
                  (push (list rpc request) agent-repl-test-input--release-requests)
                  (let ((answer ,answer))
                    (if (eq (car answer) :success)
                        (funcall (plist-get keys :on-success) nil)
                      (funcall (plist-get keys :on-error) (cdr answer)))))))
       ,@body)))

(defvar agent-repl-test-input--release-requests nil
  "The UpdateHeldPrompt requests `agent-repl-test-input--with-release' recorded.")

(ert-deftest agent-repl-test-input-send-held-now-releases-the-latest-sent-turn ()
  "`C-RET' releases the turn the composer last sent and leaves the composer alone."
  (agent-repl-test-input--with
    (agent-repl-test-input--with-release '(:success)
      (with-current-buffer agent-repl-test-input--buffer
        (insert "half written")
        (agent-repl--input-remember-sent-turn (agent-repl--ws-current-name) '(:value "t1"))
        (agent-repl--input-remember-sent-turn (agent-repl--ws-current-name) '(:value "t2"))
        (agent-repl-send-held-now)
        (should (equal (buffer-string) "half written"))
        (should (equal agent-repl-test-input--release-requests
                       '((agent-repl-rpc-update-held-prompt
                          (:workspace (:id "ws-id") :turn (:value "t2")
                           :action (:arm :release :value nil))))))))))

(ert-deftest agent-repl-test-input-send-held-now-with-nothing-sent-says-so ()
  "With no prompt sent from the composer, `C-RET' says so and calls nothing."
  (agent-repl-test-input--with
    (agent-repl-test-input--with-release '(:success)
      (with-current-buffer agent-repl-test-input--buffer
        (let ((said nil))
          (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
            (agent-repl-send-held-now))
          (should (null agent-repl-test-input--release-requests))
          (should (cl-some (lambda (m) (string-match-p "no prompt sent" m)) said)))))))

(ert-deftest agent-repl-test-input-send-held-now-refusals-are-said-and-logged ()
  "Each refusal of the release is logged with its cause and worded in the echo area."
  (dolist (case '((:no-such-hold nil "no longer held")
                  (:already-delivered nil "already delivered")
                  (:being-delivered nil "being delivered")
                  (:release-refused (:cause (:arm :cold-gate :value nil)) "cold gate")))
    (pcase-let ((`(,arm ,value ,text) case))
      (agent-repl-test-input--with
        (agent-repl-test-input--with-release `(:error :cause (:arm ,arm :value ,value))
          (with-current-buffer agent-repl-test-input--buffer
            (agent-repl--input-remember-sent-turn (agent-repl--ws-current-name) '(:value "t1"))
            (let ((said nil) (logged nil))
              (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) said)))
                        ((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logged)))
                (agent-repl-send-held-now))
              (should (cl-some (lambda (m) (string-match-p text m)) said))
              (should (cl-some (lambda (m) (string-match-p "send-held-now-refused .*t1" m)) logged)))))))))

(ert-deftest agent-repl-test-input-release-refused-text-words-each-cause-apart ()
  "Each cause of a refused release has a sentence of its own."
  (let ((texts (mapcar (lambda (arm) (agent-repl--input-release-refused-text (list :arm arm :value nil)))
                       '(:being-edited :behind-edit :cold-gate :session-refused))))
    (should (= (length (delete-dups (copy-sequence texts))) 4))
    (should-not (member "the daemon will not send that prompt now" texts))))

(ert-deftest agent-repl-test-input-release-refused-text-fails-on-an-unknown-cause ()
  "A cause the editor does not know is logged and signalled, never a generic sentence."
  (let ((logged nil))
    (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into logged)))
      (should-error (agent-repl--input-release-refused-text (list :arm :mystery :value nil))))
    (should (cl-some (lambda (m) (string-match-p "release-refused-unknown-cause .*mystery" m)) logged))))

(ert-deftest agent-repl-test-input-send-held-now-leaves-handover-refusals-to-the-dispatcher ()
  "A handover arm is not claimed, so the verbs dispatcher routes it."
  (agent-repl-test-input--with
    (agent-repl-test-input--with-release '(:error :cause (:arm :transferring-away :value (:address "a")))
      (with-current-buffer agent-repl-test-input--buffer
        (agent-repl--input-remember-sent-turn (agent-repl--ws-current-name) '(:value "t1"))
        (let ((said nil))
          (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
            (agent-repl-send-held-now))
          (should-not (cl-some (lambda (m) (string-match-p "send now:" m)) said)))))))

(ert-deftest agent-repl-test-input-control-return-with-text-leaves-the-held-prompt-held ()
  "Words in the composer and a held prompt: the words go now, and no release is asked."
  (agent-repl-test-input--with
    (agent-repl-test-input--with-release '(:success)
      (with-current-buffer agent-repl-test-input--buffer
        (insert "go now")
        (agent-repl--input-remember-sent-turn (agent-repl--ws-current-name) '(:value "t1"))
        (cl-letf (((symbol-function 'agent-repl-host-standing-ask) #'ignore))
          (agent-repl-input-control-return))
        (should-not agent-repl-test-input--release-requests)
        (should (eq (plist-get (car (last agent-repl-test-input--submitted)) :delivery) :now))))))

(ert-deftest agent-repl-test-input-control-return-from-an-empty-composer-releases-the-held-prompt ()
  "An empty composer and a held prompt: the held prompt goes now, and nothing is submitted."
  (agent-repl-test-input--with
    (agent-repl-test-input--with-release '(:success)
      (with-current-buffer agent-repl-test-input--buffer
        (agent-repl--input-remember-sent-turn (agent-repl--ws-current-name) '(:value "t1"))
        (cl-letf (((symbol-function 'agent-repl-host-standing-ask) #'ignore))
          (agent-repl-input-control-return))
        (should (= (length agent-repl-test-input--release-requests) 1))
        (should-not agent-repl-test-input--submitted)))))

(ert-deftest agent-repl-test-input-only-a-composer-send-is-remembered ()
  "A minted turn from the composer is remembered, one from a canned send is not."
  (let ((agent-repl--input-last-sent-turns (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'agent-repl--input-accepted) #'ignore)
              ((symbol-function 'agent-repl--run-send-posthooks) #'ignore))
      (agent-repl--input-on-success "w" "x" :user-sent '(:arm :turn :value (:turn (:value "c"))) nil)
      (should-not (gethash "w" agent-repl--input-last-sent-turns))
      (agent-repl--input-on-success "w" "x" :user-sent '(:arm :turn :value (:turn (:value "t"))) t)
      (should (equal (gethash "w" agent-repl--input-last-sent-turns) '(:value "t"))))))

(ert-deftest agent-repl-test-input-a-settled-card-refusal-says-so ()
  "A card that settled before the answer is refused, logged and flashed."
  (agent-repl-test-input--with-ask (agent-repl-test-input--question-ask :single-select '("a"))
    (let ((agent-repl-test-input--verb-answer
           '(:response (:arm :error :value (:cause (:arm :ask-not-standing :value nil)))))
          (warned nil))
      (cl-letf (((symbol-function 'agent-repl--emit-warn)
                 (agent-repl-test--record-into warned)))
        (agent-repl-test-input--type-digit ?1))
      (should (cl-some (lambda (m) (string-match-p "elisp.input.answer-question-refused .*:label \"a\".*ask-not-standing" m))
                       warned))
      (should (equal (agent-repl-test-input--notice) "answer: the card was already answered")))))

(ert-deftest agent-repl-test-input-answer-refusal-texts ()
  "Each refusal a numbered answer can meet has its own sentence."
  (should (equal (mapcar (lambda (arm) (agent-repl--input-answer-refusal-text (list :arm arm :value nil)))
                         '(:ask-not-standing :ask-session-ended :unserved-value :no-standing-offer :no-session :other))
                 '("the card was already answered"
                   "the question's session ended before it was answered; nothing was sent"
                   "the card no longer offers that choice"
                   "the card offers no always allow" "the workspace has no session"
                   "answer refused"))))

(ert-deftest agent-repl-test-input-an-answer-of-no-verb-fails-loudly ()
  "A numbered answer with a verb the composer has no rpc for is an error."
  (should-error (agent-repl--input-answer-choice "ws-one" '(:verb :survey :row (:value "r")))))

(ert-deftest agent-repl-test-input-digits-are-bound-to-the-numbered-answer ()
  "1-9 run the numbered answer in the composer; 0 stays an ordinary key."
  (dolist (digit (number-sequence ?1 ?9))
    (should (eq (lookup-key agent-repl-input-mode-map (string digit)) #'agent-repl-input-digit)))
  (should-not (eq (lookup-key agent-repl-input-mode-map "0") #'agent-repl-input-digit)))

(ert-deftest agent-repl-test-input-control-return-is-bound ()
  "`C-RET' runs the confirm-or-postfix command in the composer."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "C-<return>"))
              #'agent-repl-input-control-return)))

;;;; ---- Resending a selected prompt, and answering a response's branch ----

(defmacro agent-repl-test-input--with-edit-stubs (&rest body)
  "Run BODY with the composer's focus and flash recorded, as `focused' and `flashed'."
  (declare (indent 0))
  `(let (focused flashed)
     (cl-letf (((symbol-function 'agent-repl-input-focus-for-reply) (lambda (ws) (push ws focused)))
               ((symbol-function 'agent-repl--input-flash) (lambda (_ws text) (push text flashed))))
       ,@body)))

;;;; ---- Answering a response's branch ----

(ert-deftest agent-repl-test-input-compose-entry-opens-a-blank-entry ()
  "A branch click opens a blank entry answering its label, whatever the composer held."
  (dolist (case '(("an empty composer" "" "3.1 - ")
                  ("a composer ending mid-line" "my draft" "my draft\n3.1 - ")
                  ("a composer ending on a fresh line" "my draft\n" "my draft\n3.1 - ")))
    (agent-repl-test-input--focusing nil
      ;; Arrange
      (agent-repl-test-input--type (nth 1 case))
      ;; Act
      (agent-repl-input-compose-entry "ws-one" "3.1")
      ;; Assert
      (should (equal (list (car case) (agent-repl-test-input--composer-text))
                     (list (car case) (nth 2 case)))))))

(ert-deftest agent-repl-test-input-compose-entry-focuses-the-composer-in-insert-state ()
  "The composer takes the keyboard in insert state."
  (agent-repl-test-input--focusing t
    ;; Act
    (agent-repl-input-compose-entry "ws-one" "3.1")
    ;; Assert
    (should (equal (list (selected-window) insert-buffers)
                   (list composer-window (list agent-repl-test-input--buffer))))))

(ert-deftest agent-repl-test-input-compose-entry-puts-point-after-the-entry ()
  "Point stands right after `LABEL - ', in the composer's window too."
  (agent-repl-test-input--focusing t
    ;; Arrange
    (agent-repl-test-input--type "my draft")
    (with-current-buffer agent-repl-test-input--buffer (goto-char (point-min)))
    (set-window-point composer-window 1)
    ;; Act
    (agent-repl-input-compose-entry "ws-one" "3.1")
    ;; Assert
    (let ((end (with-current-buffer agent-repl-test-input--buffer (point-max))))
      (should (equal (list (window-point composer-window)
                           (with-current-buffer agent-repl-test-input--buffer (point)))
                     (list end end))))))

(ert-deftest agent-repl-test-input-compose-entry-is-recorded-at-info ()
  "Opening the entry leaves an INFO record naming the label."
  (agent-repl-test-input--focusing t
    ;; Act
    (agent-repl-input-compose-entry "ws-one" "3.1")
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "elisp.input.compose-entry ws=ws-one label=3.1" m)) infos))))

(ert-deftest agent-repl-test-input-compose-entry-without-a-composer-changes-nothing ()
  "A workspace with no composer has nothing to open an entry in: recorded at WARN."
  (agent-repl-test-input--with
    (agent-repl-test-input--with-edit-stubs
      (let (warned)
        (cl-letf (((symbol-function 'agent-repl--input-buffer) (lambda (_ws) nil))
                  ((symbol-function 'agent-repl--emit-warn)
                   (agent-repl-test--record-into warned)))
          ;; Act
          (agent-repl-input-compose-entry "ws-one" "3.1"))
        ;; Assert
        (should (and (string-match-p "elisp.input.compose-entry-no-composer ws=ws-one label=3.1" (car warned))
                     (null focused)
                     (equal (agent-repl-test-input--composer-text) "")))))))

(ert-deftest agent-repl-test-input-resend-is-nil-for-an-empty-composer ()
  "With nothing to send, RET only rolls back."
  (agent-repl-test-input--with
    ;; Act / Assert
    (should-not (agent-repl--input-resend "ws-one"))))

(ert-deftest agent-repl-test-input-resend-sends-the-composer-whole ()
  "The composer's words are resent whole."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "new words")
    ;; Act
    (let ((resend (agent-repl--input-resend "ws-one")))
      ;; Assert
      (should (equal (list (plist-get resend :raw) (plist-get (plist-get resend :edit) :arm) (plist-get resend :origin))
                     '("new words" :whole :user-sent))))))

(ert-deftest agent-repl-test-input-resend-carries-images-in-place ()
  "A composer holding an image beside its words is resent whole, images in place."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--compose "look " '("/tmp/a.png"))
    ;; Act
    (let ((edit (plist-get (agent-repl--input-resend "ws-one") :edit)))
      ;; Assert
      (should (equal (plist-get edit :arm) :whole))
      (should (equal (plist-get (plist-get (plist-get (plist-get edit :value) :said) :content) :blocks)
                     (list (agent-repl-test-input--words-block "look ")
                           (agent-repl-test-input--image-block "/tmp/a.png")))))))

(ert-deftest agent-repl-test-input-resend-refuses-a-missing-image ()
  "A composer holding an image whose file is gone resends nothing, as a send refuses."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--gone '("/tmp/gone.png"))
    (agent-repl-test-input--compose "look " '("/tmp/gone.png"))
    (let (recorded)
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into recorded)))
        ;; Act / Assert
        (should-error (agent-repl--input-resend "ws-one") :type 'user-error))
      (should (member "elisp.input.send-refused-missing-images ws=ws-one paths=(\"/tmp/gone.png\")"
                      recorded)))))

(ert-deftest agent-repl-test-input-resend-mints-a-key-each-time ()
  "Every resend carries a fresh idempotency key."
  (agent-repl-test-input--with
    ;; Arrange
    (agent-repl-test-input--type "words")
    ;; Act / Assert
    (should-not (equal (plist-get (agent-repl--input-resend "ws-one") :key)
                       (plist-get (agent-repl--input-resend "ws-one") :key)))))

(ert-deftest agent-repl-test-input-selection-return-resends-the-composer-to-a-selected-prompt ()
  "`RET' on a selected prompt with words in the composer rolls back and resends them."
  (agent-repl-test-input--with-host-selection :prompt
    ;; Arrange
    (agent-repl-test-input--type "the new words")
    (let (rolled)
      (cl-letf (((symbol-function 'agent-repl--input-rollback)
                 (lambda (ws files &optional prompt resend) (push (list ws files prompt (plist-get resend :raw)) rolled))))
        ;; Act
        (agent-repl-input-selection-return))
      ;; Assert
      (should (equal rolled '(("ws-one" :keep-files nil "the new words")))))))

(defun agent-repl-test-input--resend-of (text)
  "A whole resend of TEXT, as `agent-repl--input-resend' builds it."
  (list :raw text :said (agent-repl--input-said (list text)) :key "k-resend" :origin :user-sent
        :edit (list :arm :whole :value (list :said (agent-repl--input-said (list text))))))

(defun agent-repl-test-input--resent (answer)
  "A RollBack success whose resend answered ANSWER."
  (list :response (list :arm :success
                        :value (list :prompt (agent-repl-test-input--said) :resend answer))))

(ert-deftest agent-repl-test-input-rollback-resend-rides-the-request ()
  "A confirmed rollback with a resend sends it with its key, origin and edit."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--resent '(:arm :success :value (:arm :turn :value (:turn (:value "t2")))))
    ;; Arrange
    (agent-repl-test-input--type "new words")
    ;; Act
    (agent-repl--input-rollback "ws-one" :keep-files nil (agent-repl-test-input--resend-of "new words"))
    ;; Assert
    (should (equal (plist-get (agent-repl-test-input--roll-back-sent) :resend)
                   (list :idempotency-key "k-resend" :origin :user-sent
                         :edit (list :arm :whole :value (list :said (agent-repl--input-said (list "new words")))))))))

(ert-deftest agent-repl-test-input-rollback-resent-clears-the-composer ()
  "The resend's words left the composer, so an accepted resend leaves it empty."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--resent '(:arm :success :value (:arm :turn :value (:turn (:value "t2")))))
    ;; Arrange
    (agent-repl-test-input--type "new words")
    ;; Act
    (agent-repl--input-rollback "ws-one" :keep-files nil (agent-repl-test-input--resend-of "new words"))
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) ""))))

(ert-deftest agent-repl-test-input-rollback-refused-restores-the-resend-to-the-composer ()
  "A refused rollback sent nothing, so the composer gets its words back."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--refusal :first-prompt nil)
    ;; Arrange
    (agent-repl-test-input--type "new words")
    ;; Act
    (agent-repl--input-rollback "ws-one" :keep-files nil (agent-repl-test-input--resend-of "new words"))
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) "new words"))))

(ert-deftest agent-repl-test-input-rollback-failure-restores-the-resend-to-the-composer ()
  "A rollback the daemon never answered sent nothing, so the composer gets its words back."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (list :failure '(:kind :transport :message "gone"))
    ;; Arrange
    (agent-repl-test-input--type "new words")
    ;; Act
    (agent-repl--input-rollback "ws-one" :keep-files nil (agent-repl-test-input--resend-of "new words"))
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) "new words"))))

(ert-deftest agent-repl-test-input-rollback-resend-refused-restores-the-composer ()
  "A resend the daemon refused did not land, so the composer gets its words back."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (agent-repl-test-input--resent '(:arm :error :value (:reason (:arm :no-session :value nil))))
    ;; Arrange
    (agent-repl-test-input--type "new words")
    ;; Act
    (agent-repl--input-rollback "ws-one" :keep-files nil (agent-repl-test-input--resend-of "new words"))
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) "new words"))))

(ert-deftest agent-repl-test-input-rollback-resend-is-not-refilled-with-the-rolled-back-prompt ()
  "An accepted resend leaves the rolled-back prompt out of the composer."
  (agent-repl-test-input--with-rollback
      (agent-repl-test-input--plan-answer (agent-repl-test-input--plan)) t
      (list :response (list :arm :success
                            :value (list :prompt (agent-repl-test-input--said (agent-repl-test-input--text-block "old words"))
                                         :resend '(:arm :success :value (:arm :turn :value (:turn (:value "t2")))))))
    ;; Arrange
    (agent-repl-test-input--type "new words")
    ;; Act
    (agent-repl--input-rollback "ws-one" :keep-files nil (agent-repl-test-input--resend-of "new words"))
    ;; Assert
    (should-not (string-match-p "old words" (agent-repl-test-input--composer-text)))))

(ert-deftest agent-repl-test-input-rollback-confirm-names-a-whole-resend ()
  "The confirmation says the composer's words are sent in the prompt's place."
  (should (string-match-p "The composer's words are sent in its place."
                          (agent-repl--input-rollback-confirmation
                           (agent-repl-test-input--plan) (agent-repl-test-input--resend-of "x")))))

;;;; ---- Setting the composer's contents aside ----

(ert-deftest agent-repl-input-set-aside-erases-the-composer ()
  "Setting aside leaves the composer empty."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    ;; Act
    (with-current-buffer buf (agent-repl--input-set-aside "ws-q"))
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) ""))))

(ert-deftest agent-repl-input-set-aside-answers-the-text-with-its-properties ()
  "The answer's text keeps its text properties, so an image comes back."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert (propertize "my draft" 'agent-repl-test-mark t)))
    ;; Act
    (let ((set (with-current-buffer buf (agent-repl--input-set-aside "ws-q"))))
      ;; Assert
      (should (equal (plist-get set :text) "my draft"))
      (should (get-text-property 0 'agent-repl-test-mark (plist-get set :text))))))

(ert-deftest agent-repl-input-set-aside-answers-the-history-item-it-added ()
  "The answer's entry is the very history item the save pushed."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    ;; Act
    (let ((set (with-current-buffer buf (agent-repl--input-set-aside "ws-q"))))
      ;; Assert
      (should (eq (plist-get set :entry)
                  (car (buffer-local-value 'agent-repl--input-history buf))))
      (should (equal (plist-get set :entry) "my draft")))))

(ert-deftest agent-repl-input-set-aside-of-the-ring-head-answers-no-entry ()
  "Words already at the ring's head add no item, so no entry is answered."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf
      (setq agent-repl--input-history (list "sent before"))
      (insert "sent before"))
    ;; Act
    (let ((set (with-current-buffer buf (agent-repl--input-set-aside "ws-q"))))
      ;; Assert
      (should (equal (plist-get set :text) "sent before"))
      (should-not (plist-get set :entry))
      (should (equal (agent-repl-test-input--question-history buf) '("sent before"))))))

(ert-deftest agent-repl-input-set-aside-of-a-blank-composer-answers-nil ()
  "A blank composer has nothing to set aside, and adds no history item."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "  "))
    ;; Act / Assert
    (should-not (with-current-buffer buf (agent-repl--input-set-aside "ws-q")))
    (should-not (agent-repl-test-input--question-history buf))))

(ert-deftest agent-repl-input-set-aside-is-shared-by-every-takeover ()
  "An asked question and a highlight both set the draft aside through the helper."
  (agent-repl-test-input--with-question
    ;; Arrange
    (let (calls)
      (cl-letf (((symbol-function 'agent-repl--input-set-aside)
                 (lambda (ws) (push ws calls) nil)))
        ;; Act
        (agent-repl-input-response-question "ws-q" :asked)
        (agent-repl-input-text-highlighted "ws-q"))
      ;; Assert
      (should (equal calls '("ws-q" "ws-q"))))))

;;;; ---- A highlight in a response sets the draft aside ----

(ert-deftest agent-repl-input-a-highlight-clears-the-composer-into-history ()
  "A highlight saves the draft to history and clears the composer."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    ;; Act
    (agent-repl-input-text-highlighted "ws-q")
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) ""))
    (should (equal (agent-repl-test-input--question-history buf) '("my draft")))))

(ert-deftest agent-repl-input-a-highlight-over-an-empty-composer-sets-nothing-aside ()
  "A highlight over an empty composer keeps no draft and records it."
  (agent-repl-test-input--with-question
    (let (infos)
      (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl-input-text-highlighted "ws-q"))
      ;; Assert
      (should-not (buffer-local-value 'agent-repl--input-highlight-draft buf))
      (should (member "elisp.input.text-highlighted ws=ws-q outcome=empty draft-len=0 entry=nil" infos)))))

(ert-deftest agent-repl-input-a-second-highlight-keeps-the-reply-being-written ()
  "A highlight while a draft is aside leaves the composer's reply alone."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (agent-repl-input-text-highlighted "ws-q")
    (with-current-buffer buf (insert "why?"))
    ;; Act
    (agent-repl-input-text-highlighted "ws-q")
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) "why?"))
    (should (equal (plist-get (buffer-local-value 'agent-repl--input-highlight-draft buf) :text)
                   "my draft"))))

(ert-deftest agent-repl-input-a-highlight-with-no-composer-is-recorded ()
  "A workspace with no composer records the highlight and edits nothing."
  (let (infos)
    (cl-letf (((symbol-function 'agent-repl--input-buffer) (lambda (_ws) nil))
              ((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos)))
      ;; Act
      (agent-repl-input-text-highlighted "ws-none"))
    ;; Assert
    (should (member "elisp.input.text-highlighted ws=ws-none outcome=no-composer" infos))))

(ert-deftest agent-repl-input-an-accepted-send-puts-the-highlight-draft-back ()
  "The next accepted composer send restores the draft the highlight set aside."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (agent-repl-input-text-highlighted "ws-q")
    ;; Act
    (agent-repl--input-accepted "ws-q" "why?" :response-revising t)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) "my draft"))
    (should-not (buffer-local-value 'agent-repl--input-highlight-draft buf))))

(ert-deftest agent-repl-input-a-restored-highlight-draft-leaves-history ()
  "The restored draft's history item is taken out; the sent prompt stays."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (agent-repl-input-text-highlighted "ws-q")
    (with-current-buffer buf (agent-repl--history-push "why?"))
    ;; Act
    (agent-repl--input-restore-highlight-draft "ws-q")
    ;; Assert
    (should (equal (agent-repl-test-input--question-history buf) '("why?")))
    (should-not (buffer-local-value 'agent-repl--history-discard-entry buf))))

(ert-deftest agent-repl-input-a-restored-highlight-draft-keeps-an-older-identical-prompt ()
  "A draft already at the ring's head added no item, so no item is removed."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf
      (setq agent-repl--input-history (list "sent before"))
      (insert "sent before"))
    (agent-repl-input-text-highlighted "ws-q")
    ;; Act
    (agent-repl--input-restore-highlight-draft "ws-q")
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) "sent before"))
    (should (equal (agent-repl-test-input--question-history buf) '("sent before")))))

(ert-deftest agent-repl-input-a-busy-composer-keeps-its-words-over-the-highlight-draft ()
  "Words typed since the send stay, and the draft is let go, still in history."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (agent-repl-input-text-highlighted "ws-q")
    (with-current-buffer buf (insert "next thought"))
    ;; Act
    (let ((outcome (agent-repl--input-restore-highlight-draft "ws-q")))
      ;; Assert
      (should (eq outcome 'composer-busy))
      (should (equal (with-current-buffer buf (buffer-string)) "next thought"))
      (should (member "my draft" (agent-repl-test-input--question-history buf)))
      (should-not (buffer-local-value 'agent-repl--input-highlight-draft buf)))))

(ert-deftest agent-repl-input-a-restore-with-nothing-aside-does-nothing ()
  "With no draft set aside the composer and history are untouched."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "typing"))
    ;; Act / Assert
    (should-not (agent-repl--input-restore-highlight-draft "ws-q"))
    (should (equal (with-current-buffer buf (buffer-string)) "typing"))))

(ert-deftest agent-repl-input-a-restored-highlight-draft-is-recorded ()
  "The restoration is recorded at INFO."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (agent-repl-input-text-highlighted "ws-q")
    (let (infos)
      (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl--input-restore-highlight-draft "ws-q"))
      ;; Assert
      (should (member "elisp.input.highlight-draft ws=ws-q outcome=restored draft-len=8 entry-removed=t" infos)))))

(ert-deftest agent-repl-input-a-caller-composed-accept-keeps-the-highlight-draft-aside ()
  "Only a composer send restores the draft: a canned send leaves it aside."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (agent-repl-input-text-highlighted "ws-q")
    ;; Act
    (agent-repl--input-accepted "ws-q" "/canned" :turn nil)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) ""))
    (should (buffer-local-value 'agent-repl--input-highlight-draft buf))))

;;;; ---- A question about a final response ----

(defmacro agent-repl-test-input--with-question (&rest body)
  "Run BODY with a real composer `ws-q' and real history, focus recorded.
Inside BODY, `buf' is the composer and `focused' lists each workspace
the composer took the keyboard for."
  (declare (indent 0))
  `(agent-repl-test-input--with-composers '("ws-q")
     (let ((buf (cdr (assoc "ws-q" composers)))
           (focused nil))
       (cl-letf (((symbol-function 'agent-repl-input-focus-for-reply)
                  (lambda (ws) (push ws focused) nil)))
         ,@body))))

(defun agent-repl-test-input--question-history (buf)
  "BUF's history ring, newest first, as plain strings."
  (mapcar #'substring-no-properties (buffer-local-value 'agent-repl--input-history buf)))

(ert-deftest agent-repl-input-a-question-sets-the-draft-aside-into-history ()
  "An asked question saves the draft to history and clears the composer."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    ;; Act
    (agent-repl-input-response-question "ws-q" :asked)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) ""))
    (should (equal (car (agent-repl-test-input--question-history buf)) "my draft"))
    (should (agent-repl--input-question-standing-p "ws-q"))))

(ert-deftest agent-repl-input-a-question-takes-the-keyboard ()
  "An asked question puts the keyboard in the composer."
  (agent-repl-test-input--with-question
    ;; Act
    (agent-repl-input-response-question "ws-q" :asked)
    ;; Assert
    (should (equal focused '("ws-q")))))

(ert-deftest agent-repl-input-withdrawing-the-question-puts-the-draft-back ()
  "A withdrawn question restores the draft it set aside."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (agent-repl-input-response-question "ws-q" :asked)
    (with-current-buffer buf (insert "half a question"))
    ;; Act
    (agent-repl-input-response-question "ws-q" :withdrawn)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) "my draft"))
    (should (member "half a question" (agent-repl-test-input--question-history buf)))
    (should-not (agent-repl--input-question-standing-p "ws-q"))))

(ert-deftest agent-repl-input-withdrawing-a-question-with-no-draft-leaves-the-composer-empty ()
  "A question asked over an empty composer restores nothing."
  (agent-repl-test-input--with-question
    ;; Arrange
    (agent-repl-input-response-question "ws-q" :asked)
    (with-current-buffer buf (insert "why?"))
    ;; Act
    (agent-repl-input-response-question "ws-q" :withdrawn)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) ""))))

(ert-deftest agent-repl-input-a-moved-question-keeps-the-composer-and-the-draft ()
  "A question moving to another response edits nothing."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (agent-repl-input-response-question "ws-q" :asked)
    (with-current-buffer buf (insert "why?"))
    ;; Act
    (agent-repl-input-response-question "ws-q" :moved)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) "why?"))
    (should (equal (buffer-local-value 'agent-repl--input-question-draft buf) "my draft"))))

(ert-deftest agent-repl-input-a-taken-question-lets-the-draft-go ()
  "A sent question lets the set-aside draft go, untouched in history."
  (agent-repl-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (agent-repl-input-response-question "ws-q" :asked)
    (setq focused nil)
    ;; Act
    (agent-repl-input-response-question "ws-q" :taken)
    ;; Assert
    (should-not (buffer-local-value 'agent-repl--input-question-draft buf))
    (should-not (agent-repl--input-question-standing-p "ws-q"))
    (should (equal (car (agent-repl-test-input--question-history buf)) "my draft"))
    (should-not focused)))

(ert-deftest agent-repl-input-a-question-with-no-composer-is-recorded ()
  "A workspace with no composer records the change and edits nothing."
  (let (warns)
    (cl-letf (((symbol-function 'agent-repl--input-buffer) (lambda (_ws) nil))
              ((symbol-function 'agent-repl--emit-warn) (agent-repl-test--record-into warns)))
      ;; Act
      (agent-repl-input-response-question "ws-none" :asked))
    ;; Assert
    (should (member "elisp.input.response-question-no-composer ws=ws-none change=:asked" warns))))

(ert-deftest agent-repl-input-an-unknown-question-change-is-fatal ()
  "A change this composer does not know is a broken decoder."
  (let (fatals)
    (cl-letf (((symbol-function 'agent-repl--emit-fatal)
               (lambda (ws fmt &rest args) (push (agent-repl-log-site-render fmt args) fatals)
                 (error "fatal %s" ws))))
      ;; Act / Assert
      (should-error (agent-repl-input-response-question "ws-q" :sideways))
      (should (equal fatals '("elisp.input.response-question-unknown-change ws=ws-q change=:sideways"))))))

(defconst agent-repl-test-input--question-sent-answer
  '(:response (:arm :success
               :value (:arm :question-sent :value (:row (:value "row-1") :recipient "main (doom)")))))

(ert-deftest agent-repl-input-a-sent-question-is-accepted-and-said ()
  "A `question_sent' answer clears the composer and names the recipient."
  (agent-repl-test-input--with
    ;; Arrange
    (setq agent-repl-test-input--answer agent-repl-test-input--question-sent-answer)
    (agent-repl-test-input--type "why?")
    ;; Act
    (agent-repl--send :user-sent)
    ;; Assert
    (should (equal (agent-repl-test-input--composer-text) ""))
    (should (member "[agent-repl] Asked main (doom)…" agent-repl-test-input--messages))))

;;;; ---- agent-repl--input-string-parts --------------------------------------

(defun agent-repl-test-input--marked (path)
  "Return the one image-marker character for the PNG at PATH."
  (propertize "￼" agent-repl--input-image-marker-property
              (list :path path :media-type "image/png")))

(ert-deftest agent-repl-input-string-parts-reads-words-alone ()
  "Text with no marker is one part, its words without properties."
  (should (equal (agent-repl--input-string-parts (propertize "fix it" 'face 'bold))
                 '("fix it"))))

(ert-deftest agent-repl-input-string-parts-reads-an-empty-text-as-nothing ()
  "An empty text has no parts."
  (should (equal (agent-repl--input-string-parts "") nil)))

(ert-deftest agent-repl-input-string-parts-reads-images-in-place ()
  "Each marker is its image, in its place among the words."
  (should (equal (agent-repl--input-string-parts
                  (concat "look " (agent-repl-test-input--marked "/a.png") " and"))
                 '("look " (:path "/a.png" :media-type "image/png") " and"))))

(ert-deftest agent-repl-input-string-parts-reads-two-like-markers-as-two-images ()
  "Two adjacent markers carrying the same plist are two images."
  (let ((marker (agent-repl-test-input--marked "/a.png")))
    (should (equal (agent-repl--input-string-parts (concat marker marker))
                   '((:path "/a.png" :media-type "image/png")
                     (:path "/a.png" :media-type "image/png"))))))

(ert-deftest agent-repl-input-parts-reads-the-composer-through-string-parts ()
  "The composer's reader is the string reader over the buffer's text."
  (with-temp-buffer
    (insert "look " (agent-repl-test-input--marked "/a.png"))
    (let ((read-text nil))
      (cl-letf* ((string-parts (symbol-function 'agent-repl--input-string-parts))
                 ((symbol-function 'agent-repl--input-string-parts)
                  (lambda (text) (setq read-text text) (funcall string-parts text))))
        (should (equal (agent-repl--input-parts)
                       '("look " (:path "/a.png" :media-type "image/png"))))
        (should (equal-including-properties read-text (buffer-string)))))))

;;;; ---- `M-s-RET': update the response the entries answer ---------------

(ert-deftest agent-repl-test-input-update-response-asks-for-the-update-delivery ()
  "`agent-repl-send-update-response' submits the composer as a user send asking
for the `:update-response' delivery."
  (agent-repl-test-input--with
    (with-current-buffer agent-repl-test-input--buffer
      (insert "1.1 - say more")
      ;; Act
      (agent-repl-send-update-response)
      ;; Assert
      (let ((request (car agent-repl-test-input--submitted)))
        (should (eq (plist-get request :delivery) :update-response))
        (should (eq (plist-get request :origin) :user-sent))))))

(ert-deftest agent-repl-test-input-update-response-is-bound-to-meta-super-return ()
  "`M-s-RET' in the composer updates the response."
  (should (eq (lookup-key agent-repl-input-mode-map (kbd "M-s-<return>"))
              #'agent-repl-send-update-response)))

(ert-deftest agent-repl-test-input-update-response-refusal-keeps-the-text ()
  "A refused update restores the composer so the entries can be corrected."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :update-response-refused
                                                    :value (:detail "the prompt has no entry"))))))
    (agent-repl-test-input--type "just words")
    (agent-repl-send-update-response)
    (should (equal (agent-repl-test-input--composer-text) "just words"))))

(ert-deftest agent-repl-test-input-update-response-refusal-is-not-queued ()
  "A re-drive would meet the same refusal, so nothing is held."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :update-response-refused
                                                    :value (:detail "no entry"))))))
    (agent-repl-test-input--type "just words")
    (agent-repl-send-update-response)
    (should-not agent-repl-test-input--queued)))

(ert-deftest agent-repl-test-input-update-response-refusal-says-the-daemons-reason ()
  "The echo names the daemon's detail, and the refusal is recorded at INFO."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :update-response-refused
                                                    :value (:detail "the prompt has no entry"))))))
    (agent-repl-test-input--type "just words")
    (agent-repl-test-input--capturing-rungs
      (agent-repl-send-update-response)
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--info "elisp.input.refused-update-response"))
      (should-not (agent-repl-test-input--rung-has-p
                   agent-repl-test-input--error "elisp.input.unknown-error-arm")))
    (should (seq-some (lambda (m) (string-match-p "response not updated (the prompt has no entry)" m))
                      agent-repl-test-input--messages))))

(ert-deftest agent-repl-test-input-update-response-transport-failure-is-not-held ()
  "An update is about the response as it stands now: it is never written to
the held-prompt ingress, and the person is told it was not sent."
  (agent-repl-test-input--with
    (setq agent-repl-test-input--answer '(:failure (:kind :transport :message "gone")))
    (agent-repl-test-input--type "1.1 - more")
    (agent-repl-test-input--capturing-rungs
      (agent-repl-send-update-response)
      (should (agent-repl-test-input--rung-has-p
               agent-repl-test-input--error "elisp.input.update-response-transport-failure")))
    (should-not agent-repl-test-input--queued)
    (should (seq-some (lambda (m) (string-match-p "not held" m)) agent-repl-test-input--messages))))
