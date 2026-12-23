;;; test-input.el --- ERT tests for Zettel input.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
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

(defvar zettel-workspace-test-input--submitted nil
  "SubmitPrompt requests received, oldest first.")

(defvar zettel-workspace-test-input--refusals nil
  "Handover refusals handed to host.el, as (WS ARM-PLIST).")

(defvar zettel-workspace-test-input--held-deliveries nil
  "The delivery each held-prompt ingress write carried, newest first.")

(defvar zettel-workspace-test-input--queued nil
  "Prompts written to the held-prompt ingress, as (WS SAID ORIGIN KEY).")

(defvar zettel-workspace-test-input--hold-error nil
  "When non-nil, the stubbed ingress write signals this error.")

(defvar zettel-workspace-test-input--messages nil
  "Strings passed to `message' during a test.")

(defvar zettel-workspace-test-input--interactions nil
  "Every interaction the composer reported, newest first, as (WS KIND).")

(defvar zettel-workspace-test-input--retries nil
  "Workspaces an empty send asked for the vendor-error retry now, newest first.")

(defvar zettel-workspace-test-input--notices nil
  "Notices the composer handed its page, newest first.")

(defvar zettel-workspace-test-input--answer nil
  "The scripted answer: `(:response PLIST)' or `(:failure PLIST)'.")

(defvar zettel-workspace-test-input--gate :open
  "The composer gate the stubbed host reports.")

(defvar zettel-workspace-test-input--buffer nil
  "The composer buffer for the workspace under test.")

(defconst zettel-workspace-test-input--ref '(:id "ws-id-1" :dir "/tmp/zettel-workspace-test/ws-1")
  "The decoded `WorkspaceRef' production must echo verbatim.")

(defun zettel-workspace-test-input--turn-answer (&optional id)
  "Return a scripted minted-turn success."
  (list :response (list :arm :success
                        :value (list :arm :turn
                                     :value (list :turn (list :value (or id "turn-1")))))))

(defvar zettel-workspace-test-input--gone nil
  "Image paths whose files the current test says are gone.")

(defmacro zettel-workspace-test-input--with (&rest body)
  "Run BODY against a live composer buffer with the wire stubbed.
The buffer is a real `zettel-workspace-input-mode' buffer, because the
images in its text are buffer state and a fake would not exercise them.
The notices it hands its page are captured in
`zettel-workspace-test-input--notices'."
  (declare (indent 0))
  `(let ((zettel-workspace-test-input--submitted nil)
         (zettel-workspace-test-input--gone nil)
         (zettel-workspace-test-input--queued nil)
         (zettel-workspace-test-input--held-deliveries nil)
         (zettel-workspace-test-input--hold-error nil)
         (zettel-workspace-test-input--refusals nil)
         (zettel-workspace-test-input--messages nil)
         (zettel-workspace-test-input--retries nil)
         (zettel-workspace-test-input--interactions nil)
         ;; NO COMMAND RUNS around a test's own edits, whatever ran the
         ;; suite, so the composer's typing hook reports only where a test
         ;; binds `this-command' itself (`zettel-workspace--input-typed-on-change').
         (this-command nil)
         (zettel-workspace-test-input--notices nil)
         (zettel-workspace-test-input--answer (zettel-workspace-test-input--turn-answer))
         (zettel-workspace-test-input--gate :open)
         (zettel-workspace-test-input--buffer nil))
     (unwind-protect
         (progn
           (setq zettel-workspace-test-input--buffer
                 (generate-new-buffer " *zettel-workspace-test-composer*"))
           (with-current-buffer zettel-workspace-test-input--buffer
             (zettel-workspace-input-mode)
             (setq-local zettel-workspace--owning-workspace "ws-one"))
           (cl-letf* (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-one"))
                      ;; The page the composer's notices go to.
                      ((symbol-function 'zettel-workspace-webhost-show-editor-notice)
                       (lambda (_ws text) (push text zettel-workspace-test-input--notices) t))
                      ;; Images name files no test writes: each is present
                      ;; unless a test says its file is gone.
                      ((symbol-function 'zettel-workspace--input-image-present-p)
                       (lambda (path) (not (member path zettel-workspace-test-input--gone))))
                      ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () "ws-one"))
                      ((symbol-function 'zettel-workspace--ws-get)
                       (lambda (_ws key)
                         (pcase key
                           (:input-buffer zettel-workspace-test-input--buffer)
                           (:project-dir "/tmp/zettel-workspace-test/ws-1")
                           (_ nil))))
                      ((symbol-function 'zettel-workspace--ws-log-routable-p)
                       (lambda (ws) (and (stringp ws)
                                         (not (member ws '("main" "none"))))))
                      ((symbol-function 'zettel-workspace--workspace-log-identity)
                       (lambda (ws)
                         (list :project-dir (format "/tmp/zettel-workspace-test/%s" ws)
                               :workspace-id (format "id-%s" ws))))
                      ((symbol-function 'zettel-workspace-host-ref)
                       (lambda (_ws) zettel-workspace-test-input--ref))
                      ((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) 'test-conn))
                      ((symbol-function 'zettel-workspace-link-primary) (lambda () 'test-conn))
                      ((symbol-function 'zettel-workspace-host-composer-gate)
                       (lambda (_ws) zettel-workspace-test-input--gate))
                      ((symbol-function 'zettel-workspace--history-push) (lambda (&optional _t) nil))
                      ((symbol-function 'zettel-workspace--history-reset) (lambda () nil))
                      ((symbol-function 'zettel-workspace--history-save) (lambda (_ws) nil))
                      ((symbol-function 'zettel-workspace--kickoff-prompt-summary)
                       (lambda (_ws _raw) nil))
                      ((symbol-function 'zettel-workspace-host-handle-refusal)
                       (lambda (ws arm)
                         (push (list ws arm) zettel-workspace-test-input--refusals)))
                      ((symbol-function 'zettel-workspace-held-ingress-write)
                       (lambda (ws said origin key &optional delivery)
                         (when zettel-workspace-test-input--hold-error
                           (signal (car zettel-workspace-test-input--hold-error)
                                   (cdr zettel-workspace-test-input--hold-error)))
                         (push (list ws said origin key)
                               zettel-workspace-test-input--queued)
                         (push delivery zettel-workspace-test-input--held-deliveries)
                         (format "/state/held-prompts/held_x_%s.json" key)))
                      ((symbol-function 'run-at-time) (lambda (&rest _) nil))
                      ((symbol-function 'zettel-workspace--register-timer)
                       (lambda (_key timer) timer))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (if args (apply #'format fmt args) fmt)
                               zettel-workspace-test-input--messages)
                         nil))
                      ((symbol-function 'zettel-workspace-verb-retry-vendor-error)
                       (lambda (ws) (push ws zettel-workspace-test-input--retries)))
                      ((symbol-function 'zettel-workspace-host-report-interaction)
                       (lambda (ws kind) (push (list ws kind) zettel-workspace-test-input--interactions)))
                      ((symbol-function 'zettel-workspace-rpc-submit-prompt)
                       (lambda (_conn request &rest keys)
                         (push request zettel-workspace-test-input--submitted)
                         (let ((failure (plist-get zettel-workspace-test-input--answer :failure)))
                           (if failure
                               (funcall (plist-get keys :on-failure) failure)
                             (funcall (plist-get keys :on-response)
                                      (plist-get zettel-workspace-test-input--answer
                                                 :response)))))))
             ,@body))
       (when (buffer-live-p zettel-workspace-test-input--buffer)
         (kill-buffer zettel-workspace-test-input--buffer)))))

(defun zettel-workspace-test-input--type (text)
  "Put TEXT into the composer buffer."
  (with-current-buffer zettel-workspace-test-input--buffer
    (erase-buffer)
    (insert text)))

(defun zettel-workspace-test-input--composer-text ()
  "Return the composer buffer's current contents."
  (with-current-buffer zettel-workspace-test-input--buffer (buffer-string)))

(defun zettel-workspace-test-input--request ()
  "Return the single recorded SubmitPrompt request."
  (car zettel-workspace-test-input--submitted))

(defun zettel-workspace-test-input--blocks ()
  "Return the recorded request's `UserSaid' content blocks."
  (plist-get (plist-get (plist-get (zettel-workspace-test-input--request) :said) :content)
             :blocks))

;;;; ---- Whose text was sent (audit-3 #51) ----

;; THE COMPOSER DOES NOT GROW WITH ITS TEXT: an edit resizes nothing.

(ert-deftest zettel-workspace-input-an-edit-does-not-resize-the-composer ()
  "The composer carries no fit hook, and an edit leaves its window's height alone."
  (zettel-workspace-test-input--with
    (let ((wconf (current-window-configuration)))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) zettel-workspace-test-input--buffer)
            (let ((before (window-total-height (selected-window))))
              (with-current-buffer zettel-workspace-test-input--buffer
                (should-not (memq 'zettel-workspace--input-fit-on-change after-change-functions))
                (insert (make-string 400 ?\n)))
              (should (= before (window-total-height (selected-window))))))
        (set-window-configuration wconf)))))

(ert-deftest zettel-workspace-input-a-composer-send-clears-the-composer ()
  "The words that went out came out of here, so here is emptied."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) ""))))

(ert-deftest zettel-workspace-input-a-composer-send-stamps-the-prompted-time ()
  "A from-composer send records when the user prompted the workspace."
  (zettel-workspace-test-input--with
    (let ((puts nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-put)
                 (lambda (ws key val) (push (list ws key val) puts))))
        (zettel-workspace-test-input--type "my draft")
        (zettel-workspace--send :user-sent))
      (let ((stamp (seq-find (lambda (p) (eq (nth 1 p) :composer-prompted-at)) puts)))
        (should stamp)
        (should (equal (car stamp) "ws-one"))
        (should (floatp (nth 2 stamp)))))))

(ert-deftest zettel-workspace-input-an-explicit-text-send-does-not-stamp-the-prompted-time ()
  "A canned command is not the user prompting from the composer."
  (zettel-workspace-test-input--with
    (let ((puts nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-put)
                 (lambda (ws key val) (push (list ws key val) puts))))
        (zettel-workspace--send :command-update-pr "update the pr"))
      (should-not (seq-find (lambda (p) (eq (nth 1 p) :composer-prompted-at)) puts)))))

(ert-deftest zettel-workspace-input-a-user-send-reports-the-interaction ()
  "A prompt the user sends is their interaction with the workspace."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (equal zettel-workspace-test-input--interactions '(("ws-one" :composer-typed))))))

(ert-deftest zettel-workspace-input-a-canned-send-reports-the-interaction ()
  "A canned command the user runs is a prompt they sent, so it reports too."
  (zettel-workspace-test-input--with
    ;; Act
    (zettel-workspace--send :command-update-pr "update the pr")
    ;; Assert
    (should (equal zettel-workspace-test-input--interactions '(("ws-one" :composer-typed))))))

(ert-deftest zettel-workspace-input-a-queue-drain-reports-no-interaction ()
  "A deferred prompt's drain is not the user writing now, so it reports nothing."
  (zettel-workspace-test-input--with
    ;; Act
    (zettel-workspace--send zettel-workspace--prompt-queue-drain-origin "written earlier")
    ;; Assert
    (should-not zettel-workspace-test-input--interactions)))

(ert-deftest zettel-workspace-input-an-empty-send-reports-no-interaction ()
  "An empty composer sends nothing, so it reports nothing."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "   ")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not zettel-workspace-test-input--interactions)))

(ert-deftest zettel-workspace-input-an-edit-under-a-command-reports-the-interaction ()
  "An edit the user's command makes in the composer is their typing."
  (zettel-workspace-test-input--with
    ;; Act
    (with-current-buffer zettel-workspace-test-input--buffer
      (let ((this-command 'self-insert-command))
        (insert "a")))
    ;; Assert
    (should (equal zettel-workspace-test-input--interactions '(("ws-one" :composer-typed))))))

(ert-deftest zettel-workspace-input-an-edit-under-no-command-reports-nothing ()
  "Text the editor inserts by itself, under no command, is no interaction."
  (zettel-workspace-test-input--with
    ;; Act
    (with-current-buffer zettel-workspace-test-input--buffer
      (let ((this-command nil))
        (insert "a restored draft")))
    ;; Assert
    (should-not zettel-workspace-test-input--interactions)))

(ert-deftest zettel-workspace-input-an-explicit-text-send-keeps-the-draft ()
  "A canned command composed its own words and must not eat an unrelated draft."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    ;; Act
    (zettel-workspace--send :command-update-pr "update the pr")
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) "my draft"))))

(ert-deftest zettel-workspace-input-an-explicit-text-send-still-sends-its-own-text ()
  "The draft is untouched precisely because it was never what went out."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    ;; Act
    (zettel-workspace--send :command-update-pr "update the pr")
    ;; Assert
    (should (equal (plist-get (plist-get (car (zettel-workspace-test-input--blocks)) :value) :text)
                   "update the pr"))))

(ert-deftest zettel-workspace-input-an-explicit-text-send-still-pushes-history ()
  "The ring records what was SENT, and a canned prompt was sent."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    (let ((pushed nil))
      (cl-letf (((symbol-function 'zettel-workspace--history-push)
                 (lambda (&optional text) (push text pushed))))
        ;; Act
        (zettel-workspace--send :command-update-pr "update the pr"))
      ;; Assert
      (should (equal pushed '("update the pr"))))))

(ert-deftest zettel-workspace-input-an-explicit-text-send-does-not-reset-history-position ()
  "A surviving draft keeps whatever navigation state it had."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    (let ((reset 0))
      (cl-letf (((symbol-function 'zettel-workspace--history-reset)
                 (lambda () (cl-incf reset))))
        ;; Act
        (zettel-workspace--send :command-update-pr "update the pr"))
      ;; Assert
      (should (equal reset 0)))))

(ert-deftest zettel-workspace-input-an-explicit-text-send-leaves-the-draft-images ()
  "A caller-composed prompt never carried the draft's images, so they stay."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--compose "my draft" '("/tmp/a.png"))
    ;; Act
    (zettel-workspace--send :command-update-pr "update the pr")
    ;; Assert
    (should (equal (zettel-workspace-test-input--blocks)
                   (list (zettel-workspace-test-input--words-block "update the pr"))))
    (should (equal (length (zettel-workspace-input-attachments "ws-one")) 1))))

(ert-deftest zettel-workspace-input-a-command-panel-answer-to-an-explicit-send-keeps-the-draft ()
  "Every accepted arm follows the same rule, not just the minted turn."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    (setq zettel-workspace-test-input--answer
          (list :response (list :arm :success
                                :value (list :arm :command-panel :value nil))))
    ;; Act
    (zettel-workspace--send :command-update-pr "update the pr")
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) "my draft"))))

;;;; ---- The optimistic clear (owner ruling) ----

(ert-deftest zettel-workspace-input-a-composer-send-clears-before-the-daemon-answers ()
  "A from-buffer submit erases the composer at dispatch, not on the ack."
  (zettel-workspace-test-input--with
    ;; Arrange -- the wire records the request but NEVER answers.
    (zettel-workspace-test-input--type "my draft")
    (cl-letf (((symbol-function 'zettel-workspace-rpc-submit-prompt)
               (lambda (_conn request &rest _keys)
                 (push request zettel-workspace-test-input--submitted))))
      ;; Act
      (zettel-workspace--send :user-sent)
      ;; Assert -- cleared even though no callback ever fired.
      (should (equal (zettel-workspace-test-input--composer-text) "")))))

(ert-deftest zettel-workspace-input-a-composer-send-pushes-history-before-the-daemon-answers ()
  "A from-buffer submit records RAW at dispatch, not on the ack."
  (zettel-workspace-test-input--with
    ;; Arrange -- capture pushes; the wire never answers.
    (zettel-workspace-test-input--type "my draft")
    (let ((pushed nil))
      (cl-letf (((symbol-function 'zettel-workspace--history-push)
                 (lambda (&optional text) (push text pushed)))
                ((symbol-function 'zettel-workspace-rpc-submit-prompt)
                 (lambda (_conn request &rest _keys)
                   (push request zettel-workspace-test-input--submitted))))
        ;; Act
        (zettel-workspace--send :user-sent))
      ;; Assert -- RAW is on the ring before any response.
      (should (equal pushed '("my draft"))))))

(ert-deftest zettel-workspace-input-a-composer-send-success-ack-does-not-double-push-history ()
  "The optimistic clear already recorded RAW, so the success ack must not re-push."
  (zettel-workspace-test-input--with
    ;; Arrange -- the default answer is a minted-turn success.
    (zettel-workspace-test-input--type "my draft")
    (let ((pushed nil))
      (cl-letf (((symbol-function 'zettel-workspace--history-push)
                 (lambda (&optional text) (push text pushed))))
        ;; Act -- dispatch AND the synchronous success ack both run.
        (zettel-workspace--send :user-sent))
      ;; Assert -- exactly one push across the whole submission.
      (should (equal pushed '("my draft"))))))

(ert-deftest zettel-workspace-input-a-composer-send-success-ack-does-not-error-on-empty-composer ()
  "The success ack runs against an already-emptied composer without erroring."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    ;; Act -- dispatch clears; the synchronous success ack follows.
    (zettel-workspace--send :user-sent)
    ;; Assert -- still empty, no error was raised reaching this point.
    (should (equal (zettel-workspace-test-input--composer-text) ""))))

(ert-deftest zettel-workspace-input-a-composer-send-transport-failure-holds-the-said ()
  "The erased draft is not lost: the held-prompt ingress carries the said."
  (zettel-workspace-test-input--with
    ;; Arrange -- the wire fails.
    (zettel-workspace-test-input--type "my draft")
    (setq zettel-workspace-test-input--answer
          (list :failure (list :kind :transport :message "no daemon")))
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert -- one held entry carrying the full said.
    (should (equal (length zettel-workspace-test-input--queued) 1))
    (pcase-let ((`(,_ws ,said ,_origin ,_key)
                 (car zettel-workspace-test-input--queued)))
      (should (equal (plist-get (plist-get (car (plist-get (plist-get said :content) :blocks))
                                           :value)
                                :text)
                     "my draft")))))

(ert-deftest zettel-workspace-input-a-canned-send-does-not-erase-the-draft-before-the-ack ()
  "A canned command never clears the composer optimistically (audit-3 #51 guard)."
  (zettel-workspace-test-input--with
    ;; Arrange -- an unrelated draft; the wire never answers.
    (zettel-workspace-test-input--type "my draft")
    (cl-letf (((symbol-function 'zettel-workspace-rpc-submit-prompt)
               (lambda (_conn request &rest _keys)
                 (push request zettel-workspace-test-input--submitted))))
      ;; Act
      (zettel-workspace--send :command-update-pr "update the pr")
      ;; Assert -- the draft survives dispatch untouched.
      (should (equal (zettel-workspace-test-input--composer-text) "my draft")))))

(ert-deftest zettel-workspace-input-a-whitespace-only-send-does-not-clear-or-record ()
  "An empty submission clears nothing and records nothing -- there was no prompt."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "   \n\t ")
    (let ((pushed nil))
      (cl-letf (((symbol-function 'zettel-workspace--history-push)
                 (lambda (&optional text) (push text pushed))))
        ;; Act
        (should-not (zettel-workspace--send :user-sent)))
      ;; Assert -- composer intact, nothing pushed.
      (should (equal (zettel-workspace-test-input--composer-text) "   \n\t "))
      (should (null pushed)))))

;;;; ---- The uuid ----

(ert-deftest zettel-workspace-input-uuid-has-the-rfc-4122-shape ()
  "The idempotency key is a canonical 8-4-4-4-12 hex UUID."
  (should (string-match-p
           "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{12\\}\\'"
           (zettel-workspace--uuid))))

(ert-deftest zettel-workspace-input-uuid-states-version-4 ()
  "The version nibble is 4: the key is a random UUID, and says so."
  (should (eq (aref (zettel-workspace--uuid) 14) ?4)))

(ert-deftest zettel-workspace-input-uuid-states-the-rfc-variant ()
  "The variant nibble is one of 8/9/a/b, as RFC 4122 requires."
  (should (memq (aref (zettel-workspace--uuid) 19) '(?8 ?9 ?a ?b))))

(ert-deftest zettel-workspace-input-uuid-is-fresh-each-call ()
  "A retried request must not reuse a key, so each call mints a new one."
  (should-not (equal (zettel-workspace--uuid) (zettel-workspace--uuid))))

;;;; ---- The gate: one test per arm of the fixed vocabulary ----

(ert-deftest zettel-workspace-input-gate-open-sends ()
  "An open composer submits."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--gate :open)
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (zettel-workspace-test-input--request))))

(ert-deftest zettel-workspace-input-gate-merging-refuses ()
  "A merge owns the session: the submission is refused and no rpc is sent."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--gate :merging)
    (zettel-workspace-test-input--type "hello")
    (should-error (zettel-workspace--send :user-sent) :type 'user-error)
    (should-not zettel-workspace-test-input--submitted)))

(ert-deftest zettel-workspace-input-gate-merging-keeps-the-text ()
  "A gate refusal costs the user nothing they wrote."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--gate :merging)
    (zettel-workspace-test-input--type "hello")
    (ignore-errors (zettel-workspace--send :user-sent))
    (should (equal (zettel-workspace-test-input--composer-text) "hello"))))

(ert-deftest zettel-workspace-input-gate-merging-draws-its-own-message ()
  "The merging refusal draws the arm's fixed message, not a composed one."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--gate :merging)
    (zettel-workspace-test-input--type "hello")
    (should (equal (cdr (should-error (zettel-workspace--send :user-sent) :type 'user-error))
                   '("composer closed: a merge owns this session")))))

(ert-deftest zettel-workspace-input-gate-draining-refuses ()
  "A draining daemon closes the composer."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--gate :draining)
    (zettel-workspace-test-input--type "hello")
    (should (equal (cdr (should-error (zettel-workspace--send :user-sent) :type 'user-error))
                   '("composer closed: daemon draining")))
    (should-not zettel-workspace-test-input--submitted)))

(ert-deftest zettel-workspace-input-gate-restarting-refuses ()
  "A restarting session closes the composer."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--gate :restarting)
    (zettel-workspace-test-input--type "hello")
    (should (equal (cdr (should-error (zettel-workspace--send :user-sent) :type 'user-error))
                   '("composer closed: restarting")))
    (should-not zettel-workspace-test-input--submitted)))

(ert-deftest zettel-workspace-input-gate-no-session-sends ()
  "SubmitPrompt has no precondition: the daemon starts the session."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--gate :no-session)
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (zettel-workspace-test-input--request))))

(ert-deftest zettel-workspace-input-gate-terminal-sends ()
  "A terminal session simply submits: the daemon revives it implicitly."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--gate :terminal)
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (zettel-workspace-test-input--request))))

(ert-deftest zettel-workspace-input-gate-unknown-sends ()
  "With no host push yet the daemon is still the authority: it submits."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--gate :unknown)
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (zettel-workspace-test-input--request))))

;;;; ---- The request's required fields ----

(ert-deftest zettel-workspace-input-submit-echoes-the-workspace-ref ()
  "The workspace ref is REQUIRED and travels verbatim, never rebuilt."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (equal (plist-get (zettel-workspace-test-input--request) :workspace)
                   zettel-workspace-test-input--ref))))

(ert-deftest zettel-workspace-input-submit-carries-an-idempotency-key ()
  "Every submission carries a key so a retry is not a second turn."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (stringp (plist-get (zettel-workspace-test-input--request) :idempotency-key)))))

(ert-deftest zettel-workspace-input-submit-correlates-the-request-and-response ()
  "SubmitPrompt logs use the wire idempotency key as their request id."
  (zettel-workspace-test-input--with
    ;; Arrange
    (let (seen)
      (cl-letf (((symbol-function 'zettel-workspace--emit-log-record)
                 (lambda (_ws _level _verbosity fmt _args &rest _)
                   (push (list (zettel-workspace-log-site-template fmt)
                               zettel-workspace--log-context-workspace
                               zettel-workspace--log-context-request-id)
                         seen))))
        ;; Act
        (zettel-workspace--input-submit
         "ws-one" (list :content (list :blocks nil))
         :user-sent "hello" "request-1" t)
        ;; Assert
        (should (> (length seen) 1))
        (should (cl-every (lambda (entry)
                            (and (equal (nth 1 entry) "ws-one")
                                 (equal (nth 2 entry) "request-1")))
                          seen))))))

(ert-deftest zettel-workspace-input-submit-carries-the-text-block ()
  "The composed text travels as one TextBlock."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--blocks)
                   (list (list :arm :text :value (list :text "hello")))))))

(ert-deftest zettel-workspace-input-submit-refuses-without-a-ref ()
  "A workspace with no daemon identity cannot be submitted for at all."
  (zettel-workspace-test-input--with
    (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
      (zettel-workspace-test-input--type "hello")
      (should-error (zettel-workspace--send :user-sent))
      (should-not zettel-workspace-test-input--submitted))))

(ert-deftest zettel-workspace-input-refuses-an-origin-outside-the-vocabulary ()
  "The origin vocabulary is closed: an unknown value never reaches the wire."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (should-error (zettel-workspace--send :not-a-real-origin))
    (should-not zettel-workspace-test-input--submitted)))

(ert-deftest zettel-workspace-input-refuses-the-unspecified-origin ()
  "UNSPECIFIED has no elisp spelling to reach for by accident."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (should-error (zettel-workspace--send :unspecified))
    (should-not zettel-workspace-test-input--submitted)))

;;;; ---- Empty input ----

(ert-deftest zettel-workspace-input-empty-buffer-sends-nothing ()
  "RET on an empty composer dispatches nothing."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "")
    (should-not (zettel-workspace--send :user-sent))
    (should-not zettel-workspace-test-input--submitted)))

(ert-deftest zettel-workspace-input-whitespace-only-sends-nothing ()
  "Whitespace is not something to say."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "   \n\t ")
    (should-not (zettel-workspace--send :user-sent))
    (should-not zettel-workspace-test-input--submitted)))

;;;; ---- RET in an empty composer retries a failed turn now ----

(ert-deftest zettel-workspace-input-empty-composer-send-asks-for-the-retry-now ()
  "RET on an empty composer asks the workspace's shim for its retry now."
  (zettel-workspace-test-input--with
    ;; Arrange.
    (zettel-workspace-test-input--type "")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal zettel-workspace-test-input--retries '("ws-one")))))

(ert-deftest zettel-workspace-input-whitespace-only-send-asks-for-the-retry-now ()
  "A composer holding only whitespace is empty, and RET retries."
  (zettel-workspace-test-input--with
    ;; Arrange.
    (zettel-workspace-test-input--type "  \n ")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal zettel-workspace-test-input--retries '("ws-one")))))

(ert-deftest zettel-workspace-input-a-send-with-words-asks-for-no-retry ()
  "A prompt with words is itself the retry, so no retry is asked for."
  (zettel-workspace-test-input--with
    ;; Arrange.
    (zettel-workspace-test-input--type "carry on")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should-not zettel-workspace-test-input--retries)
    (should zettel-workspace-test-input--submitted)))

(ert-deftest zettel-workspace-input-an-empty-supplied-prompt-asks-for-no-retry ()
  "Only the composer's RET retries: an empty prompt a caller composed does not."
  (zettel-workspace-test-input--with
    ;; Arrange.
    (zettel-workspace-test-input--type "my draft")
    ;; Act.
    (zettel-workspace--send :command-update-pr "   ")
    ;; Assert.
    (should-not zettel-workspace-test-input--retries)))

;;;; ---- Every send site's own origin ----

(ert-deftest zettel-workspace-input-origin-user-sent ()
  "`zettel-workspace-send' sends `:user-sent'."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace-send)
    (should (eq (plist-get (zettel-workspace-test-input--request) :origin) :user-sent))))

(ert-deftest zettel-workspace-input-origin-user-sent-and-hide ()
  "`zettel-workspace-send-and-hide' sends `:user-sent-and-hide'."
  (zettel-workspace-test-input--with
    (cl-letf (((symbol-function 'zettel-workspace--on-simple-close) (lambda (&optional _ws) nil)))
      (zettel-workspace-test-input--type "hello")
      (zettel-workspace-send-and-hide)
      (should (eq (plist-get (zettel-workspace-test-input--request) :origin)
                  :user-sent-and-hide)))))

(ert-deftest zettel-workspace-input-origin-user-sent-with-metaprompt ()
  "`zettel-workspace-send-with-metaprompt' sends `:user-sent-with-metaprompt'."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace-send-with-metaprompt)
    (should (eq (plist-get (zettel-workspace-test-input--request) :origin)
                :user-sent-with-metaprompt))))

(ert-deftest zettel-workspace-input-origin-user-sent-with-postfix ()
  "`zettel-workspace-send-with-postfix' sends `:user-sent-with-postfix'."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace-send-with-postfix)
    (should (eq (plist-get (zettel-workspace-test-input--request) :origin)
                :user-sent-with-postfix))))

(ert-deftest zettel-workspace-input-origin-user-sent-with-prefix ()
  "`zettel-workspace-send-with-prefix' sends `:user-sent-with-prefix'."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace-send-with-prefix)
    (should (eq (plist-get (zettel-workspace-test-input--request) :origin)
                :user-sent-with-prefix))))

(ert-deftest zettel-workspace-input-origin-metaprompt-read ()
  "`zettel-workspace--fire-metaprompt-read' sends `:metaprompt-read'."
  (zettel-workspace-test-input--with
    (zettel-workspace--fire-metaprompt-read "ws-one")
    (should (eq (plist-get (zettel-workspace-test-input--request) :origin) :metaprompt-read))))

(ert-deftest zettel-workspace-input-every-origin-has-one-site ()
  "The accepted vocabulary is exactly the fifteen Emacs send sites."
  (should (equal zettel-workspace--input-origins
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

(ert-deftest zettel-workspace-input-postfix-variant-appends-its-text ()
  "The postfix variant composes BEFORE submission, which is free."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace-send-with-postfix)
    (should (string-suffix-p zettel-workspace-send-postfix
                             (plist-get (plist-get (car (zettel-workspace-test-input--blocks))
                                                   :value)
                                        :text)))))

(ert-deftest zettel-workspace-input-prefix-variant-prepends-its-text ()
  "The prefix variant prepends its text to what was typed."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace-send-with-prefix)
    (should (string-prefix-p zettel-workspace-send-prefix
                             (plist-get (plist-get (car (zettel-workspace-test-input--blocks))
                                                   :value)
                                        :text)))))

(ert-deftest zettel-workspace-input-metaprompt-rides-inside-the-sentinel-markers ()
  "The read-directive is bracketed so the daemon strips it from the DRAWN row."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace-send-with-metaprompt)
    (let ((text (plist-get (plist-get (car (zettel-workspace-test-input--blocks)) :value) :text)))
      (should (string-prefix-p zettel-workspace--meta-open text))
      (should (string-match-p (regexp-quote zettel-workspace--meta-close) text))
      (should (string-suffix-p "hello" text)))))

(ert-deftest zettel-workspace-input-ordinary-send-carries-no-metaprompt ()
  "An ordinary send prepends nothing: the metaprompt is the system prompt."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace-send)
    (should (equal (plist-get (plist-get (car (zettel-workspace-test-input--blocks)) :value) :text)
                   "hello"))))

(ert-deftest zettel-workspace-input-metaprompt-skipped-for-a-slash-command ()
  "A slash command owns its own behavior, so the directive is not prepended."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "/clear")
    (zettel-workspace-send-with-metaprompt)
    (should (equal (plist-get (plist-get (car (zettel-workspace-test-input--blocks)) :value) :text)
                   "/clear"))))

;;;; ---- The answer arms ----

(ert-deftest zettel-workspace-input-turn-arm-clears-the-composer ()
  "A minted turn means the words are the daemon's now: the composer clears."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--composer-text) ""))))

(ert-deftest zettel-workspace-input-turn-arm-runs-the-posthooks ()
  "The posthooks run on the minted-turn arm."
  (zettel-workspace-test-input--with
    (let* ((seen nil)
           (zettel-workspace-send-posthooks
            (list (cons "^hello$" (lambda (_ws raw) (setq seen raw))))))
      (zettel-workspace-test-input--type "hello")
      (zettel-workspace--send :user-sent)
      (should (equal seen "hello")))))

(ert-deftest zettel-workspace-input-command-panel-arm-clears-the-composer ()
  "A resolved panel is an ANSWER: nothing is awaited and the input clears."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :success
                       :value (:arm :command-panel :value (:arm :status :value nil)))))
    (zettel-workspace-test-input--type "/status")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--composer-text) ""))))

(ert-deftest zettel-workspace-input-command-panel-arm-runs-no-posthooks ()
  "No turn was minted, so there is nothing for a posthook to post-process."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :success
                       :value (:arm :command-panel :value (:arm :status :value nil)))))
    (let* ((ran nil)
           (zettel-workspace-send-posthooks
            (list (cons "" (lambda (_ws _raw) (setq ran t))))))
      (zettel-workspace-test-input--type "/status")
      (zettel-workspace--send :user-sent)
      (should-not ran))))

(ert-deftest zettel-workspace-input-command-refused-arm-clears-the-composer ()
  "A recognized-but-unsupported command is answered, so the input clears."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :success
                       :value (:arm :command-refused :value (:command "/agents")))))
    (zettel-workspace-test-input--type "/agents")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--composer-text) ""))))

(ert-deftest zettel-workspace-input-command-acted-arm-clears-the-composer ()
  "A session-acting command was acted on: answered, nothing awaited, so the
input clears."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :success :value (:arm :command-acted :value nil))))
    (zettel-workspace-test-input--type "/model opus")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--composer-text) ""))))

(ert-deftest zettel-workspace-input-command-acted-arm-runs-no-posthooks ()
  "No turn was minted, so there is nothing for a posthook to post-process."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :success :value (:arm :command-acted :value nil))))
    (let* ((ran nil)
           (zettel-workspace-send-posthooks
            (list (cons "" (lambda (_ws _raw) (setq ran t))))))
      (zettel-workspace-test-input--type "/model opus")
      (zettel-workspace--send :user-sent)
      (should-not ran))))

(ert-deftest zettel-workspace-input-duplicate-submission-restores-the-composer ()
  "A `duplicate_submission\\=' refusal restores the composer text.
The key was already accepted, so THIS submission was refused and its text
is owed back to the composer."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :duplicate-submission :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal (zettel-workspace-test-input--composer-text) "hello"))))

(ert-deftest zettel-workspace-input-duplicate-submission-holds-nothing ()
  "A duplicate key is an ANSWER, not an outage: nothing is queued for resend."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :duplicate-submission :value nil)))))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should-not zettel-workspace-test-input--queued)))

(ert-deftest zettel-workspace-input-duplicate-submission-states-the-key-was-accepted ()
  "The user is told plainly that the earlier submission stands."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :duplicate-submission :value nil)))))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (seq-some (lambda (text) (string-match-p "already accepted" text))
                      zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-duplicate-submission-raises-no-page-notice ()
  "The earlier submission stands, so nothing was refused and the page is told
nothing."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :duplicate-submission :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (null zettel-workspace-test-input--notices))))

(ert-deftest zettel-workspace-input-duplicate-submission-routes-to-no-handover ()
  "It is a refusal about identity, not a handover: host.el is not involved."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :duplicate-submission :value nil)))))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should-not zettel-workspace-test-input--refusals)))

(ert-deftest zettel-workspace-input-bubble-refused-restores-the-composer ()
  "A `bubble_refused\\=' refusal restores the composer text.
The shim refused the bubble-addressed prompt, so nothing landed and the
user is left looking at exactly what they wrote."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :not-deliverable :value nil)))))))
    (zettel-workspace-test-input--type "hello")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal (zettel-workspace-test-input--composer-text) "hello"))))

(ert-deftest zettel-workspace-input-bubble-refused-holds-nothing ()
  "A re-drive would meet the same refusal, so nothing is queued."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :agent-busy :value nil)))))))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should-not zettel-workspace-test-input--queued)))

(ert-deftest zettel-workspace-input-bubble-refused-routes-to-no-handover ()
  "It is the shim's answer about an agent, not a handover: host.el is out."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :agent-busy :value nil)))))))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should-not zettel-workspace-test-input--refusals)))

(ert-deftest zettel-workspace-input-bubble-refused-not-deliverable-names-the-kind ()
  "The `not_deliverable' kind says there is no route to that agent."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :not-deliverable :value nil)))))))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (seq-some (lambda (text) (string-match-p "no route to that agent" text))
                      zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-bubble-refused-agent-busy-names-the-kind ()
  "The `agent_busy' kind says the addressed agent's own turn is running."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :agent-busy :value nil)))))))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (seq-some (lambda (text)
                        (string-match-p "that agent's own turn is running" text))
                      zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-bubble-refused-echoes-the-detail ()
  "The shim's own account rides into the echo area verbatim."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "no such agent kind" :kind (:arm :not-deliverable :value nil)))))))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (seq-some (lambda (text) (string-match-p "(no such agent kind)" text))
                      zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-bubble-refused-omits-an-empty-detail ()
  "An empty detail adds no empty parenthetical to the sentence."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :bubble-refused :value (:detail "" :kind (:arm :agent-busy :value nil)))))))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should-not (seq-some (lambda (text) (string-match-p "()" text))
                          zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-merging-error-restores-the-composer ()
  "A `merging\\=' refusal restores the composer text.
The prompt would have been orphaned by the merge, so the user resubmits it
once the merge resolves -- from the composer, where they left it."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal (zettel-workspace-test-input--composer-text) "hello"))))

(ert-deftest zettel-workspace-input-merging-error-flashes-the-refusal ()
  "The merging refusal raises its own notice on the page."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--notice)
                   "refused: merge in flight"))))

(ert-deftest zettel-workspace-input-merging-error-does-not-queue ()
  "A REFUSAL is an answer, so it is not an outage to hold the prompt for."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should-not zettel-workspace-test-input--queued)))

(ert-deftest zettel-workspace-input-transferring-away-routes-to-the-host ()
  "The handover ordering is enforced BY REFUSAL on every per-workspace rpc."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :transferring-away
                                                   :value (:address "127.0.0.1:9100"))))))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (equal (nth 1 (car zettel-workspace-test-input--refusals))
                   '(:arm :transferring-away :value (:address "127.0.0.1:9100"))))))

(ert-deftest zettel-workspace-input-transferring-away-restores-the-composer ()
  "A `transferring_away\\=' handover refusal restores the composer text.
Same handover contract as `not_yet_adopted\\=': the prompt is held under its
own key and the words stay visible."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :transferring-away
                                                   :value (:address "127.0.0.1:9100"))))))
    (zettel-workspace-test-input--type "hello")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal (zettel-workspace-test-input--composer-text) "hello"))))

(ert-deftest zettel-workspace-input-transferring-away-draws-no-refusal-message ()
  "The one rollout that is supposed to be invisible must stay invisible."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :transferring-away
                                                   :value (:address "127.0.0.1:9100"))))))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not (seq-some (lambda (text) (string-match-p "refused" text))
                          zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-transferring-away-holds-the-prompt ()
  "The prompt was refused, not consumed: it is held for the retry."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :transferring-away
                                                   :value (:address "127.0.0.1:9100"))))))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (equal (length zettel-workspace-test-input--queued) 1))))

(ert-deftest zettel-workspace-input-transferring-away-holds-under-the-same-key ()
  "A re-drive is a RETRY of THIS submission, so the idempotency key rides."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :transferring-away
                                                   :value (:address "127.0.0.1:9100"))))))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (equal (nth 3 (car zettel-workspace-test-input--queued))
                   (plist-get (zettel-workspace-test-input--request) :idempotency-key)))))

(ert-deftest zettel-workspace-input-not-yet-adopted-routes-to-the-host ()
  "The successor has not taken the workspace over yet: host.el retries the adopt."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :not-yet-adopted :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (equal (nth 1 (car zettel-workspace-test-input--refusals))
                   '(:arm :not-yet-adopted :value nil)))))

(ert-deftest zettel-workspace-input-not-yet-adopted-restores-the-composer ()
  "A `not_yet_adopted\\=' handover refusal restores the composer text.
The queue holds the prompt for the re-drive; the composer still shows what
was written, because the handover is supposed to be invisible."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :not-yet-adopted :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal (zettel-workspace-test-input--composer-text) "hello"))))

(ert-deftest zettel-workspace-input-not-yet-adopted-holds-the-prompt ()
  "Held until the successor owns the workspace, then re-driven."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :not-yet-adopted :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (equal (length zettel-workspace-test-input--queued) 1))))

(ert-deftest zettel-workspace-input-not-yet-adopted-draws-no-refusal-message ()
  "INFO, not a report: the user is not told a rollout refused their prompt."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :not-yet-adopted :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not (seq-some (lambda (text) (string-match-p "refused" text))
                          zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-no-session-error-restores-the-composer ()
  "A `no_session\\=' refusal restores the composer text.
The daemon brings the session up itself; nothing is owed by the user but
their words, which come straight back."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :no-session :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal (zettel-workspace-test-input--composer-text) "hello"))))

(ert-deftest zettel-workspace-input-no-session-error-routes-to-no-handover ()
  "Only the two handover arms reach host.el; every other arm is a refusal."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :no-session :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not zettel-workspace-test-input--refusals)))

(ert-deftest zettel-workspace-input-feed-undecodable-error-holds-nothing ()
  "A refusal is an ANSWER, so a non-handover arm is not an outage to hold for."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :feed-undecodable :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not zettel-workspace-test-input--queued)))

(ert-deftest zettel-workspace-input-feed-undecodable-error-names-the-arm ()
  "An arm this composer has no treatment for is drawn naming the arm."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :feed-undecodable :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (seq-some (lambda (text) (string-match-p "feed-undecodable" text))
                      zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-transport-failure-clears-the-composer ()
  "A from-buffer submit was cleared optimistically at dispatch; nothing is lost
because the held-prompt ingress holds the said AND the RAW text sits in the
history
ring (owner ruling overrides the old keep-the-text contract)."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer '(:failure (:kind :transport :message "gone")))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--composer-text) ""))))

(ert-deftest zettel-workspace-input-transport-failure-writes-the-held-prompt-ingress ()
  "A transport failure writes the prompt to the durable held-prompt ingress."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer '(:failure (:kind :transport :message "gone")))
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace--send :user-sent)
    (should (equal (length zettel-workspace-test-input--queued) 1))
    (should (equal (nth 2 (car zettel-workspace-test-input--queued)) :user-sent))))

(ert-deftest zettel-workspace-input-transport-failure-holds-under-this-attempts-key ()
  "The entry carries THIS attempt\='s key: the re-drive is a retry of it."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer '(:failure (:kind :transport :message "gone")))
    (zettel-workspace-test-input--type "hello")
    (let ((key (zettel-workspace--send :user-sent)))
      (should (equal (nth 3 (car zettel-workspace-test-input--queued)) key)))))

(ert-deftest zettel-workspace-input-a-hold-that-cannot-be-written-is-an-error-naming-the-words ()
  "An ingress write that fails is an ERROR and a message carrying the text."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer '(:failure (:kind :transport :message "gone"))
          zettel-workspace-test-input--hold-error '(file-error "Disk full"))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (seq-some (lambda (text) (string-match-p "could not be saved.*hello" text))
                      zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-a-hold-that-cannot-be-written-does-not-claim-it-is-held ()
  "A failed ingress write never tells the user the prompt is held."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer '(:failure (:kind :transport :message "gone"))
          zettel-workspace-test-input--hold-error '(file-error "Disk full"))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not (seq-some (lambda (text) (string-match-p "the prompt is held" text))
                          zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-submit-reuses-a-supplied-key ()
  "A supplied key rides the wire instead of a freshly minted one."
  (zettel-workspace-test-input--with
    (zettel-workspace--input-submit "ws-1" (list :content (list :blocks nil))
                              :deferred-prompt "hello" "key-failed")
    (should (equal (plist-get (car zettel-workspace-test-input--submitted) :idempotency-key)
                   "key-failed"))))

(ert-deftest zettel-workspace-input-submit-mints-a-key-when-none-is-supplied ()
  "With no key supplied the composer mints one, as a first attempt must."
  (zettel-workspace-test-input--with
    (zettel-workspace--input-submit "ws-1" (list :content (list :blocks nil))
                              :user-sent "hello")
    (should (stringp (plist-get (car zettel-workspace-test-input--submitted)
                                :idempotency-key)))))

(ert-deftest zettel-workspace-input-a-first-send-carries-its-submit-instant ()
  "A person's send carries the instant it was submitted, for the echo timing."
  (zettel-workspace-test-input--with
    ;; Arrange
    (cl-letf (((symbol-function 'zettel-workspace--now-unix-ms) (lambda () 1700000000123)))
      ;; Act
      (zettel-workspace--input-submit "ws-1" (list :content (list :blocks nil))
                                :user-sent "hello"))
    ;; Assert
    (should (equal (plist-get (car zettel-workspace-test-input--submitted) :submitted-at-unix-ms)
                   1700000000123))))

(ert-deftest zettel-workspace-input-a-retry-carries-no-submit-instant ()
  "A retry's wait is not the prompt's echo, so it carries no submit instant."
  (zettel-workspace-test-input--with
    ;; Act
    (zettel-workspace--input-submit "ws-1" (list :content (list :blocks nil))
                              :deferred-prompt "hello" "key-failed")
    ;; Assert
    (should-not (plist-member (car zettel-workspace-test-input--submitted) :submitted-at-unix-ms))))

(ert-deftest zettel-workspace-input-a-first-send-closes-the-news-digest ()
  "Sending a prompt closes a standing news digest on the workspace's page."
  (zettel-workspace-test-input--with
    ;; Arrange
    (let ((dismissed nil))
      (cl-letf (((symbol-function 'zettel-workspace--input-dismiss-overlays)
                 (lambda (ws) (push ws dismissed))))
        ;; Act
        (zettel-workspace--input-submit "ws-1" (list :content (list :blocks nil))
                                  :user-sent "hello"))
      ;; Assert
      (should (equal dismissed '("ws-1"))))))

(ert-deftest zettel-workspace-input-a-retry-leaves-the-news-digest-alone ()
  "A retry re-drives an earlier send, so it closes nothing."
  (zettel-workspace-test-input--with
    ;; Arrange
    (let ((dismissed nil))
      (cl-letf (((symbol-function 'zettel-workspace--input-dismiss-overlays)
                 (lambda (ws) (push ws dismissed))))
        ;; Act
        (zettel-workspace--input-submit "ws-1" (list :content (list :blocks nil))
                                  :deferred-prompt "hello" "key-failed"))
      ;; Assert
      (should-not dismissed))))

(ert-deftest zettel-workspace-input-no-connection-writes-the-held-prompt-ingress ()
  "No connection at all is the same fact as a transport failure."
  (zettel-workspace-test-input--with
    (cl-letf (((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) nil))
              ((symbol-function 'zettel-workspace-link-primary) (lambda () nil)))
      (zettel-workspace-test-input--type "hello")
      (zettel-workspace--send :user-sent)
      (should-not zettel-workspace-test-input--submitted)
      (should (equal (length zettel-workspace-test-input--queued) 1)))))

;;;; ---- Images in the composer ----

(defun zettel-workspace-test-input--image-block (path &optional media-type)
  "The `UserContentBlock' image arm a composer sends for PATH."
  (list :arm :image
        :value (list :location (list :arm :path :value (list :path path))
                     :media-type (or media-type "image/png"))))

(defun zettel-workspace-test-input--words-block (text)
  "The `UserContentBlock' text arm a composer sends for TEXT."
  (list :arm :text :value (list :text text)))

(defun zettel-workspace-test-input--compose (&rest parts)
  "Make the composer hold PARTS: strings typed, (PATH) lists attached."
  (with-current-buffer zettel-workspace-test-input--buffer
    (erase-buffer)
    (dolist (part parts)
      (if (stringp part)
          (insert part)
        (zettel-workspace-input-attach-image (car part) (or (cadr part) "image/png"))))))

(ert-deftest zettel-workspace-input-attach-is-read-back-with-path-and-media-type ()
  "An attached image is read back from the buffer, reference and MIME type."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose '("/tmp/a.png"))
    (should (equal (zettel-workspace-input-attachments "ws-one")
                   '((:path "/tmp/a.png" :media-type "image/png"))))))

(ert-deftest zettel-workspace-input-attach-attributes-the-record-to-the-composer-owner ()
  "Attachment diagnostics carry the composer buffer's workspace explicitly."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (let (logged-workspace)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws &rest _args) (setq logged-workspace ws))))
        ;; Act.
        (with-current-buffer zettel-workspace-test-input--buffer
          (zettel-workspace-input-attach-image "/tmp/a.png" "image/png"))
        ;; Assert.
        (should (equal logged-workspace "ws-one"))))))

(ert-deftest zettel-workspace-input-attach-refuses-outside-a-composer ()
  "Attaching is a composer act: there is no other buffer it could mean."
  (zettel-workspace-test-input--with
    (with-temp-buffer
      (should-error (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")))))

(ert-deftest zettel-workspace-input-attachments-keep-buffer-order ()
  "Images are read in the order they stand in the composer."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose '("/tmp/a.png") "and" '("/tmp/b.png"))
    (should (equal (mapcar (lambda (a) (plist-get a :path))
                           (zettel-workspace-input-attachments "ws-one"))
                   '("/tmp/a.png" "/tmp/b.png")))))

(ert-deftest zettel-workspace-input-attachments-of-no-composer-are-none ()
  "A workspace with no composer holds no images."
  (zettel-workspace-test-input--with
    (cl-letf (((symbol-function 'zettel-workspace--input-buffer) (lambda (_ws) nil)))
      (should (null (zettel-workspace-input-attachments "ws-one"))))))

(ert-deftest zettel-workspace-input-a-yanked-copy-of-an-image-is-a-second-image ()
  "Two characters sharing one image's record are two images, not one."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose '("/tmp/a.png"))
    (with-current-buffer zettel-workspace-test-input--buffer
      (insert (buffer-substring (point-min) (point-max))))
    (should (equal (length (zettel-workspace-input-attachments "ws-one")) 2))))

(ert-deftest zettel-workspace-input-an-image-travels-as-an-image-block-after-the-words ()
  "Words then an image travel as a TextBlock then an ImageBlock{path, media_type}."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose "look" '("/tmp/a.png"))
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--blocks)
                   (list (zettel-workspace-test-input--words-block "look")
                         (zettel-workspace-test-input--image-block "/tmp/a.png"))))))

(ert-deftest zettel-workspace-input-images-travel-in-their-place-among-the-words ()
  "Images interspersed with words travel exactly where they stood."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose "before " '("/tmp/a.png") " between "
                                    '("/tmp/b.jpg" "image/jpeg") " after")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--blocks)
                   (list (zettel-workspace-test-input--words-block "before ")
                         (zettel-workspace-test-input--image-block "/tmp/a.png")
                         (zettel-workspace-test-input--words-block " between ")
                         (zettel-workspace-test-input--image-block "/tmp/b.jpg" "image/jpeg")
                         (zettel-workspace-test-input--words-block " after"))))))

(ert-deftest zettel-workspace-input-whitespace-between-two-images-sends-no-text-block ()
  "Only whitespace between two images carries no words, so no block."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose '("/tmp/a.png") " \n" '("/tmp/b.png"))
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--blocks)
                   (list (zettel-workspace-test-input--image-block "/tmp/a.png")
                         (zettel-workspace-test-input--image-block "/tmp/b.png"))))))

(ert-deftest zettel-workspace-input-an-image-marker-never-rides-the-text-block ()
  "The image's character is DRAWN, never submitted as words."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose "what is in this picture?" '("/tmp/a.png"))
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal (plist-get (plist-get (car (zettel-workspace-test-input--blocks)) :value) :text)
                   "what is in this picture?"))))

(ert-deftest zettel-workspace-input-a-deleted-image-is-not-sent ()
  "Deleting the image's character detaches the image: the buffer is the record."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose "keep my words" '("/tmp/a.png"))
    (with-current-buffer zettel-workspace-test-input--buffer
      (delete-char -1))
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--blocks)
                   (list (zettel-workspace-test-input--words-block "keep my words"))))))

(ert-deftest zettel-workspace-input-read-input-buffer-is-the-words-alone ()
  "A reader of the draft's words gets the words, every image left out."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose "my " '("/tmp/a.png") "words")
    (should (equal (zettel-workspace--read-input-buffer "ws-one") "my words"))))

(ert-deftest zettel-workspace-input-read-input-buffer-of-no-composer-is-nil ()
  "A workspace with no composer has no words to read."
  (zettel-workspace-test-input--with
    (cl-letf (((symbol-function 'zettel-workspace--input-buffer) (lambda (_ws) nil)))
      (should (null (zettel-workspace--read-input-buffer "ws-one"))))))

(ert-deftest zettel-workspace-input-history-records-the-composer-images-and-all ()
  "The ring records what the composer held, so a recalled entry brings its images."
  (zettel-workspace-test-input--with
    ;; Arrange.
    (let (pushed)
      (cl-letf (((symbol-function 'zettel-workspace--history-push)
                 (lambda (&optional text) (push text pushed))))
        (zettel-workspace-test-input--compose "remember " '("/tmp/a.png"))
        ;; Act.
        (zettel-workspace--send :user-sent)
        ;; Assert.
        (should (equal (length pushed) 1))
        (should (equal (get-text-property 9 zettel-workspace--input-image-marker-property (car pushed))
                       '(:path "/tmp/a.png" :media-type "image/png")))))))

(ert-deftest zettel-workspace-input-a-send-holding-a-missing-image-is-refused ()
  "An image whose file is gone stops the send, naming it, and nothing is submitted."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--gone '("/tmp/gone.png"))
    (zettel-workspace-test-input--compose "look " '("/tmp/gone.png"))
    ;; Act
    (let ((err (should-error (zettel-workspace--send :user-sent) :type 'user-error)))
      ;; Assert
      (should (string-match-p "this image is no longer available (gone.png); delete it to send"
                              (cadr err))))
    (should-not zettel-workspace-test-input--submitted)))

(ert-deftest zettel-workspace-input-a-refused-missing-image-send-keeps-the-composer ()
  "The refusal comes before the composer is cleared, so the draft stays whole."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--gone '("/tmp/gone.png"))
    (zettel-workspace-test-input--compose "look " '("/tmp/gone.png"))
    ;; Act
    (ignore-errors (zettel-workspace--send :user-sent))
    ;; Assert
    (should (equal (with-current-buffer zettel-workspace-test-input--buffer (zettel-workspace--input-parts))
                   '("look " (:path "/tmp/gone.png" :media-type "image/png"))))))

(ert-deftest zettel-workspace-input-a-refused-missing-image-send-is-recorded ()
  "The refusal is recorded at info with the missing paths."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--gone '("/tmp/gone.png"))
    (zettel-workspace-test-input--compose '("/tmp/a.png") '("/tmp/gone.png"))
    (let (recorded)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into recorded)))
        ;; Act
        (ignore-errors (zettel-workspace--send :user-sent)))
      ;; Assert
      (should (member "elisp.input.send-refused-missing-images ws=ws-one paths=(\"/tmp/gone.png\")"
                      recorded)))))

(ert-deftest zettel-workspace-input-image-present-p-is-the-file-existing ()
  "An image is present exactly when its file exists."
  (let ((file (make-temp-file "zettel-workspace-present" nil ".png")))
    (unwind-protect
        (should (equal (list (zettel-workspace--input-image-present-p file)
                             (progn (delete-file file) (zettel-workspace--input-image-present-p file)))
                       '(t nil)))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest zettel-workspace-input-images-go-with-the-composer-after-a-turn ()
  "A from-buffer send clears the images with the words: the next send has none."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose "look" '("/tmp/a.png"))
    (zettel-workspace--send :user-sent)
    (should-not (zettel-workspace-input-attachments "ws-one"))))

(ert-deftest zettel-workspace-input-a-from-buffer-refusal-restores-the-images ()
  "A REFUSAL puts the images back with the words: the submission never landed."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (zettel-workspace-test-input--compose "look" '("/tmp/a.png"))
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal (zettel-workspace-input-attachments "ws-one")
                   (list (list :path "/tmp/a.png" :media-type "image/png"))))))

(ert-deftest zettel-workspace-input-image-only-submission-carries-no-text-block ()
  "An image alone is a legitimate thing to say; an empty TextBlock is not."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose '("/tmp/a.png"))
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--blocks)
                   (list (zettel-workspace-test-input--image-block "/tmp/a.png"))))))

(ert-deftest zettel-workspace-input-the-metaprompt-goes-before-the-images ()
  "The read-directive goes before the first part and the images keep their places."
  (zettel-workspace-test-input--with
    (cl-letf (((symbol-function 'zettel-workspace--input-prefix)
               (lambda (_ws _raw &optional _force) "PREFIX ")))
      (zettel-workspace-test-input--compose '("/tmp/a.png") "words")
      (zettel-workspace--send :user-sent))
    (should (equal (zettel-workspace-test-input--blocks)
                   (list (zettel-workspace-test-input--words-block "PREFIX ")
                         (zettel-workspace-test-input--image-block "/tmp/a.png")
                         (zettel-workspace-test-input--words-block "words"))))))

(ert-deftest zettel-workspace-input-discard-saves-as-a-discard ()
  "`zettel-workspace-discard-input' saves through the discard-aware history push."
  (zettel-workspace-test-input--with
    (let ((calls nil))
      (cl-letf (((symbol-function 'zettel-workspace--history-push-discard)
                 (lambda () (push :discard calls))))
        (with-current-buffer zettel-workspace-test-input--buffer
          (insert "hello")
          (zettel-workspace-discard-input)))
      (should (equal calls '(:discard))))))

(ert-deftest zettel-workspace-input-discard-drops-the-images ()
  "Discarding the composer discards the images in it."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--compose '("/tmp/a.png") "hello")
    (with-current-buffer zettel-workspace-test-input--buffer
      (zettel-workspace-discard-input))
    (should-not (zettel-workspace-input-attachments "ws-one"))))

(ert-deftest zettel-workspace-input-discard-empties-the-composer ()
  "Discarding leaves the composer empty."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (with-current-buffer zettel-workspace-test-input--buffer
      (zettel-workspace-discard-input))
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) ""))))

(ert-deftest zettel-workspace-input-discard-submits-nothing ()
  "Discarding sends nothing to the daemon and holds nothing for it."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (with-current-buffer zettel-workspace-test-input--buffer
      (zettel-workspace-discard-input))
    ;; Assert
    (should-not zettel-workspace-test-input--submitted)
    (should-not zettel-workspace-test-input--queued)))

;;;; ---- Input preparation ----

(ert-deftest zettel-workspace-input-prepare-input-is-the-prefix-before-the-words ()
  "`zettel-workspace--prepare-input' is exactly RAW behind
`zettel-workspace--input-prefix'."
  (zettel-workspace-test-input--with
    (should (equal (zettel-workspace--prepare-input "ws-one" "fix it" t)
                   (concat (zettel-workspace--input-prefix "ws-one" "fix it" t) "fix it")))))

(ert-deftest zettel-workspace-input-prepare-input-parts-frames-like-prepare-input ()
  "Words alone composed as parts are exactly the words
`zettel-workspace--prepare-input' composes."
  (zettel-workspace-test-input--with
    (should (equal (apply #'concat (zettel-workspace--prepare-input-parts "ws-one" (list "fix it") t))
                   (zettel-workspace--prepare-input "ws-one" "fix it" t)))))

(ert-deftest zettel-workspace-input-prepare-input-parts-keeps-images-behind-the-prefix ()
  "The prefix goes before the first part, and the images keep their places."
  (zettel-workspace-test-input--with
    (cl-letf (((symbol-function 'zettel-workspace--input-prefix)
               (lambda (_ws raw &optional _force) (format "<%s>" raw))))
      (should (equal (zettel-workspace--prepare-input-parts
                      "ws-one" (list "a" '(:path "/i.png" :media-type "image/png") "b"))
                     (list "<ab>" "a" '(:path "/i.png" :media-type "image/png") "b"))))))

(ert-deftest zettel-workspace-input-prefix-is-empty-unless-forced ()
  "An unforced submission carries no prefix."
  (zettel-workspace-test-input--with
    (should (equal (zettel-workspace--input-prefix "ws-one" "fix it") ""))))

(ert-deftest zettel-workspace-input-workspace-command-gets-no-source-tag ()
  "A workspace command is sent as typed: the agent API finds the asking
workspace from the working directory, so no source tag rides it."
  (zettel-workspace-test-input--with
    (should (equal (zettel-workspace--prepare-input "ws-one" "/zettel-workspaces create")
                   "/zettel-workspaces create"))
    (should-not (fboundp 'zettel-workspace--maybe-inject-source-ws))))

(ert-deftest zettel-workspace-input-non-wor-command-gets-no-tag ()
  "An ordinary prompt is not tagged."
  (zettel-workspace-test-input--with
    (should (equal (zettel-workspace--prepare-input "ws-one" "hello") "hello"))))

(ert-deftest zettel-workspace-input-skip-metaprompt-for-a-bare-numeral ()
  "A bare numeral is an answer to a prompt, not free-form work."
  (should (zettel-workspace--skip-metaprompt-p "2")))

(ert-deftest zettel-workspace-input-skip-metaprompt-for-an-exempt-string ()
  "An explicitly exempt input never carries the directive."
  (should (zettel-workspace--skip-metaprompt-p "/login")))

(ert-deftest zettel-workspace-input-does-not-skip-metaprompt-for-prose ()
  "Ordinary prose is exactly what the directive is for."
  (should-not (zettel-workspace--skip-metaprompt-p "please refactor this")))

(ert-deftest zettel-workspace-input-slash-command-p-rejects-a-path ()
  "A Unix path merely starting with `/' is not a slash command."
  (should-not (zettel-workspace--slash-command-p "/Users/foo/bar")))

(ert-deftest zettel-workspace-input-slash-command-p-accepts-a-bare-command ()
  "A lone `/name' is a slash command."
  (should (zettel-workspace--slash-command-p "/clear")))


;;;; ---- The composer notice ----------------------------------------------
;;
;; The composer has no mode line: a notice is handed to the page through the
;; web view host (`zettel-workspace--input-notify'), whose footer draws it
;; and lets it lapse (webapp/test/footer/editor-notice.test.ts).

(ert-deftest zettel-workspace-input-mode-draws-the-border-as-its-mode-line ()
  "The composer's mode line is its border's bottom row and shows nothing else."
  ;; Arrange.
  (with-temp-buffer
    ;; Act.
    (zettel-workspace-input-mode)
    ;; Assert.
    (should (local-variable-p 'mode-line-format))
    (should (eq mode-line-format zettel-workspace--input-border-line-format))))

(ert-deftest zettel-workspace-input-mode-leaves-other-buffers-their-mode-line ()
  "Only the composer loses its mode line; every other buffer keeps its own."
  ;; Arrange.
  (let ((other (generate-new-buffer " *zettel-workspace-test-not-a-composer*")))
    (unwind-protect
        (progn
          ;; Act.
          (with-temp-buffer (zettel-workspace-input-mode))
          ;; Assert.
          (should (default-value 'mode-line-format))
          (should (buffer-local-value 'mode-line-format other)))
      (kill-buffer other))))

(ert-deftest zettel-workspace-input-mode-window-border-row-spans-its-window ()
  "Evaluated with the composer's window selected, as redisplay evaluates it, the
border row spans that window."
  ;; Arrange.
  (let ((buffer (generate-new-buffer " *zettel-workspace-test-composer-window*"))
        (config (current-window-configuration)))
    (unwind-protect
        (progn
          (with-current-buffer buffer (zettel-workspace-input-mode))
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

(ert-deftest zettel-workspace-input-notify-hands-the-notice-to-the-page ()
  "A notice goes to the workspace's page and is recorded as sent."
  ;; Arrange.
  (let ((sent nil) (infos nil))
    (cl-letf (((symbol-function 'zettel-workspace-webhost-show-editor-notice)
               (lambda (ws text) (push (list ws text) sent) t))
              ((symbol-function 'zettel-workspace--emit-info)
               (zettel-workspace-test--record-into infos)))
      ;; Act.
      (zettel-workspace--input-notify "ws" "send: no daemon connection")
      ;; Assert.
      (should (equal sent '(("ws" "send: no daemon connection"))))
      (should (string-match-p "outcome=sent" (car infos))))))

(ert-deftest zettel-workspace-input-notify-records-a-workspace-with-no-page ()
  "A notice the host could not take is recorded, never an error."
  ;; Arrange.
  (let ((infos nil))
    (cl-letf (((symbol-function 'zettel-workspace-webhost-show-editor-notice) (lambda (_ws _text) nil))
              ((symbol-function 'zettel-workspace--emit-info)
               (zettel-workspace-test--record-into infos)))
      ;; Act.
      (zettel-workspace--input-notify "ws" "refused: merge in flight")
      ;; Assert.
      (should (string-match-p "outcome=no-page" (car infos))))))

(ert-deftest zettel-workspace-input-set-waiting-records-a-new-line ()
  "A new waiting line is recorded on the composer and at INFO, and the page is told
nothing."
  ;; Arrange.
  (let ((buffer (generate-new-buffer " *zettel-workspace-test-waiting*"))
        (sent nil) (infos nil))
    (unwind-protect
        (cl-letf (((symbol-function 'zettel-workspace--input-buffer) (lambda (_ws) buffer))
                  ((symbol-function 'zettel-workspace--emit-info)
                   (zettel-workspace-test--record-into infos))
                  ((symbol-function 'zettel-workspace-webhost-show-editor-notice)
                   (lambda (_ws text) (push text sent) t)))
          ;; Act.
          (zettel-workspace--input-set-waiting "ws" "2 prompts waiting for the daemon")
          ;; Assert.
          (should (equal (buffer-local-value 'zettel-workspace-input-waiting buffer)
                         "2 prompts waiting for the daemon"))
          (should (string-match-p "elisp.input.waiting" (car infos)))
          (should (null sent)))
      (kill-buffer buffer))))

(ert-deftest zettel-workspace-input-set-waiting-cleared-tells-the-page-nothing ()
  "A cleared waiting line tells the page nothing."
  ;; Arrange.
  (let ((buffer (generate-new-buffer " *zettel-workspace-test-waiting*"))
        (sent nil))
    (unwind-protect
        (cl-letf (((symbol-function 'zettel-workspace--input-buffer) (lambda (_ws) buffer))
                  ((symbol-function 'zettel-workspace--emit-info) #'ignore)
                  ((symbol-function 'zettel-workspace-webhost-show-editor-notice)
                   (lambda (_ws text) (push text sent) t)))
          ;; Act.
          (zettel-workspace--input-set-waiting "ws" nil)
          ;; Assert.
          (should (null (buffer-local-value 'zettel-workspace-input-waiting buffer)))
          (should (null sent)))
      (kill-buffer buffer))))

(ert-deftest zettel-workspace-input-mode-draws-the-border-as-its-header-line ()
  "The composer's header line is its border's top row, so no Settings or Help line
tops it."
  ;; Arrange.
  (with-temp-buffer
    (setq-local header-line-format "stale")
    ;; Act.
    (zettel-workspace-input-mode)
    ;; Assert.
    (should (eq header-line-format zettel-workspace--input-border-line-format))))

;;;; ---- The composer's border ----

(ert-deftest zettel-workspace-input-border-color-is-the-ground-lifted ()
  "The dark ground #171717 lifted 5% toward white is the border's #232323."
  ;; Arrange.
  (let ((zettel-workspace-input-background "#171717"))
    ;; Act / Assert.
    (should (equal (zettel-workspace--input-border-color) "#232323"))))

(ert-deftest zettel-workspace-input-border-color-follows-the-ground ()
  "The border is derived from the ground alone: a black ground gives #0d0d0d."
  ;; Arrange.
  (let ((zettel-workspace-input-background "#000000"))
    ;; Act / Assert.
    (should (equal (zettel-workspace--input-border-color) "#0d0d0d"))))

(ert-deftest zettel-workspace-input-border-color-lifts-each-channel ()
  "Each channel is lifted on its own, as the webapp's srgb color-mix lifts it."
  ;; Arrange.
  (let ((zettel-workspace-input-background "#ff0000"))
    ;; Act / Assert.
    (should (equal (zettel-workspace--input-border-color) "#ff0d0d"))))

(ert-deftest zettel-workspace-input-border-color-refuses-a-ground-that-is-not-hex ()
  "A ground that is not #rrggbb breaks the defcustom's contract and signals."
  ;; Arrange.
  (let ((zettel-workspace-input-background "dark gray"))
    ;; Act / Assert.
    (should (equal (cadr (should-error (zettel-workspace--input-border-color)))
                   "zettel: input background \"dark gray\" is not a #rrggbb hex string"))))

(ert-deftest zettel-workspace-input-fill-color-is-the-ground-lifted-a-little ()
  "The dark ground #171717 lifted 3% toward white is the composer's #1e1e1e."
  ;; Arrange.
  (let ((zettel-workspace-input-background "#171717"))
    ;; Act / Assert.
    (should (equal (zettel-workspace--input-fill-color) "#1e1e1e"))))

(ert-deftest zettel-workspace-input-fill-color-of-the-default-ground-is-the-cold-gates ()
  "The default ground's fill is #211e1a, which the webapp's cold gate paints.
Neither suite may read the other's file, so webapp/rules/styles.rules.test.ts
pins the same hex as the dark --composer-fill."
  ;; Arrange.
  (let ((zettel-workspace-input-background "#1a1713"))
    ;; Act / Assert.
    (should (equal (zettel-workspace--input-fill-color) "#211e1a"))))

(ert-deftest zettel-workspace-input-fill-color-sits-between-ground-and-border ()
  "The fill is lighter than the ground and no lighter than the border."
  ;; Arrange.
  (let ((zettel-workspace-input-background "#171717"))
    ;; Act.
    (let ((ground 23)
          (fill (string-to-number (substring (zettel-workspace--input-fill-color) 1 3) 16))
          (border (string-to-number (substring (zettel-workspace--input-border-color) 1 3) 16)))
      ;; Assert.
      (should (< ground fill))
      (should (<= fill border)))))

(ert-deftest zettel-workspace-input-fill-color-refuses-a-ground-that-is-not-hex ()
  "A ground that is not #rrggbb breaks the defcustom's contract and signals."
  ;; Arrange.
  (let ((zettel-workspace-input-background "dark gray"))
    ;; Act / Assert.
    (should (equal (cadr (should-error (zettel-workspace--input-fill-color)))
                   "zettel: input background \"dark gray\" is not a #rrggbb hex string"))))

(ert-deftest zettel-workspace-input-paint-wears-the-fill-not-the-ground ()
  "A composer's default and fringe wear the fill while the ground stays the shared
color."
  ;; Arrange.
  (let ((zettel-workspace-input-background "#171717"))
    (with-temp-buffer
      ;; Act.
      (zettel-workspace-input-mode)
      ;; Assert.
      (should (equal (zettel-workspace-test--remapped-backgrounds 'default) '("#1e1e1e"))))))

(ert-deftest zettel-workspace-input-border-line-is-one-row-of-the-border-color ()
  "The border line is one pixel high, in the border's color, as wide as the window."
  ;; Arrange.
  (let ((zettel-workspace-input-background "#171717"))
    ;; Act.
    (let ((line (zettel-workspace--input-border-line)))
      ;; Assert.
      (should (equal (list (get-text-property 0 'face line) (get-text-property 0 'display line))
                     (list '(:background "#232323")
                           `(space :width (,(window-pixel-width)) :height (1))))))))

(ert-deftest zettel-workspace-input-mode-holds-its-fringes-at-the-border-width ()
  "The composer's fringes are the border's sides, held at one pixel through window
changes."
  ;; Arrange.
  (let ((fixed nil))
    (cl-letf (((symbol-function 'zettel-workspace-dividers-fix-fringes)
               (lambda (buf width) (push (list buf width) fixed))))
      (with-temp-buffer
        ;; Act.
        (zettel-workspace-input-mode)
        ;; Assert.
        (should (equal fixed (list (list (current-buffer) 1))))))))

(ert-deftest zettel-workspace-input-mode-paints-its-fringes-the-border-color ()
  "The composer's fringes wear the border's color, over the ground's fringe remap."
  ;; Arrange.
  (let ((zettel-workspace-input-background "#171717"))
    (with-temp-buffer
      ;; Act.
      (zettel-workspace-input-mode)
      ;; Assert.
      (should (equal (cadr (assq 'fringe face-remapping-alist)) '(:background "#232323"))))))

(ert-deftest zettel-workspace-input-mode-insets-its-text-past-the-border ()
  "Every screen line starts with a stretch of ground, so the text sits eight pixels
in."
  ;; Arrange.
  (with-temp-buffer
    ;; Act.
    (zettel-workspace-input-mode)
    ;; Assert.
    (should (equal (list (get-text-property 0 'display line-prefix)
                         (get-text-property 0 'display wrap-prefix))
                   '((space :width (7)) (space :width (7)))))))

(ert-deftest zettel-workspace-input-mode-logs-the-border ()
  "Drawing the border is recorded through the canonical log helper with its color
and width."
  ;; Arrange.
  (let ((zettel-workspace-input-background "#171717")
        (logs nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logs)))
      (with-temp-buffer
        ;; Act.
        (zettel-workspace-input-mode)))
    ;; Assert.
    (should (seq-some (lambda (line) (string-match-p "\\`elisp.input.border .*color=#232323 width=1" line))
                      logs))))

;;;; ---- The ground's one owner ----

(ert-deftest zettel-workspace-input-ground-is-set-through-its-owner ()
  "The ground's `:set' is its one owner."
  ;; Act + Assert
  (should (eq (get 'zettel-workspace-input-background 'custom-set) #'zettel-workspace--input-background-set)))

(ert-deftest zettel-workspace-input-ground-set-takes-the-new-value ()
  "Setting the ground through its owner leaves the new value in force."
  ;; Arrange
  (let ((zettel-workspace-input-background "#171717")
        (zettel-workspace-input-background-painters nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore))
      ;; Act
      (zettel-workspace--input-background-set 'zettel-workspace-input-background "#000000")
      ;; Assert
      (should (equal zettel-workspace-input-background "#000000")))))

(ert-deftest zettel-workspace-input-ground-set-runs-every-painter-after-the-value ()
  "Each painter runs once the new ground is in force, so it paints the new color."
  ;; Arrange
  (let* ((seen nil)
         (zettel-workspace-input-background "#171717")
         (zettel-workspace-input-background-painters
          (list (lambda () (push zettel-workspace-input-background seen))
                (lambda () (push zettel-workspace-input-background seen)))))
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore))
      ;; Act
      (zettel-workspace--input-background-set 'zettel-workspace-input-background "#000000"))
    ;; Assert
    (should (equal seen '("#000000" "#000000")))))

(ert-deftest zettel-workspace-input-ground-set-logs-the-change ()
  "A change of the ground is recorded with the new color, the old one and the
painters."
  ;; Arrange
  (let ((logs nil)
        (zettel-workspace-input-background "#171717")
        (zettel-workspace-input-background-painters (list #'ignore)))
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into logs)))
      ;; Act
      (zettel-workspace--input-background-set 'zettel-workspace-input-background "#000000"))
    ;; Assert
    (should (equal logs
                   '("elisp.input.ground-set symbol=zettel-workspace-input-background color=#000000 from=\"#171717\" painters=(ignore)")))))

(ert-deftest zettel-workspace-input-ground-reevaluated-reaches-every-painter ()
  "A stale ground re-evaluated through Custom takes its default and runs every
painter."
  ;; Arrange
  (let* ((ran 0)
         (zettel-workspace-input-background "#1a1a1a")
         (zettel-workspace-input-background-painters (list (lambda () (cl-incf ran)))))
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore))
      ;; Act
      (custom-reevaluate-setting 'zettel-workspace-input-background)
      ;; Assert
      (should (equal (list zettel-workspace-input-background ran)
                     (list (eval (car (get 'zettel-workspace-input-background 'standard-value)) t) 1))))))

(ert-deftest zettel-workspace-input-ground-painters-are-every-surface ()
  "The composers, the minibuffers and echo areas, and the hidden frames each
repaint on a change."
  ;; Act + Assert
  (should (seq-set-equal-p (seq-filter (lambda (fn)
                                         (memq fn '(zettel-workspace--input-paint-all
                                                    zettel-workspace-minibuffer-ground-paint-all
                                                    zettel-workspace--dividers-repaint-all)))
                                       zettel-workspace-input-background-painters)
                           '(zettel-workspace--dividers-repaint-all
                             zettel-workspace-minibuffer-ground-paint-all
                             zettel-workspace--input-paint-all))))

(ert-deftest zettel-workspace-input-ground-set-repaints-a-composer-without-stacking ()
  "Each change leaves the composer exactly one ground remap and its border's fringe
over it."
  ;; Arrange
  (let ((zettel-workspace-input-background "#171717")
        (zettel-workspace-input-background-painters (list #'zettel-workspace--input-paint-all)))
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore))
      (with-temp-buffer
        (zettel-workspace-input-mode)
        ;; Act
        (zettel-workspace--input-background-set 'zettel-workspace-input-background "#000000")
        (zettel-workspace--input-background-set 'zettel-workspace-input-background "#ff0000")
        ;; Assert
        (should (equal (list (zettel-workspace-test--remapped-backgrounds 'default)
                             (zettel-workspace-test--remapped-backgrounds 'fringe))
                       '(("#ff0808") ("#ff0d0d" "#ff0808"))))))))

(ert-deftest zettel-workspace-input-paint-repaints-a-composer-painted-a-stale-fill ()
  "A composer holding a fill the ground no longer derives is repainted with the
current one."
  ;; Arrange
  (let ((zettel-workspace-input-background "#171717"))
    (with-temp-buffer
      (zettel-workspace-input-mode)
      (mapc #'face-remap-remove-relative (cdr zettel-workspace--input-painted))
      (setq zettel-workspace--input-painted
            (cons "#171717" (zettel-workspace--set-buffer-background "#171717")))
      ;; Act
      (zettel-workspace--input-paint)
      ;; Assert
      (should (equal (zettel-workspace-test--remapped-backgrounds 'default) '("#1e1e1e"))))))

(ert-deftest zettel-workspace-input-paint-in-the-same-ground-adds-nothing ()
  "A composer repainted in the ground it wears keeps its remaps and logs no paint."
  ;; Arrange
  (let ((zettel-workspace-input-background "#171717")
        (logs nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logs)))
      (with-temp-buffer
        (zettel-workspace-input-mode)
        (let ((before (copy-tree face-remapping-alist)))
          (setq logs nil)
          ;; Act
          (zettel-workspace--input-paint-all)
          ;; Assert
          (should (equal face-remapping-alist before))
          (should-not (seq-some (lambda (line) (string-prefix-p "elisp.input.paint " line)) logs)))))))

(ert-deftest zettel-workspace-input-paint-logs-the-composer-and-colors ()
  "A composer's paint is recorded with its buffer, the new ground and the one it
replaced."
  ;; Arrange
  (let ((zettel-workspace-input-background "#171717")
        (logs nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logs)))
      (with-temp-buffer
        (rename-buffer " *test-input-paint*" t)
        (zettel-workspace-input-mode)
        (setq logs nil)
        ;; Act
        (let ((zettel-workspace-input-background "#000000"))
          (zettel-workspace--input-paint))
        ;; Assert
        (should (member "elisp.input.paint buffer= *test-input-paint* color=#080808 from=\"#1e1e1e\""
                        logs))))))

(ert-deftest zettel-workspace-input-paint-all-leaves-other-buffers ()
  "Only composer buffers are repainted: another buffer gains no remap."
  ;; Arrange
  (let ((zettel-workspace-input-background "#000000"))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore))
      (with-temp-buffer
        ;; Act
        (zettel-workspace--input-paint-all)
        ;; Assert
        (should-not face-remapping-alist)))))

(ert-deftest zettel-workspace-input-draw-border-all-draws-a-composer-made-without-one ()
  "A composer made before the border (no header or mode line, frame fringes) gets
the border."
  ;; Arrange
  (let ((zettel-workspace-input-background "#171717"))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore)
              ((symbol-function 'zettel-workspace-dividers-fix-fringes) #'ignore))
      (with-temp-buffer
        (zettel-workspace-input-mode)
        (setq-local header-line-format nil
                    mode-line-format nil)
        (setq face-remapping-alist nil
              zettel-workspace--input-painted nil)
        ;; Act
        (zettel-workspace--input-draw-border-all)
        ;; Assert
        (should (equal (list header-line-format mode-line-format
                             (zettel-workspace-test--remapped-backgrounds 'fringe))
                       (list zettel-workspace--input-border-line-format
                             zettel-workspace--input-border-line-format
                             '("#232323" "#1e1e1e"))))))))

(ert-deftest zettel-workspace-input-draw-border-all-never-stacks-a-drawn-composer ()
  "Drawing a composer that already wears its border again adds no remap."
  ;; Arrange
  (let ((zettel-workspace-input-background "#171717"))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore)
              ((symbol-function 'zettel-workspace-dividers-fix-fringes) #'ignore))
      (with-temp-buffer
        (zettel-workspace-input-mode)
        (let ((before (copy-tree face-remapping-alist)))
          ;; Act
          (zettel-workspace--input-draw-border-all)
          ;; Assert
          (should (equal face-remapping-alist before)))))))

(ert-deftest zettel-workspace-input-draw-border-all-leaves-other-buffers ()
  "Only composers are drawn: another buffer keeps its header line."
  ;; Arrange
  (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore))
    (with-temp-buffer
      (setq-local header-line-format "mine")
      ;; Act
      (zettel-workspace--input-draw-border-all)
      ;; Assert
      (should (equal header-line-format "mine")))))

(ert-deftest zettel-workspace-input-mode-enables-visual-line-mode ()
  "The composer turns on `visual-line-mode' so Evil moves by screen line."
  ;; Arrange.
  (with-temp-buffer
    ;; Act.
    (zettel-workspace-input-mode)
    ;; Assert.
    (should visual-line-mode)))

(ert-deftest zettel-workspace-input-mode-tells-the-pages-after-each-command ()
  "Every command in the composer, a key or a click, tells the pages it was used."
  ;; Arrange.
  (with-temp-buffer
    (zettel-workspace-input-mode)
    (let ((told 0))
      (cl-letf (((symbol-function 'zettel-workspace-webhost-composer-used) (lambda () (cl-incf told))))
        ;; Act.
        (run-hooks 'post-command-hook)
        ;; Assert.
        (should (local-variable-p 'post-command-hook))
        (should (= told 1))))))

(ert-deftest zettel-workspace-input-mode-leaves-other-buffers-commands-untold ()
  "A command outside the composer tells the pages nothing of the composer."
  ;; Arrange.
  (with-temp-buffer
    (zettel-workspace-input-mode))
  (with-temp-buffer
    ;; Assert.
    (should-not (memq #'zettel-workspace-webhost-composer-used (default-value 'post-command-hook)))
    (should-not (memq #'zettel-workspace-webhost-composer-used post-command-hook))))

(ert-deftest zettel-workspace-input-mode-paints-the-composer-background ()
  "The composer paints `zettel-workspace-input-background' lifted 3% behind its
text."
  ;; Arrange.
  (let ((zettel-workspace-input-background "#123456")
        (remapped nil))
    (cl-letf (((symbol-function 'zettel-workspace--set-buffer-background)
               (lambda (color) (setq remapped color))))
      (with-temp-buffer
        ;; Act.
        (zettel-workspace-input-mode)
        ;; Assert.
        (should (equal remapped "#193a5b"))))))

(ert-deftest zettel-workspace-input-background-is-the-webapp-composer-color ()
  "The composer's default background is the webapp's dark `--sidebar-ground'.
That is the ground the sidebar, footer and composer share, #1a1713.
The ert suite may not read webapp/src/styles.css, so the shared value is
pinned on both sides: here, and in webapp/test/styles.test.ts."
  ;; Arrange / Act.
  (let ((background (eval (car (get 'zettel-workspace-input-background 'standard-value)))))
    ;; Assert.
    (should (equal background "#1a1713"))))

(ert-deftest zettel-workspace-input-mode-wraps-at-word-boundaries ()
  "The composer soft-wraps long lines at word boundaries."
  ;; Arrange.
  (with-temp-buffer
    ;; Act.
    (zettel-workspace-input-mode)
    ;; Assert.
    (should word-wrap)
    (should-not truncate-lines)))

;;;; ---- Only TAB takes a company completion ----

(defvar company-active-map)

(defmacro zettel-workspace-test-input--with-company (parent &rest body)
  "Run BODY in a composer whose company map was installed over PARENT.
Company itself is never loaded: PARENT stands in for its global
`company-active-map', and `company-mode-hook' is run as company runs it."
  (declare (indent 1))
  `(let ((company-active-map ,parent)
         (company-mode-hook nil))
     (with-temp-buffer
       (zettel-workspace-input-mode)
       (run-hooks 'company-mode-hook)
       ,@body)))

(ert-deftest zettel-workspace-input-company-map-is-installed-buffer-locally ()
  "Company switching on in a composer gives it its own `company-active-map'."
  ;; Arrange.
  (let ((parent (make-sparse-keymap)))
    ;; Act.
    (zettel-workspace-test-input--with-company parent
      ;; Assert.
      (should (local-variable-p 'company-active-map))
      (should (eq (keymap-parent company-active-map) parent)))))

(ert-deftest zettel-workspace-input-company-map-is-installed-once ()
  "Company switching on again keeps the composer's map it already has."
  ;; Arrange.
  (zettel-workspace-test-input--with-company (make-sparse-keymap)
    (let ((installed company-active-map))
      ;; Act.
      (run-hooks 'company-mode-hook)
      ;; Assert.
      (should (eq company-active-map installed)))))

(ert-deftest zettel-workspace-input-company-map-return-does-not-complete ()
  "`RET' with company's popup up runs the composer's `RET', not a completion."
  ;; Arrange.
  (let ((parent (make-sparse-keymap)))
    (define-key parent (kbd "RET") #'ignore)
    (define-key parent [return] #'ignore)
    ;; Act.
    (zettel-workspace-test-input--with-company parent
      ;; Assert.
      (should (eq (lookup-key company-active-map (kbd "RET"))
                  #'zettel-workspace-input-company-return))
      (should (eq (lookup-key company-active-map [return])
                  #'zettel-workspace-input-company-return)))))

(ert-deftest zettel-workspace-input-company-map-tab-completes-the-selection ()
  "`TAB' with company's popup up inserts the selected candidate."
  ;; Arrange.
  (let ((parent (make-sparse-keymap)))
    (define-key parent (kbd "TAB") #'ignore)
    (define-key parent [tab] #'ignore)
    ;; Act.
    (zettel-workspace-test-input--with-company parent
      ;; Assert.
      (should (eq (lookup-key company-active-map (kbd "TAB"))
                  #'company-complete-selection))
      (should (eq (lookup-key company-active-map [tab])
                  #'company-complete-selection)))))

(ert-deftest zettel-workspace-input-company-map-inherits-every-other-key ()
  "Every other company key still resolves through the global map."
  ;; Arrange.
  (let ((parent (make-sparse-keymap)))
    (define-key parent (kbd "C-n") #'ignore)
    ;; Act.
    (zettel-workspace-test-input--with-company parent
      (define-key parent (kbd "C-p") #'ding)
      ;; Assert.
      (should (eq (lookup-key company-active-map (kbd "C-n")) #'ignore))
      (should (eq (lookup-key company-active-map (kbd "C-p")) #'ding)))))

(ert-deftest zettel-workspace-input-company-return-aborts-then-sends ()
  "`zettel-workspace-input-company-return' closes the popup, then sends."
  ;; Arrange.
  (let ((calls nil))
    (cl-letf (((symbol-function 'company-abort) (lambda () (push 'abort calls)))
              ((symbol-function 'zettel-workspace-send)
               (lambda () (interactive) (push 'send calls)))
              ((symbol-function 'this-command-keys-vector) (lambda () (kbd "RET"))))
      (with-temp-buffer
        (zettel-workspace-input-mode)
        ;; Act.
        (zettel-workspace-input-company-return)
        ;; Assert.
        (should (equal (nreverse calls) '(abort send)))
        (should (eq this-command #'zettel-workspace-send))))))

(ert-deftest zettel-workspace-input-company-return-sends-from-the-return-event ()
  "A graphical frame's `<return>' event sends, though only `RET' is bound."
  ;; Arrange.
  (let ((sent nil))
    (cl-letf (((symbol-function 'company-abort) #'ignore)
              ((symbol-function 'zettel-workspace-send)
               (lambda () (interactive) (setq sent t)))
              ((symbol-function 'this-command-keys-vector) (lambda () [return])))
      (with-temp-buffer
        (zettel-workspace-input-mode)
        ;; Act.
        (zettel-workspace-input-company-return)
        ;; Assert.
        (should sent)))))

(ert-deftest zettel-workspace-input-company-return-fails-hard-without-a-command ()
  "A composer `RET' bound to no command is an invariant failure, not a no-op."
  ;; Arrange.
  (let ((sent nil))
    (cl-letf (((symbol-function 'company-abort) #'ignore)
              ((symbol-function 'zettel-workspace-send)
               (lambda () (interactive) (setq sent t)))
              ((symbol-function 'key-binding) (lambda (&rest _) nil)))
      (with-temp-buffer
        (zettel-workspace-input-mode)
        ;; Act / Assert.
        (should (string-match-p "no command" (cadr (should-error (zettel-workspace-input-company-return)))))
        (should-not sent)))))

;; THE ONE SHAPE of a composer key in company's popup is
;; `zettel-workspace--input-company-run-composer-key'.

(ert-deftest zettel-workspace-input-company-run-composer-key-aborts-then-runs-key ()
  "The helper closes the popup, then runs KEY's composer binding."
  ;; Arrange.
  (let ((calls nil))
    (cl-letf (((symbol-function 'company-abort) (lambda () (push 'abort calls)))
              ((symbol-function 'zettel-workspace-send)
               (lambda () (interactive) (push 'send calls))))
      (with-temp-buffer
        (zettel-workspace-input-mode)
        ;; Act.
        (zettel-workspace--input-company-run-composer-key (kbd "RET"))
        ;; Assert.
        (should (equal (nreverse calls) '(abort send)))
        (should (eq this-command #'zettel-workspace-send))))))

(ert-deftest zettel-workspace-input-company-run-composer-key-names-the-unbound-key ()
  "A KEY bound to no command fails hard, naming the key, and runs nothing."
  ;; Arrange.
  (cl-letf (((symbol-function 'company-abort) #'ignore)
            ((symbol-function 'key-binding) (lambda (&rest _) nil)))
    (with-temp-buffer
      (zettel-workspace-input-mode)
      ;; Act.
      (let ((err (should-error (zettel-workspace--input-company-run-composer-key (kbd "C-SPC")))))
        ;; Assert.
        (should (string-match-p "composer C-SPC resolves to no command" (cadr err)))))))

(ert-deftest zettel-workspace-input-company-keys-share-the-one-helper ()
  "Every composer key in company's map runs through the one helper."
  ;; Arrange.
  (let ((map (zettel-workspace--input-company-map (make-sparse-keymap)))
        (keys nil))
    (cl-letf (((symbol-function 'zettel-workspace--input-company-run-composer-key)
               (lambda (key) (push key keys))))
      ;; Act.
      (map-keymap (lambda (_event cmd)
                    (unless (eq cmd #'company-complete-selection)
                      (funcall cmd)))
                  map)
      ;; Assert.
      (should (equal (sort (mapcar #'key-description keys) #'string<)
                     '("C-SPC" "RET" "RET"))))))

(ert-deftest zettel-workspace-input-company-map-control-space-does-not-complete ()
  "`C-SPC' with company's popup up runs the composer's `C-SPC', not a completion."
  ;; Arrange.
  (let ((parent (make-sparse-keymap)))
    (define-key parent (kbd "C-SPC") #'ignore)
    ;; Act.
    (zettel-workspace-test-input--with-company parent
      ;; Assert.
      (should (eq (lookup-key company-active-map (kbd "C-SPC"))
                  #'zettel-workspace-input-company-control-space)))))

(ert-deftest zettel-workspace-input-company-control-space-opens-the-next-entry ()
  "`C-SPC' in the popup on a filled entry closes it and opens the next sibling."
  ;; Arrange.
  (let ((calls nil))
    (cl-letf (((symbol-function 'company-abort) (lambda () (push 'abort calls)))
              ((symbol-function 'zettel-workspace-prompt-entries--label-at-point)
               (lambda () "1.2 "))
              ((symbol-function 'zettel-workspace-prompt-entries-advance-or-open-sibling)
               (lambda () (interactive) (push 'advance calls))))
      (with-temp-buffer
        (zettel-workspace-input-mode)
        (let* ((ours (make-sparse-keymap))
               (minor-mode-map-alist (cons (cons t ours) minor-mode-map-alist)))
          (define-key ours (kbd "C-SPC")
                      (alist-get (kbd "C-SPC") zettel-workspace-prompt-entries--insert-entry-keys
                                 nil nil #'equal))
          ;; Act.
          (zettel-workspace-input-company-control-space))
        ;; Assert.
        (should (equal (nreverse calls) '(abort advance)))
        (should (eq this-command
                    #'zettel-workspace-prompt-entries-advance-or-open-sibling))))))

;;;; ---- The send edge is durable ----

;; A user's send is a once-per-action edge, so its record has to survive the
;; deployment's `info' threshold.  On the debug rung the send that produced a
;; turn could not be read back at all afterwards.

(defvar zettel-workspace-test-input--info nil
  "Messages the stubbed `zettel-workspace--info' rung received, newest first.")

(defvar zettel-workspace-test-input--debug nil
  "Messages the stubbed `zettel-workspace--log' (debug) rung received, newest
first.")

(defvar zettel-workspace-test-input--warn nil
  "Messages the stubbed `zettel-workspace--warn' rung received, newest first.")

(defvar zettel-workspace-test-input--error nil
  "Messages the stubbed `zettel-workspace--error' rung received, newest first.")

(defmacro zettel-workspace-test-input--capturing-rungs (&rest body)
  "Run BODY with each logging rung captured separately.
The `error' and `warn' rungs are captured alongside `info' and debug
because a refusal the composer HAS a treatment for must be recorded at
WARN and must never reach the `unknown-error-arm' ERROR branch."
  (declare (indent 0))
  `(let ((zettel-workspace-test-input--info nil)
         (zettel-workspace-test-input--debug nil)
         (zettel-workspace-test-input--warn nil)
         (zettel-workspace-test-input--error nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-into zettel-workspace-test-input--info))
               ((symbol-function 'zettel-workspace--emit-log)
                (zettel-workspace-test--record-into zettel-workspace-test-input--debug))
               ((symbol-function 'zettel-workspace--emit-warn)
                (zettel-workspace-test--record-into zettel-workspace-test-input--warn))
               ((symbol-function 'zettel-workspace--emit-error)
                (zettel-workspace-test--record-into zettel-workspace-test-input--error)))
       ,@body)))

(defun zettel-workspace-test-input--rung-has-p (messages prefix)
  "Return non-nil when some message in MESSAGES starts with PREFIX."
  (and (cl-find-if (lambda (m) (string-prefix-p prefix m)) messages) t))

(ert-deftest zettel-workspace-input-send-records-the-edge-at-info ()
  "The send a person made is recorded on the `info' rung."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    ;; Act.
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      ;; Assert.
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--info "elisp.input.send ws=ws-one")))))

(ert-deftest zettel-workspace-input-send-is-never-recorded-on-the-debug-rung ()
  "The send record must not sit below the durable threshold."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    ;; Act.
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      ;; Assert.
      (should-not (zettel-workspace-test-input--rung-has-p
                   zettel-workspace-test-input--debug "elisp.input.send ws=")))))

(ert-deftest zettel-workspace-input-send-empty-records-the-edge-at-info ()
  "A send with nothing to say is still an action the person took."
  ;; Arrange.
  (zettel-workspace-test-input--with
    ;; Act.
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      ;; Assert.
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--info "elisp.input.send-empty ws=ws-one")))))

(ert-deftest zettel-workspace-input-send-empty-is-never-recorded-on-the-debug-rung ()
  "The empty-send record must not sit below the durable threshold."
  ;; Arrange.
  (zettel-workspace-test-input--with
    ;; Act.
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      ;; Assert.
      (should-not (zettel-workspace-test-input--rung-has-p
                   zettel-workspace-test-input--debug "elisp.input.send-empty ws=")))))

;;;; ---- The cold gate, and the session that is simply absent ----

;; Owner's report, 2026-09-14: three prompts to a workspace parked at its cold
;; gate were answered `no_session' and fell through this composer's catch-all,
;; which recorded `elisp.input.unknown-error-arm' at ERROR and echoed
;; "submission refused (:no-session)".  Both arms are ANSWERS with a place to
;; go -- the panel, and the daemon's own bring-up -- so both are handled here,
;; at WARN, without queueing and without costing the user their text.

(defconst zettel-workspace-test-input--cold-gate-detail
  "context cold -- 412k tokens would be re-read"
  "A cold gate's own account, as the daemon states it.")

(defun zettel-workspace-test-input--cold-gate-answer (detail)
  "Return a scripted `cold_gate' refusal carrying DETAIL."
  (list :response (list :arm :error
                        :value (list :reason (list :arm :cold-gate
                                                   :value (list :detail detail))))))

(defun zettel-workspace-test-input--model-refusal-answer (arm detail)
  "Return a scripted refused-`/model' answer under ARM carrying DETAIL."
  (list :response (list :arm :error
                        :value (list :reason (list :arm arm
                                                   :value (list :detail detail))))))

(ert-deftest zettel-workspace-input-model-refusal-shows-the-refusals-own-sentence ()
  "A refused `/model' act says why, in the refusal's own words."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          (zettel-workspace-test-input--model-refusal-answer
           :model-not-in-catalog "\"opus\" is not in this session's model catalog"))
    (zettel-workspace-test-input--type "/model opus")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (seq-some (lambda (text)
                        (string-match-p "model change refused -- \"opus\" is not in this session's model catalog"
                                        text))
                      zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-model-refusal-is-not-queued-as-an-outage ()
  "A refused `/model' act is an answer: nothing is held for a re-drive."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          (zettel-workspace-test-input--model-refusal-answer :model-refused "refused"))
    (zettel-workspace-test-input--type "/model opus")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not zettel-workspace-test-input--queued)))

(ert-deftest zettel-workspace-input-model-refusal-never-reaches-the-unknown-error-arm ()
  "Both model arms are HANDLED, so the catch-all's ERROR record must not fire."
  (dolist (arm '(:model-not-in-catalog :model-refused))
    (zettel-workspace-test-input--with
      ;; Arrange
      (setq zettel-workspace-test-input--answer
            (zettel-workspace-test-input--model-refusal-answer arm "refused"))
      (zettel-workspace-test-input--type "/model opus")
      ;; Act
      (zettel-workspace-test-input--capturing-rungs
        (zettel-workspace--send :user-sent)
        ;; Assert
        (should-not (zettel-workspace-test-input--rung-has-p
                     zettel-workspace-test-input--error
                     "elisp.input.unknown-error-arm"))))))

(defconst zettel-workspace-test-input--ask-answered-answer
  '(:response (:arm :success :value (:arm :ask-answered :value nil)))
  "A scripted `ask_answered' success: the send answered a standing ask.")

(ert-deftest zettel-workspace-input-ask-answered-arm-clears-the-composer ()
  "A typed answer to a standing ask landed: nothing awaited, so the input
clears."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--ask-answered-answer)
    (zettel-workspace-test-input--type "use OAuth")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--composer-text) ""))))

(ert-deftest zettel-workspace-input-ask-answered-arm-runs-no-posthooks ()
  "No turn was minted, so there is nothing for a posthook to post-process."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--ask-answered-answer)
    (let* ((ran nil)
           (zettel-workspace-send-posthooks
            (list (cons "" (lambda (_ws _raw) (setq ran t))))))
      (zettel-workspace-test-input--type "use OAuth")
      (zettel-workspace--send :user-sent)
      (should-not ran))))

(ert-deftest zettel-workspace-input-ask-answered-arm-is-recorded ()
  "The typed answer is recorded at INFO, never as an unknown success arm."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--ask-answered-answer)
    (zettel-workspace-test-input--type "use OAuth")
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--info "elisp.input.ask-answered"))
      (should-not (zettel-workspace-test-input--rung-has-p
                   zettel-workspace-test-input--error "elisp.input.unknown-success-arm")))))

(defconst zettel-workspace-test-input--response-revising-answer
  '(:response (:arm :success
               :value (:arm :response-revising :value (:row (:value "row-1")))))
  "A scripted `response_revising' success: the send revises a final
response whose words were highlighted.")

(ert-deftest zettel-workspace-input-response-revising-arm-clears-the-composer ()
  "A prompt that revises a highlighted response landed: nothing awaited,
so the input clears."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--response-revising-answer)
    (zettel-workspace-test-input--type "what does this mean")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--composer-text) ""))))

(ert-deftest zettel-workspace-input-response-revising-arm-runs-no-posthooks ()
  "No turn was minted, so there is nothing for a posthook to post-process."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--response-revising-answer)
    (let* ((ran nil)
           (zettel-workspace-send-posthooks
            (list (cons "" (lambda (_ws _raw) (setq ran t))))))
      (zettel-workspace-test-input--type "what does this mean")
      (zettel-workspace--send :user-sent)
      (should-not ran))))

(ert-deftest zettel-workspace-input-response-revising-arm-is-recorded ()
  "The revision is recorded at INFO, never as an unknown success arm."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--response-revising-answer)
    (zettel-workspace-test-input--type "what does this mean")
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--info "elisp.input.response-revising"))
      (should-not (zettel-workspace-test-input--rung-has-p
                   zettel-workspace-test-input--error "elisp.input.unknown-success-arm")))))

(defconst zettel-workspace-test-input--ask-not-standing-answer
  '(:response (:arm :error :value (:reason (:arm :ask-not-standing :value nil))))
  "A scripted `ask_not_standing' refusal: the ask settled first.")

(ert-deftest zettel-workspace-input-ask-not-standing-keeps-the-text ()
  "The typed answer reached nobody, so the composer keeps the text."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--ask-not-standing-answer)
    (zettel-workspace-test-input--type "use OAuth")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--composer-text) "use OAuth"))))

(ert-deftest zettel-workspace-input-ask-not-standing-is-not-queued ()
  "A re-drive would reach the session as a prompt the user never meant, so
nothing is held."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--ask-not-standing-answer)
    (zettel-workspace-test-input--type "use OAuth")
    (zettel-workspace--send :user-sent)
    (should-not zettel-workspace-test-input--queued)))

(ert-deftest zettel-workspace-input-ask-not-standing-flashes-and-records-it ()
  "The refusal says what happened and is recorded at INFO, not as an
unknown arm."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--ask-not-standing-answer)
    (zettel-workspace-test-input--type "use OAuth")
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      (should (equal (zettel-workspace-test-input--notice)
                     zettel-workspace--input-ask-not-standing-flash))
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--info "elisp.input.refused-ask-not-standing"))
      (should-not (zettel-workspace-test-input--rung-has-p
                   zettel-workspace-test-input--error "elisp.input.unknown-error-arm")))))


(defconst zettel-workspace-test-input--ask-session-ended-answer
  '(:response (:arm :error :value (:reason (:arm :ask-session-ended :value nil))))
  "A scripted `ask_session_ended' refusal: the ask's session is gone.")

(ert-deftest zettel-workspace-input-ask-session-ended-keeps-the-text ()
  "The typed answer reached nobody, so the composer keeps the text."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--ask-session-ended-answer)
    (zettel-workspace-test-input--type "use OAuth")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--composer-text) "use OAuth"))))

(ert-deftest zettel-workspace-input-ask-session-ended-reads-alike-typed-and-numbered ()
  "A typed answer and a numbered answer to a dead ask say the same sentence."
  (should (equal (zettel-workspace--input-answer-refusal-text (list :arm :ask-session-ended :value nil))
                 zettel-workspace--input-ask-session-ended-flash)))

(ert-deftest zettel-workspace-input-ask-session-ended-is-not-queued ()
  "The card was settled abandoned, so nothing is held for a re-drive."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--ask-session-ended-answer)
    (zettel-workspace-test-input--type "use OAuth")
    (zettel-workspace--send :user-sent)
    (should-not zettel-workspace-test-input--queued)))

(ert-deftest zettel-workspace-input-ask-session-ended-says-the-session-ended ()
  "The refusal says the ask's session ended, never that it was already
answered, and is recorded at INFO, not as an unknown arm."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--ask-session-ended-answer)
    (zettel-workspace-test-input--type "use OAuth")
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      (should (equal (zettel-workspace-test-input--notice)
                     "the question's session ended before it was answered; nothing was sent"))
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--info "elisp.input.refused-ask-session-ended"))
      (should-not (zettel-workspace-test-input--rung-has-p
                   zettel-workspace-test-input--error "elisp.input.unknown-error-arm")))))

(defconst zettel-workspace-test-input--thread-awaiting-answer
  '(:response (:arm :error :value (:reason (:arm :thread-awaiting-first-answer :value nil))))
  "A scripted `thread_awaiting_first_answer' refusal: the thread's first
answer has not landed yet.")

(ert-deftest zettel-workspace-input-thread-awaiting-first-answer-keeps-the-text ()
  "Nothing was sent, so the composer keeps the question for later."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--thread-awaiting-answer)
    (zettel-workspace-test-input--type "and then?")
    (zettel-workspace--send :user-sent)
    (should (equal (zettel-workspace-test-input--composer-text) "and then?"))))

(ert-deftest zettel-workspace-input-thread-awaiting-first-answer-is-not-queued ()
  "A re-drive would meet the same refusal until the answer lands, so
nothing is held."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--thread-awaiting-answer)
    (zettel-workspace-test-input--type "and then?")
    (zettel-workspace--send :user-sent)
    (should-not zettel-workspace-test-input--queued)))

(ert-deftest zettel-workspace-input-thread-awaiting-first-answer-flashes-and-records-it ()
  "The refusal says what happened and is recorded at INFO, not as an
unknown arm."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--thread-awaiting-answer)
    (zettel-workspace-test-input--type "and then?")
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      (should (equal (zettel-workspace-test-input--notice)
                     zettel-workspace--input-thread-awaiting-first-answer-flash))
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--info "elisp.input.refused-thread-awaiting-first-answer"))
      (should-not (zettel-workspace-test-input--rung-has-p
                   zettel-workspace-test-input--error "elisp.input.unknown-error-arm")))))

(ert-deftest zettel-workspace-input-say-refusal-flashes-and-echoes-the-sentence ()
  "The helper flashes the sentence in the composer and echoes it alone."
  (zettel-workspace-test-input--with
    (zettel-workspace--input-say-refusal "ws-one" "refused for a reason")
    (should (equal (zettel-workspace-test-input--notice)
                   "refused for a reason"))
    (should (member "zettel: refused for a reason" zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-say-refusal-appends-a-detail-verbatim ()
  "A non-empty detail rides the echo in parentheses, verbatim."
  (zettel-workspace-test-input--with
    (zettel-workspace--input-say-refusal "ws-one" "refused" "the daemon's words")
    (should (member "zettel: refused (the daemon's words)" zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-say-refusal-drops-an-empty-detail ()
  "An empty detail adds nothing, not an empty pair of parentheses."
  (zettel-workspace-test-input--with
    (zettel-workspace--input-say-refusal "ws-one" "refused" "")
    (should (member "zettel: refused" zettel-workspace-test-input--messages))))

(defconst zettel-workspace-test-input--no-session-answer
  '(:response (:arm :error :value (:reason (:arm :no-session :value nil))))
  "A scripted `no_session' refusal: a workspace with no session at all.")

(ert-deftest zettel-workspace-input-cold-gate-flashes-the-panel-sentence ()
  "The gate is answered in the panel, so the flash names the panel."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          (zettel-workspace-test-input--cold-gate-answer
           zettel-workspace-test-input--cold-gate-detail))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice)
                   "cold gate: answer it in the panel (clear / compact / resume)"))))

(ert-deftest zettel-workspace-input-cold-gate-echoes-the-daemons-detail ()
  "The gate's own account rides into the echo area verbatim."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          (zettel-workspace-test-input--cold-gate-answer
           zettel-workspace-test-input--cold-gate-detail))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (seq-some (lambda (text)
                        (string-match-p
                         (regexp-quote
                          (format "(%s)" zettel-workspace-test-input--cold-gate-detail))
                         text))
                      zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-cold-gate-omits-an-empty-detail ()
  "An empty detail leaves the flash sentence alone, with no dangling parens."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer (zettel-workspace-test-input--cold-gate-answer ""))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not (seq-some (lambda (text) (string-match-p "()" text))
                          zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-cold-gate-records-at-warn ()
  "A standing the user answers is a WARN, under its own operation token."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          (zettel-workspace-test-input--cold-gate-answer
           zettel-workspace-test-input--cold-gate-detail))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      ;; Assert
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--warn
               "elisp.input.refused-cold-gate ws=ws-one")))))

(ert-deftest zettel-workspace-input-cold-gate-never-reaches-the-unknown-error-arm ()
  "The arm is HANDLED, so the catch-all's ERROR record must not fire."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          (zettel-workspace-test-input--cold-gate-answer
           zettel-workspace-test-input--cold-gate-detail))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      ;; Assert
      (should-not (zettel-workspace-test-input--rung-has-p
                   zettel-workspace-test-input--error
                   "elisp.input.unknown-error-arm")))))

(ert-deftest zettel-workspace-input-cold-gate-does-not-queue-the-prompt ()
  "A re-drive would meet the same gate, so nothing is held."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          (zettel-workspace-test-input--cold-gate-answer
           zettel-workspace-test-input--cold-gate-detail))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not zettel-workspace-test-input--queued)))

(ert-deftest zettel-workspace-input-cold-gate-restores-the-composer ()
  "A `cold_gate\\=' refusal restores the composer text.
The gate is answered in the panel and the prompt is resubmitted after, so
the words stay in front of the user rather than only in the ring."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          (zettel-workspace-test-input--cold-gate-answer
           zettel-workspace-test-input--cold-gate-detail))
    (zettel-workspace-test-input--type "hello")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal (zettel-workspace-test-input--composer-text) "hello"))))

(ert-deftest zettel-workspace-input-no-session-flashes-that-nothing-was-started ()
  "The arm is a session the daemon could not bring back, so the flash says so.
A session that is merely down is held and revived, never refused, so the
flash never claims a start is under way."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--no-session-answer)
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice)
                   "no session, and the daemon could not start one; nothing was sent"))))

(ert-deftest zettel-workspace-input-no-session-echoes-the-sentence-plainly ()
  "The echo says the same thing the flash does, with nothing appended."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--no-session-answer)
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (member "zettel: no session, and the daemon could not start one; nothing was sent"
                    zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-no-session-echoes-the-daemons-account ()
  "The daemon's account of why it could not start a session follows the echo."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :no-session
                                                   :value (:detail "no revival is wired for this workspace"))))))
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (member "zettel: no session, and the daemon could not start one; nothing was sent (no revival is wired for this workspace)"
                    zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-input-refusal-detail-reads-the-arms-detail ()
  "A refusal's `detail' is read off its value, and is \"\" when absent."
  (should (equal (list (zettel-workspace--input-refusal-detail '(:arm :no-session :value (:detail "why")))
                       (zettel-workspace--input-refusal-detail '(:arm :no-session :value nil)))
                 '("why" ""))))

(ert-deftest zettel-workspace-input-no-session-records-at-warn ()
  "A session the daemon could not bring back is a WARN, under its own token."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--no-session-answer)
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      ;; Assert
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--warn
               "elisp.input.refused-no-session ws=ws-one")))))

(ert-deftest zettel-workspace-input-no-session-never-reaches-the-unknown-error-arm ()
  "The owner's report was exactly this ERROR record; it must not fire."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--no-session-answer)
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--send :user-sent)
      ;; Assert
      (should-not (zettel-workspace-test-input--rung-has-p
                   zettel-workspace-test-input--error
                   "elisp.input.unknown-error-arm")))))

(ert-deftest zettel-workspace-input-no-session-does-not-queue-the-prompt ()
  "It is an ANSWER, not an outage, so the hold queue is not involved."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--no-session-answer)
    (zettel-workspace-test-input--type "hello")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not zettel-workspace-test-input--queued)))

;;;; ---- Keybindings -----------------------------------------------------

(ert-deftest zettel-workspace-test-input-ck-interrupts-the-turn ()
  "`C-c C-k' in the composer is bound to the turn interrupt.
Bound with `define-key' (not the `map!' form, a no-op under `emacs -Q'),
so the binding itself is observable here -- restored on the very chord that
used to interrupt before the overhaul."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "C-c C-k"))
              #'zettel-workspace-interrupt-turn)))

(ert-deftest zettel-workspace-test-input-ret-sends-in-the-plain-map ()
  "`RET' in the composer's plain mode map sends, so emacs state can send.
The `map!' `:ni' entry reaches evil's normal and insert maps only."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "RET"))
              #'zettel-workspace-send)))

(ert-deftest zettel-workspace-test-input-s-ret-inserts-newline-in-the-plain-map ()
  "`S-RET' in the composer's plain mode map inserts a newline, without sending."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "S-RET"))
              #'newline)))

(ert-deftest zettel-workspace-test-input-interrupt-turn-is-a-command ()
  "The chord's target is a real interactive command, not a dead symbol."
  (should (commandp #'zettel-workspace-interrupt-turn)))

;;;; ---- Feed text zoom (C-+ / C--) --------------------------------------

(ert-deftest zettel-workspace-test-input-zoom-keys-are-planted-in-every-evil-state ()
  "Both zoom chords go into each Evil state map, where Doom's own would win."
  ;; Arrange
  (let ((planted nil)
        (map (make-sparse-keymap)))
    (cl-letf (((symbol-function 'evil-define-key*)
               (lambda (state _map key def)
                 (push (list state (key-description key) def) planted))))
      ;; Act
      (zettel-workspace-bind-feed-zoom-keys map))
    ;; Assert
    (should (= (length planted) (* 5 3)))
    (should (member '(normal "C-+" zettel-workspace-feed-text-scale-increase) planted))
    (should (member '(insert "C--" zettel-workspace-feed-text-scale-decrease) planted))))

(ert-deftest zettel-workspace-test-input-zoom-keys-bind-the-map-itself ()
  "The chords bind in the map itself too, observable under -Q."
  ;; Arrange
  (let ((map (make-sparse-keymap)))
    (cl-letf (((symbol-function 'evil-define-key*) #'ignore))
      ;; Act
      (zettel-workspace-bind-feed-zoom-keys map))
    ;; Assert
    (should (eq (lookup-key map (kbd "C-+")) #'zettel-workspace-feed-text-scale-increase))
    (should (eq (lookup-key map (kbd "C--")) #'zettel-workspace-feed-text-scale-decrease))))

(ert-deftest zettel-workspace-test-input-zoom-keys-plant-c-equal-as-increase ()
  "`C-=' goes into each Evil state map as the zoom-in command."
  ;; Arrange
  (let ((planted nil)
        (map (make-sparse-keymap)))
    (cl-letf (((symbol-function 'evil-define-key*)
               (lambda (state _map key def)
                 (push (list state (key-description key) def) planted))))
      ;; Act
      (zettel-workspace-bind-feed-zoom-keys map))
    ;; Assert
    (should (seq-every-p
             (lambda (state)
               (member (list state "C-=" #'zettel-workspace-feed-text-scale-increase) planted))
             '(normal motion visual insert emacs)))))

(ert-deftest zettel-workspace-test-input-zoom-keys-bind-c-equal-in-the-map-itself ()
  "`C-=' binds the zoom-in command in the map itself, observable under -Q."
  ;; Arrange
  (let ((map (make-sparse-keymap)))
    (cl-letf (((symbol-function 'evil-define-key*) #'ignore))
      ;; Act
      (zettel-workspace-bind-feed-zoom-keys map))
    ;; Assert
    (should (eq (lookup-key map (kbd "C-=")) #'zettel-workspace-feed-text-scale-increase))))

(ert-deftest zettel-workspace-test-input-feed-text-scale-increase-is-a-command ()
  "The zoom-in target is a real interactive command (so auto-repeat works)."
  (should (commandp #'zettel-workspace-feed-text-scale-increase)))

(ert-deftest zettel-workspace-test-input-feed-text-scale-decrease-is-a-command ()
  "The zoom-out target is a real interactive command (so auto-repeat works)."
  (should (commandp #'zettel-workspace-feed-text-scale-decrease)))

(ert-deftest zettel-workspace-test-input-c-plus-zooms-feed-in ()
  "`C-+' in the composer is bound to the feed zoom-in command.
Bound with `define-key' (not the `map!' no-op under `emacs -Q'), so the
override of Doom's global text-scale binding is observable here."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "C-+"))
              #'zettel-workspace-feed-text-scale-increase)))

(ert-deftest zettel-workspace-test-input-c-minus-zooms-feed-out ()
  "`C--' in the composer is bound to the feed zoom-out command."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "C--"))
              #'zettel-workspace-feed-text-scale-decrease)))

(ert-deftest zettel-workspace-test-input-c-equal-zooms-feed-in ()
  "`C-=' in the composer is bound to the feed zoom-in command, as `C-+' is."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "C-="))
              #'zettel-workspace-feed-text-scale-increase)))

(ert-deftest zettel-workspace-test-input-feed-text-scale-increase-sends-increase ()
  "Zoom-in asks the daemon for one INCREASE step."
  (zettel-workspace-test-input--with
    ;; Arrange
    (let (requests)
      (cl-letf (((symbol-function 'zettel-workspace-rpc-adjust-feed-text-scale)
                 (lambda (_conn request &rest keys)
                   (push request requests)
                   (funcall (plist-get keys :on-response) '(:scale 1.02)))))
        ;; Act
        (zettel-workspace-feed-text-scale-increase))
      ;; Assert
      (should (eq (plist-get (car requests) :direction) :increase)))))

(ert-deftest zettel-workspace-test-input-feed-text-scale-decrease-sends-decrease ()
  "Zoom-out asks the daemon for one DECREASE step."
  (zettel-workspace-test-input--with
    ;; Arrange
    (let (requests)
      (cl-letf (((symbol-function 'zettel-workspace-rpc-adjust-feed-text-scale)
                 (lambda (_conn request &rest keys)
                   (push request requests)
                   (funcall (plist-get keys :on-response) '(:scale 0.98)))))
        ;; Act
        (zettel-workspace-feed-text-scale-decrease))
      ;; Assert
      (should (eq (plist-get (car requests) :direction) :decrease)))))

;;;; ---- Feed selection (reply to a response, roll back to a prompt) -------

(defvar zettel-workspace-test-input--selection-kind nil
  "The selection kind the stubbed host watch reports for the composer's workspace.")

(defvar zettel-workspace-test-input--select-requests nil
  "Every `SelectFeedRow' request the stubbed rpc received, newest first.")

(defmacro zettel-workspace-test-input--with-select (answer &rest body)
  "Run BODY in a composer whose `SelectFeedRow' answers ANSWER.
ANSWER is `(:response PLIST)' or `(:failure DETAIL)'; nil answers nothing.
The host watch's selection kind is
`zettel-workspace-test-input--selection-kind'."
  (declare (indent 1))
  `(zettel-workspace-test-input--with
     (let ((zettel-workspace-test-input--select-requests nil)
           (zettel-workspace-test-input--selection-kind nil)
           (answer ,answer))
       (cl-letf (((symbol-function 'zettel-workspace-host-selection)
                  (lambda (_ws) zettel-workspace-test-input--selection-kind))
                 ((symbol-function 'zettel-workspace-rpc-select-feed-row)
                  (lambda (_conn request &rest keys)
                    (push request zettel-workspace-test-input--select-requests)
                    (pcase (car answer)
                      (:response (funcall (plist-get keys :on-response) (cadr answer)))
                      (:failure (funcall (plist-get keys :on-failure) (cadr answer)))))))
         ,@body))))

(defmacro zettel-workspace-test-input--with-open-image (answer &rest body)
  "Run BODY in a composer whose `OpenFeedImage' answers ANSWER.
ANSWER is `(:response PLIST)' or `(:failure DETAIL)'.  Each request the
stubbed rpc received is pushed onto `requests'."
  (declare (indent 1))
  `(zettel-workspace-test-input--with
     (let ((requests nil)
           (answer ,answer))
       (cl-letf (((symbol-function 'zettel-workspace-rpc-open-feed-image)
                  (lambda (_conn request &rest keys)
                    (push request requests)
                    (pcase (car answer)
                      (:response (funcall (plist-get keys :on-response) (cadr answer)))
                      (:failure (funcall (plist-get keys :on-failure) (cadr answer)))))))
         ,@body))))

(ert-deftest zettel-workspace-test-input-open-feed-image-sends-the-composer-image ()
  "A composer image click sends the composer arm, the ImageBlock the send would
carry."
  (zettel-workspace-test-input--with-open-image '(:response (:arm :success :value nil))
    ;; Act
    (zettel-workspace--input-open-feed-image "ws-one" '(:path "/w/clip.png" :media-type "image/png"))
    ;; Assert
    (should (equal (plist-get (car requests) :image)
                   '(:arm :composer
                     :value (:image (:location (:arm :path :value (:path "/w/clip.png"))
                                     :media-type "image/png")))))))

(ert-deftest zettel-workspace-test-input-open-feed-image-success-is-recorded-at-info ()
  "An opened image is recorded at INFO, naming its path."
  (zettel-workspace-test-input--with-open-image '(:response (:arm :success :value nil))
    (let ((infos nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        ;; Act
        (zettel-workspace--input-open-feed-image "ws-one" '(:path "/w/clip.png" :media-type "image/png")))
      ;; Assert
      (should (member "elisp.input.open-feed-image-answered ws=ws-one path=/w/clip.png" infos)))))

(ert-deftest zettel-workspace-test-input-open-feed-image-refusal-flashes-its-detail ()
  "An unservable image is refused, flashed with the daemon's detail."
  (zettel-workspace-test-input--with-open-image
      '(:response (:arm :error :value (:cause (:arm :unservable :value (:detail "not absolute")))))
    ;; Act
    (zettel-workspace--input-open-feed-image "ws-one" '(:path "clip.png" :media-type "image/png"))
    ;; Assert
    (should (string-match-p "image: cannot be shown (not absolute)" (or (zettel-workspace-test-input--notice) "")))))

(ert-deftest zettel-workspace-test-input-open-feed-image-failure-flashes ()
  "An open the daemon never answered flashes the composer."
  (zettel-workspace-test-input--with-open-image '(:failure (:kind :transport :message "down"))
    ;; Act
    (zettel-workspace--input-open-feed-image "ws-one" '(:path "/w/clip.png" :media-type "image/png"))
    ;; Assert
    (should (string-match-p "image: the daemon did not answer" (or (zettel-workspace-test-input--notice) "")))))

(defun zettel-workspace-test-input--select-outcome (arm)
  "A `SelectFeedRow' success answer whose outcome is ARM."
  (list :response
        (list :arm :success
              :value (list :outcome (list :arm arm :value nil)))))

(defconst zettel-workspace-test-input--select-refused
  '(:response (:arm :error :value (:cause (:arm :unknown-workspace :value nil))))
  "A `SelectFeedRow' refusal answer.")

(defun zettel-workspace-test-input--notice ()
  "Return the newest notice the composer handed its page, or nil."
  (car zettel-workspace-test-input--notices))

(defun zettel-workspace-test-input--last-move ()
  "Return the move of the last `SelectFeedRow' request sent."
  (plist-get (car zettel-workspace-test-input--select-requests) :move))

(ert-deftest zettel-workspace-test-input-turn-boundary-select-prev-is-a-command ()
  "The `M-s-k' target is a real interactive command."
  (should (commandp #'zettel-workspace-turn-boundary-select-prev)))

(ert-deftest zettel-workspace-test-input-turn-boundary-select-next-is-a-command ()
  "The `M-s-j' target is a real interactive command."
  (should (commandp #'zettel-workspace-turn-boundary-select-next)))

(ert-deftest zettel-workspace-test-input-selection-escape-is-a-command ()
  "The command-mode escape target is a real interactive command."
  (should (commandp #'zettel-workspace-input-selection-escape)))

(ert-deftest zettel-workspace-test-input-meta-super-k-steps-turn-boundaries-older ()
  "`M-s-k' in the composer is bound to the older (upward) step, in both states."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "M-s-k"))
              #'zettel-workspace-turn-boundary-select-prev)))

(ert-deftest zettel-workspace-test-input-meta-super-j-steps-turn-boundaries-newer ()
  "`M-s-j' in the composer is bound to the newer (downward) step, in both states."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "M-s-j"))
              #'zettel-workspace-turn-boundary-select-next)))

(ert-deftest zettel-workspace-test-input-old-selection-chords-are-unbound ()
  "The retired selection chords no longer step the selection in the composer."
  (dolist (key '("C-S-p" "C-S-n"))
    (should-not (lookup-key zettel-workspace-input-mode-map (kbd key)))))

(ert-deftest zettel-workspace-test-input-turn-boundary-select-prev-steps-older ()
  "`M-s-k' asks the daemon to step the turn boundaries OLDER."
  (zettel-workspace-test-input--with-select (zettel-workspace-test-input--select-outcome :selected)
    ;; Act
    (zettel-workspace-turn-boundary-select-prev)
    ;; Assert
    (should (equal (zettel-workspace-test-input--last-move)
                   '(:arm :turn-boundary :value (:direction :older))))))

(ert-deftest zettel-workspace-test-input-turn-boundary-select-next-steps-newer ()
  "`M-s-j' asks the daemon to step the turn boundaries NEWER."
  (zettel-workspace-test-input--with-select (zettel-workspace-test-input--select-outcome :selected)
    ;; Act
    (zettel-workspace-turn-boundary-select-next)
    ;; Assert
    (should (equal (zettel-workspace-test-input--last-move)
                   '(:arm :turn-boundary :value (:direction :newer))))))

(ert-deftest zettel-workspace-test-input-a-turn-boundary-step-reports-the-feed-navigated ()
  "A step through the feed\='s turn boundaries is the user moving through the feed."
  (zettel-workspace-test-input--with-select (zettel-workspace-test-input--select-outcome :selected)
    ;; Act
    (zettel-workspace-turn-boundary-select-next)
    ;; Assert
    (should (equal zettel-workspace-test-input--interactions '(("ws-one" :feed-navigated))))))

(ert-deftest zettel-workspace-test-input-select-addresses-this-workspace ()
  "A step names its workspace by the daemon-minted ref."
  (zettel-workspace-test-input--with-select (zettel-workspace-test-input--select-outcome :selected)
    ;; Act
    (zettel-workspace-turn-boundary-select-prev)
    ;; Assert
    (should (equal (plist-get (car zettel-workspace-test-input--select-requests) :workspace)
                   zettel-workspace-test-input--ref))))

(ert-deftest zettel-workspace-test-input-step-with-nothing-selectable-flashes ()
  "A step that finds no prompt or final response says so."
  (zettel-workspace-test-input--with-select
      (zettel-workspace-test-input--select-outcome :nothing-selectable)
    ;; Act
    (zettel-workspace-turn-boundary-select-prev)
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice)
                   "selection: no prompt or final response to select"))))

(ert-deftest zettel-workspace-test-input-selected-step-flashes-nothing ()
  "A step that lands on a row leaves the composer quiet."
  (zettel-workspace-test-input--with-select (zettel-workspace-test-input--select-outcome :selected)
    ;; Act
    (zettel-workspace-turn-boundary-select-prev)
    ;; Assert
    (should-not (zettel-workspace-test-input--notice))))

(ert-deftest zettel-workspace-test-input-refused-step-flashes ()
  "A refused step flashes the composer under the selection prefix."
  (zettel-workspace-test-input--with-select zettel-workspace-test-input--select-refused
    ;; Act
    (zettel-workspace-turn-boundary-select-next)
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice) "selection: selection refused"))))

;;;; ---- Focusing the composer for a reply ----

(defmacro zettel-workspace-test-input--focusing (shown &rest body)
  "Run BODY with the composer in a second window when SHOWN, else in none.
The window lookup is stubbed to answer that window (or nil), the other
window is selected first, and `evil-insert-state' records the buffer it
ran in onto `insert-buffers'; every INFO record lands on `infos'."
  (declare (indent 1))
  `(zettel-workspace-test-input--with
     (save-window-excursion
       (delete-other-windows)
       (let* ((composer-window (and ,shown (split-window)))
              (insert-buffers nil)
              (infos nil))
         (when composer-window
           (set-window-buffer composer-window zettel-workspace-test-input--buffer))
         (cl-letf (((symbol-function 'zettel-workspace-window--panel-window)
                    (lambda (kind ws &optional _frame)
                      (and (eq kind :input) (equal ws "ws-one") composer-window)))
                   ((symbol-function 'evil-insert-state)
                    (lambda (&optional _arg) (push (current-buffer) insert-buffers)))
                   ((symbol-function 'zettel-workspace--emit-info)
                    (zettel-workspace-test--record-into infos)))
           ,@body)))))

(ert-deftest zettel-workspace-test-input-focus-for-reply-selects-the-composer-window ()
  "A shown composer takes the keyboard."
  (zettel-workspace-test-input--focusing t
    ;; Act
    (zettel-workspace-input-focus-for-reply "ws-one")
    ;; Assert
    (should (eq (selected-window) composer-window))))

(ert-deftest zettel-workspace-test-input-focus-for-reply-enters-insert-state-in-the-composer ()
  "The composer is put in insert state, in its own buffer."
  (zettel-workspace-test-input--focusing t
    ;; Act
    (zettel-workspace-input-focus-for-reply "ws-one")
    ;; Assert
    (should (equal insert-buffers (list zettel-workspace-test-input--buffer)))))

(ert-deftest zettel-workspace-test-input-focus-for-reply-answers-the-composer-window ()
  "The window that took the keyboard is the answer."
  (zettel-workspace-test-input--focusing t
    ;; Act / Assert
    (should (eq (zettel-workspace-input-focus-for-reply "ws-one") composer-window))))

(ert-deftest zettel-workspace-test-input-focus-for-reply-is-recorded-at-info ()
  "Taking the keyboard leaves an INFO record naming the outcome."
  (zettel-workspace-test-input--focusing t
    ;; Act
    (zettel-workspace-input-focus-for-reply "ws-one")
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "elisp.input.focus-for-reply ws=ws-one outcome=focused" m))
                     infos))))

(ert-deftest zettel-workspace-test-input-focus-for-reply-without-a-composer-window-moves-nothing ()
  "No composer on the frame leaves the selected window and evil state alone."
  (zettel-workspace-test-input--focusing nil
    ;; Arrange
    (let ((before (selected-window)))
      ;; Act
      (should-not (zettel-workspace-input-focus-for-reply "ws-one"))
      ;; Assert
      (should (equal (list (selected-window) insert-buffers) (list before nil))))))

(ert-deftest zettel-workspace-test-input-focus-for-reply-without-a-composer-window-is-recorded ()
  "No composer on the frame is recorded at INFO, naming why nothing moved."
  (zettel-workspace-test-input--focusing nil
    ;; Act
    (zettel-workspace-input-focus-for-reply "ws-one")
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "focus-for-reply ws=ws-one outcome=no-composer-window" m))
                     infos))))

(ert-deftest zettel-workspace-test-input-refused-step-is-logged ()
  "A refused step is logged at WARN with its cause."
  (zettel-workspace-test-input--with-select zettel-workspace-test-input--select-refused
    ;; Arrange
    (let ((warned nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        ;; Act
        (zettel-workspace-turn-boundary-select-prev))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "select-feed-row-refused.*unknown-workspace" m))
                       warned)))))

(ert-deftest zettel-workspace-test-input-failed-step-flashes ()
  "A step the daemon never answered flashes the composer."
  (zettel-workspace-test-input--with-select '(:failure (:kind :transport :message "down"))
    ;; Act
    (zettel-workspace-turn-boundary-select-prev)
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice) "selection: the daemon did not answer"))))

(ert-deftest zettel-workspace-test-input-failed-step-is-logged ()
  "A step the daemon never answered is logged at WARN with the detail."
  (zettel-workspace-test-input--with-select '(:failure (:kind :transport :message "down"))
    ;; Arrange
    (let ((warned nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        ;; Act
        (zettel-workspace-turn-boundary-select-next))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "select-feed-row-failure.*down" m))
                       warned)))))

(ert-deftest zettel-workspace-test-input-unknown-answer-arm-is-logged-as-error ()
  "An answer arm the composer does not know is an ERROR, never silence."
  (zettel-workspace-test-input--with-select '(:response (:arm :accepted :value nil))
    ;; Arrange
    (let ((errors nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace-turn-boundary-select-next))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "select-feed-row-unknown-arm" m))
                       errors)))))

(ert-deftest zettel-workspace-test-input-step-without-a-ref-sends-nothing ()
  "A workspace not registered yet sends no step."
  (zettel-workspace-test-input--with-select (zettel-workspace-test-input--select-outcome :selected)
    ;; Arrange
    (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
      ;; Act
      (zettel-workspace-turn-boundary-select-prev))
    ;; Assert
    (should-not zettel-workspace-test-input--select-requests)))

(ert-deftest zettel-workspace-test-input-step-without-a-ref-flashes ()
  "A workspace not registered yet says so under the step's prefix."
  (zettel-workspace-test-input--with-select (zettel-workspace-test-input--select-outcome :selected)
    ;; Arrange
    (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
      ;; Act
      (zettel-workspace-turn-boundary-select-prev))
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice) "selection: workspace not ready"))))

(ert-deftest zettel-workspace-test-input-step-without-a-connection-flashes ()
  "No daemon connection says so under the step's prefix."
  (zettel-workspace-test-input--with-select (zettel-workspace-test-input--select-outcome :selected)
    ;; Arrange
    (cl-letf (((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) nil))
              ((symbol-function 'zettel-workspace-link-primary) (lambda () nil)))
      ;; Act
      (zettel-workspace-turn-boundary-select-prev))
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice) "selection: no daemon connection"))))

(ert-deftest zettel-workspace-test-input-submit-carries-no-reply-target ()
  "A submit names no reply target: the daemon applies its own selection."
  (zettel-workspace-test-input--with-select nil
    ;; Arrange
    (setq zettel-workspace-test-input--selection-kind :response)
    (zettel-workspace-test-input--type "reply text")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not (plist-member (zettel-workspace-test-input--request)
                              :reference-response-feedid))))

(ert-deftest zettel-workspace-test-input-successful-submit-sends-no-clear ()
  "An accepted submit leaves ending the selection to the daemon."
  (zettel-workspace-test-input--with-select nil
    ;; Arrange
    (setq zettel-workspace-test-input--selection-kind :response)
    (zettel-workspace-test-input--type "reply")
    ;; Act (harness answers with a minted turn)
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should-not zettel-workspace-test-input--select-requests)))

(ert-deftest zettel-workspace-test-input-escape-without-selection-delegates ()
  "Escape keeps its ordinary meaning when nothing is selected."
  (zettel-workspace-test-input--with-select nil
    ;; Arrange
    (setq zettel-workspace-test-input--selection-kind :none)
    (let ((defaulted 0))
      (cl-letf (((symbol-function 'zettel-workspace--input-escape-default)
                 (lambda () (cl-incf defaulted))))
        ;; Act
        (let ((last-command 'zettel-workspace-input-selection-escape))
          (zettel-workspace-input-selection-escape)))
      ;; Assert
      (should (= defaulted 1)))))

(ert-deftest zettel-workspace-test-input-escape-before-any-push-delegates ()
  "With no selection push yet, escape keeps its ordinary meaning."
  (zettel-workspace-test-input--with-select nil
    ;; Arrange
    (setq zettel-workspace-test-input--selection-kind nil)
    (let ((defaulted 0))
      (cl-letf (((symbol-function 'zettel-workspace--input-escape-default)
                 (lambda () (cl-incf defaulted))))
        ;; Act
        (zettel-workspace-input-selection-escape))
      ;; Assert
      (should (= defaulted 1)))))

(ert-deftest zettel-workspace-test-input-first-escape-warns ()
  "The first command-mode escape over a selection only WARNS."
  (zettel-workspace-test-input--with-select nil
    ;; Arrange
    (setq zettel-workspace-test-input--selection-kind :prompt)
    ;; Act -- the preceding command was a step, not another escape.
    (let ((last-command 'zettel-workspace-turn-boundary-select-prev))
      (zettel-workspace-input-selection-escape))
    ;; Assert
    (should (member "selection: press escape again to clear the selection"
                    zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-test-input-first-escape-is-recorded-at-info ()
  "The armed first escape is a user's act: recorded at INFO, never WARN."
  (zettel-workspace-test-input--with-select nil
    ;; Arrange
    (setq zettel-workspace-test-input--selection-kind :prompt)
    (zettel-workspace-test-input--capturing-rungs
      ;; Act
      (let ((last-command 'zettel-workspace-turn-boundary-select-prev))
        (zettel-workspace-input-selection-escape))
      ;; Assert
      (should (cl-some (lambda (m) (string-prefix-p "elisp.input.selection-escape-armed" m))
                       zettel-workspace-test-input--info))
      (should-not zettel-workspace-test-input--warn))))

(ert-deftest zettel-workspace-test-input-first-escape-sends-nothing ()
  "The first command-mode escape over a selection clears nothing."
  (zettel-workspace-test-input--with-select nil
    ;; Arrange
    (setq zettel-workspace-test-input--selection-kind :response)
    ;; Act
    (let ((last-command 'zettel-workspace-turn-boundary-select-prev))
      (zettel-workspace-input-selection-escape))
    ;; Assert
    (should-not zettel-workspace-test-input--select-requests)))

(ert-deftest zettel-workspace-test-input-second-consecutive-escape-sends-clear ()
  "Two consecutive escapes over a selection send CLEAR."
  (zettel-workspace-test-input--with-select (zettel-workspace-test-input--select-outcome :none)
    ;; Arrange
    (setq zettel-workspace-test-input--selection-kind :prompt)
    ;; Act -- the preceding command was the escape itself.
    (let ((last-command 'zettel-workspace-input-selection-escape))
      (zettel-workspace-input-selection-escape))
    ;; Assert
    (should (equal (zettel-workspace-test-input--last-move) '(:arm :clear :value nil)))))

(ert-deftest zettel-workspace-test-input-refused-clear-flashes ()
  "A refused clear flashes the composer under the selection prefix."
  (zettel-workspace-test-input--with-select zettel-workspace-test-input--select-refused
    ;; Arrange
    (setq zettel-workspace-test-input--selection-kind :response)
    ;; Act
    (let ((last-command 'zettel-workspace-input-selection-escape))
      (zettel-workspace-input-selection-escape))
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice) "selection: selection refused"))))

(ert-deftest zettel-workspace-test-input-non-consecutive-escape-rearms ()
  "A command-mode key between two escapes resets the consecutive count.
The second escape is treated as a FIRST again -- it warns, never clears."
  (zettel-workspace-test-input--with-select nil
    ;; Arrange
    (setq zettel-workspace-test-input--selection-kind :response)
    ;; Act -- an intervening command ran as `last-command'.
    (let ((last-command 'zettel-workspace-turn-boundary-select-next))
      (zettel-workspace-input-selection-escape))
    ;; Assert
    (should-not zettel-workspace-test-input--select-requests)))

;;;; ---- The shared history save and composer fill -----------------------

(ert-deftest zettel-workspace-test-input-save-to-history-pushes-resets-and-saves ()
  "The shared save pushes the composer's text, resets browsing, and persists."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "draft")
    (let (calls)
      (cl-letf (((symbol-function 'zettel-workspace--history-push)
                 (lambda (&optional _text) (push (list :push (buffer-string)) calls)))
                ((symbol-function 'zettel-workspace--history-reset) (lambda () (push :reset calls)))
                ((symbol-function 'zettel-workspace--history-save) (lambda (ws) (push (list :save ws) calls))))
        ;; Act
        (with-current-buffer zettel-workspace-test-input--buffer
          (zettel-workspace--input-save-to-history "ws-one")))
      ;; Assert
      (should (equal (nreverse calls) '((:push "draft") :reset (:save "ws-one")))))))

(ert-deftest zettel-workspace-test-input-discard-saves-through-the-shared-save ()
  "The discard saves the composer through the one shared save."
  (zettel-workspace-test-input--with
    ;; Arrange
    (let (saved)
      (cl-letf (((symbol-function 'zettel-workspace--input-save-to-history)
                 (lambda (ws &optional discard) (push (list ws discard) saved))))
        ;; Act
        (with-current-buffer zettel-workspace-test-input--buffer
          (zettel-workspace-discard-input)))
      ;; Assert: saved once, as a discard.
      (should (equal saved '(("ws-one" t)))))))

(defun zettel-workspace-test-input--said (&rest blocks)
  "A decoded UserSaid holding BLOCKS."
  (list :content (list :blocks blocks)))

(defun zettel-workspace-test-input--text-block (text)
  "A decoded text block saying TEXT."
  (list :arm :text :value (list :text text)))

(defun zettel-workspace-test-input--path-image (path)
  "A decoded image block at host PATH."
  (list :arm :image :value (list :location (list :arm :path :value (list :path path))
                                 :media-type "image/png")))

(defun zettel-workspace-test-input--url-image (url)
  "A decoded image block by URL."
  (list :arm :image :value (list :location (list :arm :url :value (list :url url))
                                 :media-type "image/png")))

(ert-deftest zettel-workspace-test-input-said-parts-joins-adjacent-text-blocks ()
  "Two adjacent text blocks are one run of words, joined by a newline."
  (should (equal (zettel-workspace--input-said-parts
                  (zettel-workspace-test-input--said (zettel-workspace-test-input--text-block "one")
                                               (zettel-workspace-test-input--text-block "two")))
                 '(:parts ("one\ntwo") :dropped 0))))

(ert-deftest zettel-workspace-test-input-said-parts-drops-a-reply-quote ()
  "The daemon's quote of a replied-to bubble is not put back; it is counted
dropped."
  (should (equal (zettel-workspace--input-said-parts
                  '(:content (:blocks ((:arm :quote :value (:text "> hi" :quoted-row "r1"))
                                       (:arm :text :value (:text "and this"))))))
                 '(:parts ("and this") :dropped 1))))

(ert-deftest zettel-workspace-test-input-said-parts-keeps-images-between-the-words ()
  "A path image is a part in its place, splitting the words around it."
  (should (equal (zettel-workspace--input-said-parts
                  (zettel-workspace-test-input--said (zettel-workspace-test-input--text-block "one")
                                               (zettel-workspace-test-input--path-image "/a.png")
                                               (zettel-workspace-test-input--text-block "two")))
                 '(:parts ("one" (:path "/a.png" :media-type "image/png") "two") :dropped 0))))

(ert-deftest zettel-workspace-test-input-said-parts-counts-url-images-dropped ()
  "An image by URL cannot go in the composer: it is counted as dropped."
  (should (equal (zettel-workspace--input-said-parts
                  (zettel-workspace-test-input--said (zettel-workspace-test-input--url-image "https://x/i.png")))
                 '(:parts nil :dropped 1))))

(ert-deftest zettel-workspace-test-input-said-parts-counts-unsupported-dropped ()
  "A block the schema does not model is counted as dropped."
  (should (equal (plist-get (zettel-workspace--input-said-parts
                             (zettel-workspace-test-input--said '(:arm :unsupported :value (:kind "x"))))
                            :dropped)
                 1)))

(ert-deftest zettel-workspace-test-input-a-said-round-trips-through-the-composer ()
  "What the composer sends, refilled into it, is what it held: one shape both ways."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--compose "one " '("/tmp/a.png") " two")
    (let ((held (with-current-buffer zettel-workspace-test-input--buffer (zettel-workspace--input-parts))))
      ;; Act
      (zettel-workspace--input-fill-said "ws-one" zettel-workspace-test-input--buffer
                                   (zettel-workspace--input-said held)
                                   (plist-get (zettel-workspace--input-said-parts
                                               (zettel-workspace--input-said held))
                                              :parts))
      ;; Assert
      (should (equal (with-current-buffer zettel-workspace-test-input--buffer (zettel-workspace--input-parts))
                     held)))))

;;;; ---- Rollback --------------------------------------------------------

(defvar zettel-workspace-test-input--plan-answer nil
  "What the stubbed PlanRollback answers: (:response R), (:failure DETAIL).")

(defvar zettel-workspace-test-input--roll-back-answer nil
  "What the stubbed RollBack answers: (:response R) or (:failure DETAIL).")

(defvar zettel-workspace-test-input--rollback-calls nil
  "Every rollback rpc the stubs received, newest first: (VERB REQUEST).")

(defvar zettel-workspace-test-input--list-answer nil
  "What the stubbed ListRollbackPrompts answers: (:response R) or (:failure
DETAIL).")

(defvar zettel-workspace-test-input--asked nil
  "The y/n question the stubbed `y-or-n-p' was asked.")

(defvar zettel-workspace-test-input--warned nil
  "Messages the stubbed `zettel-workspace--warn' received, newest first.")

(defvar zettel-workspace-test-input--infoed nil
  "Messages the stubbed `zettel-workspace--info' received, newest first.")

(defmacro zettel-workspace-test-input--with-rollback (plan confirm roll-back &rest body)
  "Run BODY in a composer whose PlanRollback answers PLAN.
CONFIRM is what the y/n question answers; ROLL-BACK is RollBack's answer."
  (declare (indent 3))
  `(zettel-workspace-test-input--with
     (let ((zettel-workspace-test-input--plan-answer ,plan)
           (zettel-workspace-test-input--roll-back-answer ,roll-back)
           (zettel-workspace-test-input--rollback-calls nil)
           (zettel-workspace-test-input--asked nil)
           (zettel-workspace-test-input--warned nil)
           (zettel-workspace-test-input--infoed nil)
           (confirm ,confirm))
       (cl-letf (((symbol-function 'zettel-workspace-rpc-plan-rollback-sync)
                  (lambda (_conn request &optional _timeout)
                    (push (list :plan request) zettel-workspace-test-input--rollback-calls)
                    (pcase (car zettel-workspace-test-input--plan-answer)
                      (:response (cadr zettel-workspace-test-input--plan-answer))
                      (:failure (signal 'zettel-workspace-connect-error
                                        (cadr zettel-workspace-test-input--plan-answer))))))
                 ((symbol-function 'zettel-workspace-rpc-list-rollback-prompts-sync)
                  (lambda (_conn request &optional _timeout)
                    (push (list :list request) zettel-workspace-test-input--rollback-calls)
                    (pcase (car zettel-workspace-test-input--list-answer)
                      (:response (cadr zettel-workspace-test-input--list-answer))
                      (:failure (signal 'zettel-workspace-connect-error
                                        (cadr zettel-workspace-test-input--list-answer))))))
                 ((symbol-function 'zettel-workspace-rpc-roll-back)
                  (lambda (_conn request &rest keys)
                    (push (list :roll-back request) zettel-workspace-test-input--rollback-calls)
                    (pcase (car zettel-workspace-test-input--roll-back-answer)
                      (:response (funcall (plist-get keys :on-response)
                                          (cadr zettel-workspace-test-input--roll-back-answer)))
                      (:failure (funcall (plist-get keys :on-failure)
                                         (cadr zettel-workspace-test-input--roll-back-answer))))))
                 ((symbol-function 'y-or-n-p)
                  (lambda (prompt) (setq zettel-workspace-test-input--asked prompt) confirm))
                 ((symbol-function 'zettel-workspace--emit-warn)
                  (zettel-workspace-test--record-into zettel-workspace-test-input--warned))
                 ((symbol-function 'zettel-workspace--emit-info)
                  (zettel-workspace-test--record-into zettel-workspace-test-input--infoed)))
         ,@body))))

(defun zettel-workspace-test-input--plan (&rest overrides)
  "A decoded plan, with OVERRIDES (a plist) replacing its fields."
  (let ((plan (list :token '(:value "tok-1")
                    :target '(:chosen :latest :excerpt "fix the bug" :prompts-dropped 1)
                    :files '(:arm :kept :value nil)
                    :interrupt nil
                    :drop-queued nil)))
    (while overrides
      (setq plan (plist-put plan (pop overrides) (pop overrides))))
    plan))

(defun zettel-workspace-test-input--plan-answer (plan)
  "A PlanRollback success answering PLAN."
  (list :response (list :arm :success :value (list :outcome (list :arm :plan :value plan)))))

(defun zettel-workspace-test-input--done (said &optional files)
  "A RollBack success handing back SAID, FILES restored when non-nil."
  (list :response (list :arm :success
                        :value (list :prompt said
                                     :files-restored (and files (list :files files))))))

(defun zettel-workspace-test-input--refusal (arm &optional value)
  "A refusal answer of ARM carrying VALUE."
  (list :response (list :arm :error :value (list :cause (list :arm arm :value value)))))

(defun zettel-workspace-test-input--roll-back-sent ()
  "The RollBack request sent, or nil."
  (cadr (assq :roll-back zettel-workspace-test-input--rollback-calls)))

(defun zettel-workspace-test-input--face-of (text sub)
  "The face TEXT wears where SUB begins in it."
  (let ((at (string-search sub text)))
    (and at (get-text-property at 'face text))))

(ert-deftest zettel-workspace-test-input-rollback-keep-files-is-a-command ()
  "The `C-c C-RET' target is a real interactive command."
  (should (commandp #'zettel-workspace-rollback-keep-files)))

(ert-deftest zettel-workspace-test-input-c-c-c-return-rolls-back-keeping-files ()
  "`C-c C-RET' in the composer rolls back keeping files."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "C-c C-<return>"))
              #'zettel-workspace-rollback-keep-files)))

(ert-deftest zettel-workspace-test-input-rollback-leaves-c-c-c-k-alone ()
  "`C-c C-k' still only interrupts."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "C-c C-k"))
              #'zettel-workspace-interrupt-turn)))

(ert-deftest zettel-workspace-test-input-rollback-keep-plans-keep-files ()
  "`C-c C-RET' asks for a plan that keeps files."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) nil nil
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (plist-get (cadr (assq :plan zettel-workspace-test-input--rollback-calls)) :files)
                   '(:arm :keep-files :value nil)))))

(ert-deftest zettel-workspace-test-input-rollback-nothing-flashes ()
  "Nothing to roll back says so and asks nothing."
  (zettel-workspace-test-input--with-rollback
      '(:response (:arm :success :value (:outcome (:arm :nothing-to-roll-back :value nil))))
      t nil
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (list (zettel-workspace-test-input--notice) zettel-workspace-test-input--asked)
                   '("rollback: no prompt to roll back to" nil)))))

(ert-deftest zettel-workspace-test-input-rollback-asks-nothing ()
  "A rollback asks no y/n question."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) nil
      (zettel-workspace-test-input--done (zettel-workspace-test-input--said))
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should-not zettel-workspace-test-input--asked)))

(ert-deftest zettel-workspace-test-input-rollback-without-answer-still-rolls-back ()
  "A rollback sends RollBack at once, whatever a y/n stub would answer."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) nil
      (zettel-workspace-test-input--done (zettel-workspace-test-input--said))
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (zettel-workspace-test-input--roll-back-sent))))

(ert-deftest zettel-workspace-test-input-rollback-echoes-the-token ()
  "RollBack carries the plan's token, verbatim."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--done (zettel-workspace-test-input--said))
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (zettel-workspace-test-input--roll-back-sent)
                   (list :workspace zettel-workspace-test-input--ref :token '(:value "tok-1"))))))

(ert-deftest zettel-workspace-test-input-rollback-done-saves-the-draft-to-history ()
  "The composer's contents are saved to its history before the refill."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--done
       (zettel-workspace-test-input--said (zettel-workspace-test-input--text-block "old prompt")))
    ;; Arrange -- the harness stubs the history ring itself, so the shared
    ;; save is observed with what the composer held when it ran.
    (zettel-workspace-test-input--type "my draft")
    (let (saved)
      (cl-letf (((symbol-function 'zettel-workspace--input-save-to-history)
                 (lambda (ws) (push (list ws (buffer-string)) saved))))
        ;; Act
        (zettel-workspace-rollback-keep-files))
      ;; Assert
      (should (equal saved '(("ws-one" "my draft")))))))

(ert-deftest zettel-workspace-test-input-rollback-done-refills-the-composer ()
  "The composer holds the rolled-back prompt's words."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--done
       (zettel-workspace-test-input--said (zettel-workspace-test-input--text-block "line one")
                                    (zettel-workspace-test-input--text-block "line two")))
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) "line one\nline two"))))

(ert-deftest zettel-workspace-test-input-rollback-of-the-first-prompt-refills-the-composer ()
  "Rolling back a conversation's first prompt, after its turn ended, refills
the composer with it like any other rollback, and warns nothing."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer
       (zettel-workspace-test-input--plan
        :target '(:chosen :selected :excerpt "the first prompt" :prompts-dropped 3)))
      t
      (zettel-workspace-test-input--done
       (zettel-workspace-test-input--said (zettel-workspace-test-input--text-block "the first prompt")))
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) "the first prompt"))
    (should-not zettel-workspace-test-input--warned)))

(ert-deftest zettel-workspace-test-input-rollback-done-puts-path-images-in-their-place ()
  "The rolled-back prompt's path images return to the composer among its words."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--done
       (zettel-workspace-test-input--said (zettel-workspace-test-input--text-block "see")
                                    (zettel-workspace-test-input--path-image "/tmp/a.png")
                                    (zettel-workspace-test-input--text-block "this")))
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (with-current-buffer zettel-workspace-test-input--buffer (zettel-workspace--input-parts))
                   '("see" (:path "/tmp/a.png" :media-type "image/png") "this")))))

(ert-deftest zettel-workspace-test-input-rollback-done-says-done ()
  "A rollback that restored no files says it is done."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--done (zettel-workspace-test-input--said))
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (member "rollback: done" zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-test-input-rollback-done-drops-a-url-image-with-a-flash ()
  "An image by URL cannot be attached: the composer says it was dropped."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--done
       (zettel-workspace-test-input--said (zettel-workspace-test-input--url-image "https://x/i.png")))
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice)
                   "rollback: 1 image could not be attached and was dropped"))))

(ert-deftest zettel-workspace-test-input-rollback-done-logs-a-dropped-url-image ()
  "A dropped URL image is logged at WARN."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--done
       (zettel-workspace-test-input--said (zettel-workspace-test-input--url-image "https://x/i.png")))
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "rollback-attachments-dropped.*count=1" m))
                     zettel-workspace-test-input--warned))))

(defconst zettel-workspace-test-input--rollback-refusal-flashes
  '((:unknown-workspace nil "rollback: the daemon does not know this workspace")
    (:workspace-ref-mismatch (:registry-dir "/w")
     "rollback: the daemon holds this workspace under another directory")
    (:transferring-away (:address "127.0.0.1:9")
     "rollback: the workspace is moving to another daemon; press the key again")
    (:not-yet-adopted nil "rollback: the daemon is still taking this workspace over; press the key again")
    (:plan-stale nil "rollback: the conversation changed; press the key again")
    (:no-session nil "rollback: there is no running session to roll back")
    (:prompt-not-recorded nil "rollback: the conversation holds no record of that prompt")
    (:unseen-prompt nil "rollback: a later prompt the feed never showed would be dropped")
    (:files-not-restorable (:vendor-message "no checkpoint")
     "rollback: files can't be restored to that prompt: no checkpoint"))
  "Each RollBack refusal arm, its payload, and the flash it must draw.")

(ert-deftest zettel-workspace-test-input-rollback-each-roll-back-refusal-flashes-its-arm ()
  "Every RollBack refusal flashes the composer with its arm in plain words."
  (dolist (case zettel-workspace-test-input--rollback-refusal-flashes)
    (zettel-workspace-test-input--with-rollback
        (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
        (zettel-workspace-test-input--refusal (nth 0 case) (nth 1 case))
      ;; Act
      (zettel-workspace-rollback-keep-files)
      ;; Assert
      (should (equal (zettel-workspace-test-input--notice) (nth 2 case))))))

(ert-deftest zettel-workspace-test-input-rollback-roll-back-refusal-is-logged ()
  "A RollBack refusal that answers with the conversation's state is logged at INFO."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--refusal :plan-stale)
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "rollback-refused.*verb=roll-back.*plan-stale" m))
                     zettel-workspace-test-input--infoed))
    (should-not zettel-workspace-test-input--warned)))

(ert-deftest zettel-workspace-test-input-rollback-unseen-prompt-refusal-is-ordinary ()
  "A rollback that would drop an unseen prompt is refused as an ordinary answer:
INFO, never WARN.
The reader asked for it and the flash tells them why it cannot be."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--refusal :unseen-prompt)
    ;; Arrange
    (zettel-workspace-test-input--type "new words")
    ;; Act
    (zettel-workspace--input-rollback "ws-one" :keep-files nil (zettel-workspace-test-input--resend-of "new words"))
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "rollback-refused.*verb=roll-back.*unseen-prompt" m))
                     zettel-workspace-test-input--infoed))
    (should-not zettel-workspace-test-input--warned)
    (should (equal (zettel-workspace-test-input--notice)
                   "rollback: a later prompt the feed never showed would be dropped"))))

(ert-deftest zettel-workspace-test-input-rollback-disagreement-refusal-is-a-warning ()
  "A RollBack refusal saying the daemon does not know the workspace is logged at
WARN."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--refusal :unknown-workspace)
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "rollback-refused.*verb=roll-back.*unknown-workspace" m))
                     zettel-workspace-test-input--warned))
    (should-not (cl-some (lambda (m) (string-match-p "rollback-refused" m))
                         zettel-workspace-test-input--infoed))))

(defconst zettel-workspace-test-input--rollback-refusal-levels
  '((:unknown-workspace warn)
    (:workspace-ref-mismatch warn)
    (:transferring-away info)
    (:not-yet-adopted info)
    (:plan-stale info)
    (:no-session info)
    (:prompt-not-reachable info)
    (:prompt-not-recorded warn)
    (:unseen-prompt info)
    (:files-not-restorable info)
    (:an-arm-nobody-knows warn))
  "Each rollback refusal arm and the level its record must be written at.")

(ert-deftest zettel-workspace-test-input-rollback-refusal-level-of-each-arm ()
  "Each refusal arm is recorded at its level; an arm the table lacks is a WARN."
  (dolist (case zettel-workspace-test-input--rollback-refusal-levels)
    ;; Act + Assert
    (should (equal (list (nth 0 case)
                         (zettel-workspace--input-rollback-refusal-level (list :arm (nth 0 case) :value nil)))
                   case))))

(ert-deftest zettel-workspace-test-input-rollback-refused-leaves-the-composer ()
  "A refused rollback leaves the composer as it was."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--refusal :unseen-prompt)
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) "my draft"))))

(ert-deftest zettel-workspace-test-input-rollback-plan-refusal-flashes ()
  "A PlanRollback refusal flashes its arm in plain words."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--refusal :not-yet-adopted) t nil
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice)
                   "rollback: the daemon is still taking this workspace over; press the key again"))))

(ert-deftest zettel-workspace-test-input-rollback-plan-refusal-asks-nothing ()
  "A refused plan asks no question."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--refusal :unknown-workspace) t nil
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should-not zettel-workspace-test-input--asked)))

(ert-deftest zettel-workspace-test-input-rollback-plan-transport-failure-flashes ()
  "A plan the daemon never answered flashes the composer."
  (zettel-workspace-test-input--with-rollback
      '(:failure (:kind :transport :message "down")) t nil
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice) "rollback: the daemon did not answer"))))

(ert-deftest zettel-workspace-test-input-rollback-plan-transport-failure-is-logged ()
  "A plan the daemon never answered is logged at WARN with the detail."
  (zettel-workspace-test-input--with-rollback
      '(:failure (:kind :transport :message "down")) t nil
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "rollback-failure.*verb=plan.*down" m))
                     zettel-workspace-test-input--warned))))

(ert-deftest zettel-workspace-test-input-rollback-roll-back-transport-failure-flashes ()
  "A RollBack the daemon never answered flashes the composer."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      '(:failure (:kind :transport :message "down"))
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice) "rollback: the daemon did not answer"))))

(ert-deftest zettel-workspace-test-input-rollback-without-a-ref-asks-nothing-of-the-daemon ()
  "A workspace not registered yet plans nothing, and says so."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t nil
    ;; Arrange
    (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
      ;; Act
      (zettel-workspace-rollback-keep-files))
    ;; Assert
    (should (equal (list (zettel-workspace-test-input--notice) zettel-workspace-test-input--rollback-calls)
                   '("rollback: workspace not ready" nil)))))

(ert-deftest zettel-workspace-test-input-rollback-without-a-connection-says-so ()
  "No daemon connection plans nothing, and says so."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t nil
    ;; Arrange
    (cl-letf (((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) nil))
              ((symbol-function 'zettel-workspace-link-primary) (lambda () nil)))
      ;; Act
      (zettel-workspace-rollback-keep-files))
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice) "rollback: no daemon connection"))))

(ert-deftest zettel-workspace-test-input-rollback-unknown-plan-arm-is-an-error ()
  "A PlanRollback answer arm the composer does not know is logged at ERROR."
  (zettel-workspace-test-input--with-rollback
      '(:response (:arm :accepted :value nil)) t nil
    ;; Arrange
    (let ((errors nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace-rollback-keep-files))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "rollback-unknown-arm.*verb=plan" m))
                       errors)))))

;;;; ---- The stop key's second press: the rollback offer -----------------

(defun zettel-workspace-test-input--entry (row text &optional sent-at-ms tokens fill)
  "A decoded RollbackPromptEntry for ROW."
  (list :prompt (list :value row) :text text
        :sent-at-ms sent-at-ms :context-tokens tokens :window-fill fill))

(defun zettel-workspace-test-input--listed (&rest entries)
  "A ListRollbackPrompts success answering ENTRIES."
  (list :response (list :arm :success :value (list :prompts entries))))

(defmacro zettel-workspace-test-input--picking (line &rest body)
  "Run BODY with `completing-read' answering the candidate starting with LINE.
The candidates offered are kept in `zettel-workspace-test-input--offered'."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'completing-read)
              (lambda (_prompt table &rest _)
                (setq zettel-workspace-test-input--offered (all-completions "" table))
                (cl-find-if (lambda (c) (string-prefix-p ,line c))
                            zettel-workspace-test-input--offered))))
     ,@body))

(defvar zettel-workspace-test-input--offered nil
  "The candidates the stubbed `completing-read' was offered.")

(ert-deftest zettel-workspace-test-input-rollback-offer-immediate-rolls-back-at-once ()
  "An immediate offer sends RollBack with its token and asks nothing."
  (zettel-workspace-test-input--with-rollback nil nil
      (zettel-workspace-test-input--done (zettel-workspace-test-input--said))
    ;; Act
    (zettel-workspace--input-rollback-offer "ws-one" '(:arm :immediate :value (:token (:value "tok-9"))))
    ;; Assert
    (should (equal (zettel-workspace-test-input--roll-back-sent)
                   (list :workspace zettel-workspace-test-input--ref :token '(:value "tok-9"))))
    (should-not zettel-workspace-test-input--asked)
    (should-not (assq :plan zettel-workspace-test-input--rollback-calls))))

(ert-deftest zettel-workspace-test-input-rollback-offer-immediate-refills-the-composer ()
  "The immediately rolled-back prompt lands in the composer."
  (zettel-workspace-test-input--with-rollback nil nil
      (zettel-workspace-test-input--done
       (zettel-workspace-test-input--said (zettel-workspace-test-input--text-block "fix it")))
    ;; Act
    (zettel-workspace--input-rollback-offer "ws-one" '(:arm :immediate :value (:token (:value "tok-9"))))
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) "fix it"))))

(ert-deftest zettel-workspace-test-input-rollback-offer-immediate-stale-flashes ()
  "A token the daemon finds stale flashes its refusal."
  (zettel-workspace-test-input--with-rollback nil nil
      (zettel-workspace-test-input--refusal :plan-stale)
    ;; Act
    (zettel-workspace--input-rollback-offer "ws-one" '(:arm :immediate :value (:token (:value "tok-9"))))
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice)
                   "rollback: the conversation changed; press the key again"))))

(ert-deftest zettel-workspace-test-input-rollback-offer-immediate-without-a-ref-sends-nothing ()
  "A workspace not registered yet rolls nothing back, and says so."
  (zettel-workspace-test-input--with-rollback nil nil nil
    ;; Arrange
    (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
      ;; Act
      (zettel-workspace--input-rollback-offer "ws-one" '(:arm :immediate :value (:token (:value "t")))))
    ;; Assert
    (should (equal (list (zettel-workspace-test-input--notice) zettel-workspace-test-input--rollback-calls)
                   '("rollback: workspace not ready" nil)))))

(ert-deftest zettel-workspace-test-input-rollback-offer-unknown-arm-is-an-error ()
  "An offer arm the composer does not know is logged at ERROR."
  (zettel-workspace-test-input--with-rollback nil nil nil
    (let ((errors nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace--input-rollback-offer "ws-one" '(:arm :later :value nil)))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "rollback-unknown-offer.*:later" m)) errors))
      (should-not zettel-workspace-test-input--rollback-calls))))

(ert-deftest zettel-workspace-test-input-rollback-offer-choose-plans-the-pick-by-name ()
  "Choosing lists the prompts, and the pick is planned by naming its row."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer
       (zettel-workspace-test-input--plan :target '(:chosen :named :excerpt "older" :prompts-dropped 2)))
      t (zettel-workspace-test-input--done (zettel-workspace-test-input--said))
    (let ((zettel-workspace-test-input--list-answer
           (zettel-workspace-test-input--listed (zettel-workspace-test-input--entry "p2" "newer")
                                          (zettel-workspace-test-input--entry "p1" "older"))))
      (zettel-workspace-test-input--picking " 2"
        ;; Act
        (zettel-workspace--input-rollback-offer "ws-one" '(:arm :choose :value nil))))
    ;; Assert
    (should (equal (plist-get (cadr (assq :plan zettel-workspace-test-input--rollback-calls)) :prompt)
                   '(:value "p1")))
    (should-not zettel-workspace-test-input--asked)
    (should (zettel-workspace-test-input--roll-back-sent))))

;; A QUIT IN THE PICKER IS THE READER CANCELLING (2026-11-16: escape in the
;; picker surfaced as "error in process sentinel: quit").
(ert-deftest zettel-workspace-test-input-rollback-offer-a-quit-in-the-picker-cancels-the-rollback ()
  "A quit while picking is said, with its record as the detail, plans nothing, and
is never raised."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer
       (zettel-workspace-test-input--plan :target '(:chosen :named :excerpt "older" :prompts-dropped 2)))
      t (zettel-workspace-test-input--done (zettel-workspace-test-input--said))
    (let ((zettel-workspace-test-input--list-answer
           (zettel-workspace-test-input--listed (zettel-workspace-test-input--entry "p1" "older")))
          (said nil))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (signal 'quit nil)))
                ((symbol-function 'zettel-workspace--user-message)
                 (lambda (ws fmt args &rest keys) (push (list ws (apply #'format fmt args) (plist-get keys :detail)) said))))
        ;; Act
        (zettel-workspace--input-rollback-offer "ws-one" '(:arm :choose :value nil)))
      ;; Assert
      (should (equal said '(("ws-one" "rollback cancelled" "elisp.input.rollback-dismissed ws=ws-one arm=:choose"))))
      (should-not (assq :plan zettel-workspace-test-input--rollback-calls)))))

(ert-deftest zettel-workspace-test-input-rollback-choose-offers-newest-first ()
  "The picker lists the prompts in the daemon's order, newest at the top."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) nil nil
    (let ((zettel-workspace-test-input--list-answer
           (zettel-workspace-test-input--listed (zettel-workspace-test-input--entry "p2" "newer")
                                          (zettel-workspace-test-input--entry "p1" "older"))))
      (zettel-workspace-test-input--picking " 1"
        ;; Act
        (zettel-workspace--input-rollback-choose "ws-one")))
    ;; Assert
    (should (equal (mapcar (lambda (c) (car (last (split-string c "  +"))))
                           zettel-workspace-test-input--offered)
                   '("newer" "older")))))

(ert-deftest zettel-workspace-test-input-rollback-choose-with-nothing-listed-flashes ()
  "An empty list reads nothing and says there is no prompt."
  (zettel-workspace-test-input--with-rollback nil nil nil
    (let ((zettel-workspace-test-input--list-answer (zettel-workspace-test-input--listed))
          (read nil))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (setq read t) nil)))
        ;; Act
        (zettel-workspace--input-rollback-choose "ws-one"))
      ;; Assert
      (should-not read)
      (should (equal (zettel-workspace-test-input--notice) "rollback: no prompt to roll back to")))))

(ert-deftest zettel-workspace-test-input-rollback-choose-refusal-flashes-and-warns ()
  "A ListRollbackPrompts refusal flashes and is logged at WARN."
  (zettel-workspace-test-input--with-rollback nil nil nil
    (let ((zettel-workspace-test-input--list-answer
           (zettel-workspace-test-input--refusal :unknown-workspace)))
      ;; Act
      (zettel-workspace--input-rollback-choose "ws-one"))
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice)
                   "rollback: the daemon does not know this workspace"))
    (should (cl-some (lambda (m) (string-match-p "rollback-refused.*verb=list" m))
                     zettel-workspace-test-input--warned))))

(ert-deftest zettel-workspace-test-input-rollback-choose-transport-failure-flashes ()
  "A ListRollbackPrompts the daemon never answers flashes and warns."
  (zettel-workspace-test-input--with-rollback nil nil nil
    (let ((zettel-workspace-test-input--list-answer '(:failure (:kind :transport :message "down"))))
      ;; Act
      (zettel-workspace--input-rollback-choose "ws-one"))
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice) "rollback: the daemon did not answer"))
    (should (cl-some (lambda (m) (string-match-p "rollback-failure.*verb=list" m))
                     zettel-workspace-test-input--warned))))

(ert-deftest zettel-workspace-test-input-rollback-choose-unknown-arm-is-an-error ()
  "A ListRollbackPrompts answer arm the composer does not know is logged at ERROR."
  (zettel-workspace-test-input--with-rollback nil nil nil
    (let ((zettel-workspace-test-input--list-answer '(:response (:arm :accepted :value nil)))
          (errors nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace--input-rollback-choose "ws-one"))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "rollback-unknown-arm.*verb=list" m)) errors)))))

(ert-deftest zettel-workspace-test-input-rollback-prompt-not-reachable-reads-plainly ()
  "A named prompt no longer reachable is said in plain words."
  (should (equal (zettel-workspace--input-rollback-refusal-text
                  '(:arm :prompt-not-reachable :value (:prompt (:value "p1"))))
                 "rollback: that prompt can no longer be rolled back to; press the key again")))

(defvar ivy-format-functions-alist nil
  "Stands in for ivy's own definition, which these batch tests never load.")

(ert-deftest zettel-workspace-test-input-rollback-tokens-text ()
  "The context column is short, and a missing figure is a dash."
  (dolist (case '((nil "-") (0 "0") (999 "999") (1000 "1k") (42400 "42k")
                  (999400 "999k") (1250000 "1.2M")))
    (should (equal (zettel-workspace--input-rollback-tokens-text (car case)) (cadr case)))))

(ert-deftest zettel-workspace-test-input-rollback-candidate-columns ()
  "A picker line is index, time since sent, context and text."
  (let ((now 1000.0))
    (should (equal (zettel-workspace--input-rollback-candidate
                    3 (zettel-workspace-test-input--entry "p" "fix it" (* 1000 (- 1000 600)) 42000) now)
                   " 3  10m ago          42k  fix it"))))

(ert-deftest zettel-workspace-test-input-rollback-candidate-without-figures-shows-dashes ()
  "A prompt with no send time and no context figure shows dashes."
  (should (equal (zettel-workspace--input-rollback-candidate
                  1 (zettel-workspace-test-input--entry "p" "adopted") 1000.0)
                 " 1  -                  -  adopted")))

(ert-deftest zettel-workspace-test-input-rollback-candidate-keeps-the-whole-text ()
  "A long prompt is never cut: every word of it is on the line."
  (let ((text (string-join (make-list 40 "every word counts") " ")))
    (should (string-suffix-p
             text (zettel-workspace--input-rollback-candidate
                   1 (zettel-workspace-test-input--entry "p" text) 1000.0)))))

(ert-deftest zettel-workspace-test-input-rollback-candidate-folds-the-text-onto-one-line ()
  "A multi-line prompt's whitespace folds to single spaces on its one line."
  (should (equal (zettel-workspace--input-rollback-candidate
                  1 (zettel-workspace-test-input--entry "p" "fix it\n\n  then  test") 1000.0)
                 " 1  -                  -  fix it then test")))

(ert-deftest zettel-workspace-test-input-rollback-candidate-colors-only-the-tokens ()
  "A prompt with a context figure wears its fill's pressure color on the figure
alone."
  (let* ((line (zettel-workspace--input-rollback-candidate
                1 (zettel-workspace-test-input--entry "p" "fix it" nil 950000 0.95) 1000.0))
         (tokens (string-match "950k" line)))
    (should (equal (get-text-property tokens 'face line)
                   (list :foreground (zettel-workspace--input-window-fill-color 0.95))))
    (should-not (get-text-property (string-match "fix it" line) 'face line))))

(ert-deftest zettel-workspace-test-input-rollback-candidate-dims-the-index-and-time ()
  "The index and the time since sent are dimmed metadata."
  (let ((line (zettel-workspace--input-rollback-candidate
               7 (zettel-workspace-test-input--entry "p" "x" (* 1000 (- 1000 600)) 42000 0.1) 1000.0)))
    (should (eq (get-text-property (string-match "7" line) 'face line) 'shadow))
    (should (eq (get-text-property (string-match "10m ago" line) 'face line) 'shadow))))

(ert-deftest zettel-workspace-test-input-rollback-candidate-without-a-figure-is-uncolored ()
  "A prompt with no context figure leaves its tokens cell uncolored: no honest
color exists."
  (let ((line (zettel-workspace--input-rollback-candidate
               1 (zettel-workspace-test-input--entry "p" "x") 1000.0)))
    (should-not (get-text-property (string-match "-  x" line) 'face line))))

(ert-deftest zettel-workspace-test-input-rollback-header-names-the-columns ()
  "The header names each column over the column it heads."
  (should (equal zettel-workspace--input-rollback-header
                 " #  Sent          Tokens  Prompt")))

(ert-deftest zettel-workspace-test-input-rollback-header-aligns-with-the-lines ()
  "Each column name ends where its column's cell ends on a line."
  (let ((line (zettel-workspace--input-rollback-candidate
               3 (zettel-workspace-test-input--entry "p" "fix it" (* 1000 (- 1000 600)) 42000) 1000.0)))
    (should (= (string-match "#" zettel-workspace--input-rollback-header) (string-match "3" line)))
    (should (= (string-match "Sent" zettel-workspace--input-rollback-header) (string-match "10m" line)))
    (should (= (progn (string-match "Tokens" zettel-workspace--input-rollback-header) (match-end 0))
               (progn (string-match "42k" line) (match-end 0))))
    (should (= (string-match "Prompt" zettel-workspace--input-rollback-header)
               (string-match "fix it" line)))))

(ert-deftest zettel-workspace-test-input-rollback-header-is-bold-and-dim ()
  "The column names are bold and dimmed."
  (should (equal (get-text-property 0 'face zettel-workspace--input-rollback-header)
                 '(:inherit shadow :weight bold))))

(ert-deftest zettel-workspace-test-input-rollback-ivy-format-heads-the-lines ()
  "The ivy formatter draws the column names over the lines ivy's own would draw."
  (let ((format (zettel-workspace--input-rollback-ivy-format
                 (lambda (candidates) (string-join candidates "\n")))))
    (should (equal (funcall format '("a" "b"))
                   (concat zettel-workspace--input-rollback-header "\na\nb")))))

(ert-deftest zettel-workspace-test-input-pressure-hue-follows-the-chip-stops ()
  "The hue is green below 15, yellow at 30, orange at 50, red at 100."
  (dolist (case '((0 140) (14 140) (15 140) (30 60) (40 45.0) (50 30)
                  (75 15.0) (90 6.0) (100 0)))
    (should (= (zettel-workspace--input-pressure-hue (car case)) (cadr case)))))

(ert-deftest zettel-workspace-test-input-window-fill-color-is-the-chip-hsl ()
  "A fill's color is its whole percent's hue at 80% saturation, 45% lightness."
  (dolist (case '((0.0 "#16ce54") (0.3 "#cece16") (0.75 "#ce4416") (1.0 "#ce1616")))
    (should (equal (zettel-workspace--input-window-fill-color (car case)) (cadr case)))))

(ert-deftest zettel-workspace-test-input-window-fill-color-refuses-an-out-of-range-fill ()
  "A fill outside [0, 1] breaks the daemon's contract and signals."
  (should-error (zettel-workspace--input-window-fill-color 1.5))
  (should-error (zettel-workspace--input-window-fill-color -0.1)))

(ert-deftest zettel-workspace-test-input-rollback-read-entry-asks-plainly ()
  "The picker's prompt is the plain question."
  (let (asked)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt table &rest _)
                 (setq asked prompt)
                 (car (all-completions "" table)))))
      ;; Act
      (zettel-workspace--input-rollback-read-entry (list (zettel-workspace-test-input--entry "p1" "a")))
      ;; Assert
      (should (equal asked "Rollback to before prompt: ")))))

(ert-deftest zettel-workspace-test-input-rollback-read-entry-keeps-the-daemon-order ()
  "The completion table tells every backend not to re-sort it."
  (let (metadata)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (setq metadata (funcall table "" nil 'metadata))
                 (car (all-completions "" table)))))
      ;; Act
      (let ((entry (zettel-workspace--input-rollback-read-entry
                    (list (zettel-workspace-test-input--entry "p2" "b")
                          (zettel-workspace-test-input--entry "p1" "a")))))
        ;; Assert
        (should (equal (plist-get entry :prompt) '(:value "p2")))
        (should (eq (alist-get 'display-sort-function (cdr metadata)) 'identity))
        (should (eq (alist-get 'cycle-sort-function (cdr metadata)) 'identity))))))

(ert-deftest zettel-workspace-test-input-rollback-read-entry-heads-ivys-list ()
  "Under ivy the read draws the column names over ivy's own formatter."
  ;; Arrange
  (let ((ivy-format-functions-alist (list (cons t (lambda (c) (string-join c "|")))))
        (drawn nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (setq drawn (funcall (alist-get t ivy-format-functions-alist) '("a" "b")))
                 (car (all-completions "" table)))))
      ;; Act
      (zettel-workspace--input-rollback-read-entry (list (zettel-workspace-test-input--entry "p1" "a"))))
    ;; Assert
    (should (equal drawn (concat zettel-workspace--input-rollback-header "\na|b")))))

(ert-deftest zettel-workspace-test-input-rollback-read-entry-without-ivy ()
  "Without ivy the read is a plain `completing-read' that leaves ivy's alist
unbound."
  ;; Arrange
  (let ((ivy-format-functions-alist nil))
    (makunbound 'ivy-format-functions-alist)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _) (car (all-completions "" table)))))
      ;; Act
      (let ((entry (zettel-workspace--input-rollback-read-entry
                    (list (zettel-workspace-test-input--entry "p1" "a")))))
        ;; Assert
        (should (equal (plist-get entry :prompt) '(:value "p1")))
        (should-not (boundp 'ivy-format-functions-alist))))))

(ert-deftest zettel-workspace-test-input-rollback-endpoints-answer-ref-and-conn ()
  "With a ref and a connection the guard answers both and flashes nothing."
  (zettel-workspace-test-input--with-rollback nil nil nil
    ;; Act
    (let ((endpoints (zettel-workspace--input-rollback-endpoints "ws-one" nil)))
      ;; Assert
      (should (equal (car endpoints) zettel-workspace-test-input--ref))
      (should (cdr endpoints))
      (should-not (zettel-workspace-test-input--notice)))))

(ert-deftest zettel-workspace-test-input-rollback-endpoints-without-a-connection-warn ()
  "No daemon connection is answered nil, flashed and logged at WARN."
  (zettel-workspace-test-input--with-rollback nil nil nil
    (cl-letf (((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) nil))
              ((symbol-function 'zettel-workspace-link-primary) (lambda () nil)))
      ;; Act
      (should-not (zettel-workspace--input-rollback-endpoints "ws-one" '(:offer :choose))))
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice) "rollback: no daemon connection"))
    (should (cl-some (lambda (m) (string-match-p "rollback-no-conn.*:choose" m))
                     zettel-workspace-test-input--warned))))

(ert-deftest zettel-workspace-test-input-rollback-every-entry-point-shares-the-guard ()
  "The planned, immediate and chosen rollbacks all send behind one guard."
  (zettel-workspace-test-input--with-rollback nil nil nil
    (let ((guarded nil))
      (cl-letf (((symbol-function 'zettel-workspace--input-rollback-endpoints)
                 (lambda (_ws context) (push context guarded) nil)))
        ;; Act
        (zettel-workspace-rollback-keep-files)
        (zettel-workspace--input-rollback-offer "ws-one" '(:arm :immediate :value (:token (:value "t"))))
        (zettel-workspace--input-rollback-choose "ws-one"))
      ;; Assert
      (should (= (length guarded) 3))
      (should-not zettel-workspace-test-input--rollback-calls))))

;;;; ---- Handover refusals route to host.el ------------------------------

(ert-deftest zettel-workspace-test-input-select-transferring-away-routes-the-handover ()
  "A SelectFeedRow `transferring_away' goes to host.el's handover walk."
  (zettel-workspace-test-input--with-select
      (zettel-workspace-test-input--refusal :transferring-away '(:address "127.0.0.1:9"))
    ;; Act
    (zettel-workspace-turn-boundary-select-prev)
    ;; Assert
    (should (equal zettel-workspace-test-input--refusals
                   '(("ws-one" (:arm :transferring-away :value (:address "127.0.0.1:9"))))))))

(ert-deftest zettel-workspace-test-input-select-handover-still-flashes ()
  "The routed move still did not happen, so the composer still says so."
  (zettel-workspace-test-input--with-select
      (zettel-workspace-test-input--refusal :not-yet-adopted)
    ;; Act
    (zettel-workspace-turn-boundary-select-prev)
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice) "selection: selection refused"))))

(ert-deftest zettel-workspace-test-input-select-handover-is-not-a-warning ()
  "A handover refusal is news, never logged as a refused move."
  (zettel-workspace-test-input--with-select
      (zettel-workspace-test-input--refusal :not-yet-adopted)
    ;; Arrange
    (let ((warned nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        ;; Act
        (zettel-workspace-turn-boundary-select-prev))
      ;; Assert
      (should-not warned))))

(ert-deftest zettel-workspace-test-input-select-other-refusal-routes-nothing ()
  "A refusal that is not a handover is not handed to host.el."
  (zettel-workspace-test-input--with-select zettel-workspace-test-input--select-refused
    ;; Act
    (zettel-workspace-turn-boundary-select-prev)
    ;; Assert
    (should-not zettel-workspace-test-input--refusals)))

(ert-deftest zettel-workspace-test-input-plan-transferring-away-routes-the-handover ()
  "A PlanRollback `transferring_away' goes to host.el's handover walk."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--refusal :transferring-away '(:address "127.0.0.1:9")) t nil
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal zettel-workspace-test-input--refusals
                   '(("ws-one" (:arm :transferring-away :value (:address "127.0.0.1:9"))))))))

(ert-deftest zettel-workspace-test-input-plan-handover-is-not-a-warning ()
  "A PlanRollback handover refusal is not logged as a refused rollback."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--refusal :not-yet-adopted) t nil
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should-not zettel-workspace-test-input--warned)))

(ert-deftest zettel-workspace-test-input-roll-back-not-yet-adopted-routes-the-handover ()
  "A RollBack `not_yet_adopted' goes to host.el's handover walk."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--refusal :not-yet-adopted)
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal zettel-workspace-test-input--refusals
                   '(("ws-one" (:arm :not-yet-adopted :value nil)))))))

(ert-deftest zettel-workspace-test-input-roll-back-handover-still-flashes ()
  "The routed rollback did not happen, so the composer still says so."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--refusal :transferring-away '(:address "127.0.0.1:9"))
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should (equal (zettel-workspace-test-input--notice)
                   "rollback: the workspace is moving to another daemon; press the key again"))))

(ert-deftest zettel-workspace-test-input-roll-back-other-refusal-routes-nothing ()
  "A RollBack refusal that is not a handover is not handed to host.el."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--refusal :plan-stale)
    ;; Act
    (zettel-workspace-rollback-keep-files)
    ;; Assert
    (should-not zettel-workspace-test-input--refusals)))

;;;; ---- The selection mode ----

(defvar zettel-workspace-test-input--host-kind nil
  "The selection kind the stubbed host watch reports.")

(defmacro zettel-workspace-test-input--with-host-selection (kind &rest body)
  "Run BODY in a composer whose host watch reports KIND selected."
  (declare (indent 1))
  `(zettel-workspace-test-input--with
     (let ((zettel-workspace-test-input--host-kind ,kind))
       (cl-letf (((symbol-function 'zettel-workspace-host-selection)
                  (lambda (_ws) zettel-workspace-test-input--host-kind)))
         ,@body))))

(defun zettel-workspace-test-input--mode-on-p ()
  "Whether the composer's selection mode stands."
  (buffer-local-value 'zettel-workspace-input-selection-mode zettel-workspace-test-input--buffer))

(ert-deftest zettel-workspace-test-input-selection-changed-turns-the-mode-on ()
  "A selected bubble turns the composer's selection mode on."
  (zettel-workspace-test-input--with-host-selection :bubble
    ;; Act
    (zettel-workspace--input-selection-changed "ws-one")
    ;; Assert
    (should (zettel-workspace-test-input--mode-on-p))))

(ert-deftest zettel-workspace-test-input-selection-changed-turns-the-mode-off ()
  "Nothing selected turns the composer's selection mode off."
  (zettel-workspace-test-input--with-host-selection :bubble
    ;; Arrange
    (zettel-workspace--input-selection-changed "ws-one")
    (setq zettel-workspace-test-input--host-kind :none)
    ;; Act
    (zettel-workspace--input-selection-changed "ws-one")
    ;; Assert
    (should-not (zettel-workspace-test-input--mode-on-p))))

(ert-deftest zettel-workspace-test-input-selection-changed-without-a-composer-is-logged ()
  "A workspace with no composer has nothing to follow, and says so."
  (zettel-workspace-test-input--with-host-selection :response
    ;; Arrange
    (let (logged)
      (cl-letf (((symbol-function 'zettel-workspace--input-buffer) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace--input-selection-changed "ws-one"))
      ;; Assert
      (should (cl-some (lambda (m) (string-match-p "selection-changed.*composer=nil" m)) logged)))))

(defun zettel-workspace-test-input--evil-bindings ()
  "Run the selection mode's key binder; return every `evil-define-key*' call."
  (let (bound)
    (cl-letf (((symbol-function 'evil-define-key*)
               (lambda (state keymap &rest bindings)
                 (push (list state keymap bindings) bound))))
      (zettel-workspace--input-selection-bind-keys))
    (nreverse bound)))

(ert-deftest zettel-workspace-test-input-selection-mode-binds-only-return-in-evil ()
  "`RET' is the selection mode's one Evil binding, in normal and insert state.
`/', `?' and `C-s' keep the composer's own meaning while a row is selected."
  ;; Act
  (let ((bound (zettel-workspace-test-input--evil-bindings)))
    ;; Assert
    (should (equal bound
                   (list (list '(normal insert) zettel-workspace-input-selection-mode-map
                               (list (kbd "RET") #'zettel-workspace-input-selection-return)))))))

(ert-deftest zettel-workspace-test-input-selection-mode-binds-return-in-emacs-state ()
  "`RET' acts on the selection in the plain map, which emacs state reads."
  (should (eq (lookup-key zettel-workspace-input-selection-mode-map (kbd "RET"))
              #'zettel-workspace-input-selection-return)))

(ert-deftest zettel-workspace-test-input-selection-mode-leaves-c-s-to-the-composer ()
  "The plain map binds no `C-s', so the composer's own search runs."
  (should-not (lookup-key zettel-workspace-input-selection-mode-map (kbd "C-s"))))

(defmacro zettel-workspace-test-input--with-return-stubs (&rest body)
  "Run BODY with the rollback and send commands recording which one ran.
The record is bound as `ran'."
  (declare (indent 0))
  `(let (ran)
     (cl-letf (((symbol-function 'zettel-workspace-rollback-keep-files)
                (lambda () (interactive) (push :rollback-keep-files ran)))
               ((symbol-function 'zettel-workspace-send)
                (lambda () (interactive) (push :send ran))))
       ,@body)))

(ert-deftest zettel-workspace-test-input-selection-return-acts-on-the-selected-kind ()
  "`RET' rolls back to a selected prompt and sends a reply to anything else."
  (dolist (case '((:prompt :rollback-keep-files)
                  (:response :send)
                  (:bubble :send)))
    (zettel-workspace-test-input--with-host-selection (car case)
      (zettel-workspace-test-input--with-return-stubs
        ;; Act
        (zettel-workspace-input-selection-return)
        ;; Assert
        (should (equal ran (cdr case)))))))

(ert-deftest zettel-workspace-test-input-selection-return-is-recorded-at-info ()
  "`RET' over a selection records which kind it acted on."
  (zettel-workspace-test-input--with-host-selection :prompt
    (zettel-workspace-test-input--with-return-stubs
      (zettel-workspace-test-input--capturing-rungs
        ;; Act
        (zettel-workspace-input-selection-return)
        ;; Assert
        (should (cl-some (lambda (m) (string-match-p "elisp.input.selection-return.*:prompt" m))
                         zettel-workspace-test-input--info))))))

(ert-deftest zettel-workspace-test-input-a-bubble-selection-is-active ()
  "A selected `:bubble' counts as a selection for escape and the mode."
  (zettel-workspace-test-input--with-host-selection :bubble
    (should (zettel-workspace--input-selection-active-p "ws-one"))))



;;;; ---- Tests: escape closes the news digest ----

(ert-deftest zettel-workspace-test-input-escape-asks-the-page-to-close-its-digest ()
  "Command-state escape asks the host to close the workspace page's digest."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((asked nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws"))
                ((symbol-function 'zettel-workspace-webhost-dismiss-overlays) (lambda (ws) (push ws asked)))
                ((symbol-function 'zettel-workspace--input-selection-active-p) (lambda (_) nil))
                ((symbol-function 'zettel-workspace--input-escape-default) #'ignore))
        ;; Act
        (zettel-workspace-input-selection-escape)
        ;; Assert
        (should (equal asked '("ws")))))))

(ert-deftest zettel-workspace-test-input-insert-escape-closes-the-digest-then-leaves-insert ()
  "Insert-state escape asks for the close, then leaves insert state as ever."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((events nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws"))
                ((symbol-function 'zettel-workspace-webhost-dismiss-overlays) (lambda (&rest _) (push 'dismiss events)))
                ((symbol-function 'evil-normal-state) (lambda (&rest _) (push 'normal events))))
        ;; Act
        (zettel-workspace-input-insert-escape)
        ;; Assert
        (should (equal (reverse events) '(dismiss normal)))))))

(ert-deftest zettel-workspace-test-input-escape-without-a-workspace-asks-nothing ()
  "Standing in no workspace, there is no page to ask."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((asked nil))
      (cl-letf (((symbol-function 'zettel-workspace-webhost-dismiss-overlays) (lambda (ws) (push ws asked))))
        ;; Act
        (zettel-workspace--input-dismiss-overlays nil)
        ;; Assert
        (should-not asked)))))

;;;; ---- Tests: every RET closes the overlays over the feed ----

(defmacro zettel-workspace-test-input--asking (asked &rest body)
  "Run BODY in workspace \"ws\" with no dismissal asked, pushing each page asked into
ASKED."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (let ((,asked nil)
           (zettel-workspace--input-overlays-dismissed nil))
       (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws"))
                 ((symbol-function 'zettel-workspace-webhost-dismiss-overlays) (lambda (ws) (push ws ,asked))))
         ,@body))))

(ert-deftest zettel-workspace-test-input-return-asks-the-page-to-close-its-overlays ()
  "A `RET' about to run in the composer asks the page to close its overlays."
  (zettel-workspace-test-input--asking asked
    ;; Arrange
    (let ((last-command-event 13))
      ;; Act
      (zettel-workspace--input-return-dismisses)
      ;; Assert
      (should (equal asked '("ws"))))))

(ert-deftest zettel-workspace-test-input-return-key-reads-both-spellings ()
  "`RET' is the character 13 or the `return' function key, and nothing else."
  (should (equal (mapcar (lambda (e) (and (zettel-workspace--input-return-key-p e) t)) (list 13 'return ?a 'C-return))
                 '(t t nil nil))))

(ert-deftest zettel-workspace-test-input-another-key-asks-nothing ()
  "A key that is not `RET' asks the page nothing."
  (zettel-workspace-test-input--asking asked
    ;; Arrange
    (let ((last-command-event ?a))
      ;; Act
      (zettel-workspace--input-return-dismisses)
      ;; Assert
      (should-not asked))))

(ert-deftest zettel-workspace-test-input-a-return-send-asks-once ()
  "Within one command, the send a `RET' runs finds the page already asked."
  (zettel-workspace-test-input--asking asked
    ;; Arrange
    (let ((last-command-event 13)
          (this-command 'zettel-workspace-send))
      ;; Act
      (zettel-workspace--input-return-dismisses)
      (zettel-workspace--input-dismiss-overlays "ws")
      ;; Assert
      (should (equal asked '("ws"))))))

(ert-deftest zettel-workspace-test-input-another-workspace-is-asked-in-the-same-command ()
  "Within one command, a second workspace's page is still asked."
  (zettel-workspace-test-input--asking asked
    ;; Arrange
    (let ((this-command 'zettel-workspace-send))
      ;; Act
      (zettel-workspace--input-dismiss-overlays "ws")
      (zettel-workspace--input-dismiss-overlays "other")
      ;; Assert
      (should (equal asked '("other" "ws"))))))

(ert-deftest zettel-workspace-test-input-the-next-key-asks-again ()
  "A later key sequence asks the same page again."
  (zettel-workspace-test-input--asking asked
    ;; Arrange
    (let ((this-command 'zettel-workspace-send))
      (zettel-workspace--input-dismiss-overlays "ws")
      ;; Act
      (let ((num-input-keys (1+ num-input-keys)))
        (zettel-workspace--input-dismiss-overlays "ws"))
      ;; Assert
      (should (equal asked '("ws" "ws"))))))

(ert-deftest zettel-workspace-test-input-outside-a-command-always-asks ()
  "Outside any command (a timer's send) every ask reaches the page."
  (zettel-workspace-test-input--asking asked
    ;; Arrange
    (let ((this-command nil))
      ;; Act
      (zettel-workspace--input-dismiss-overlays "ws")
      (zettel-workspace--input-dismiss-overlays "ws")
      ;; Assert
      (should (equal asked '("ws" "ws"))))))

(ert-deftest zettel-workspace-input-mode-runs-the-return-dismissal-before-each-command ()
  "The composer asks for the dismissal before each command, in its own buffer
alone."
  ;; Arrange.
  (with-temp-buffer
    ;; Act.
    (zettel-workspace-input-mode)
    ;; Assert.
    (should (memq #'zettel-workspace--input-return-dismisses pre-command-hook))
    (should-not (memq #'zettel-workspace--input-return-dismisses (default-value 'pre-command-hook)))))

;;;; ---- A draft left in the composer ----

(ert-deftest zettel-workspace-test-input-has-draft-p-sees-text ()
  "A composer holding text has a draft."
  (zettel-workspace-test-input--with-composers '("a")
    (with-current-buffer (cdr (assoc "a" composers)) (insert "half a thought"))
    (should (zettel-workspace--input-has-draft-p "a"))))

(ert-deftest zettel-workspace-test-input-has-draft-p-ignores-whitespace ()
  "A composer holding only whitespace has no draft."
  (zettel-workspace-test-input--with-composers '("a")
    (with-current-buffer (cdr (assoc "a" composers)) (insert " \n\t"))
    (should-not (zettel-workspace--input-has-draft-p "a"))))

(ert-deftest zettel-workspace-test-input-has-draft-p-empty-composer ()
  "An empty composer has no draft."
  (zettel-workspace-test-input--with-composers '("a")
    (should-not (zettel-workspace--input-has-draft-p "a"))))

(ert-deftest zettel-workspace-test-input-has-draft-p-without-a-composer ()
  "A workspace with no live composer has no draft."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--input-has-draft-p "nowhere"))))

(provide 'test-input)


;;;; ---- The refusal restore (owner ruling) ----
;;
;; The optimistic clear erases the composer at dispatch.  A REFUSAL says the
;; prompt did not land, so every trace of that clear is undone.  One edge
;; case per test.

(ert-deftest zettel-workspace-input-unknown-refusal-arm-restores-the-composer ()
  "An arm the composer has no treatment for still restores the text.
The restore is keyed on the response being an ERROR at all, not on which
arm it carries, so a refusal nobody anticipated cannot cost the user their
words."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :unknown-workspace :value nil)))))
    (zettel-workspace-test-input--type "hello")
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal (zettel-workspace-test-input--composer-text) "hello"))))

(ert-deftest zettel-workspace-input-refusal-un-pushes-the-history-entry ()
  "A refused prompt is never left in the history ring.
The optimistic clear pushes RAW at dispatch; the restore puts the ring back
to exactly what it held before, so history-prev never recalls a prompt the
daemon rejected as though it had been delivered."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (cl-letf (((symbol-function 'zettel-workspace--history-push)
               (lambda (&optional text) (push text zettel-workspace--input-history))))
      (setq zettel-workspace-test-input--answer
            '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
      (with-current-buffer zettel-workspace-test-input--buffer
        (setq zettel-workspace--input-history (list "sentinel-untouched")))
      (zettel-workspace-test-input--type "hello")
      ;; Act.
      (zettel-workspace--send :user-sent)
      ;; Assert.
      (should (equal (buffer-local-value 'zettel-workspace--input-history
                                         zettel-workspace-test-input--buffer)
                     (list "sentinel-untouched"))))))

(ert-deftest zettel-workspace-input-refusal-restores-point ()
  "The restore puts point back where the user had it, not at the buffer end."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (zettel-workspace-test-input--type "hello")
    (with-current-buffer zettel-workspace-test-input--buffer (goto-char 3))
    ;; Act.
    (zettel-workspace--send :user-sent)
    ;; Assert.
    (should (equal (with-current-buffer zettel-workspace-test-input--buffer (point)) 3))))

(ert-deftest zettel-workspace-input-refusal-of-a-canned-send-leaves-the-draft-alone ()
  "A refused CANNED send restores nothing: it never cleared anything.
A canned command composes its own text and leaves the user\\='s half-written
draft in place, so there is no snapshot and the draft must survive the
refusal untouched rather than being overwritten by the canned prompt."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (zettel-workspace-test-input--type "my draft")
    ;; Act.
    (zettel-workspace--send :command-rebase "canned text")
    ;; Assert.
    (should (equal (zettel-workspace-test-input--composer-text) "my draft"))))


;;;; ---- A held-prompt edit ----

(defmacro zettel-workspace-test-input--editing (&rest body)
  "Run BODY with the composer standing in a held-prompt edit.
The edit's own module is recorded rather than run: this suite pins only
that the send and the discard branch to it."
  (declare (indent 0))
  `(let ((commits nil) (cancels nil))
     (cl-letf (((symbol-function 'zettel-workspace-held-edit-active-p) (lambda (_ws) t))
               ((symbol-function 'zettel-workspace-held-edit-commit)
                (lambda (ws said snapshot) (push (list ws said snapshot) commits)))
               ((symbol-function 'zettel-workspace-held-edit-cancel)
                (lambda (ws) (push ws cancels))))
       ,@body)))

(ert-deftest zettel-workspace-input-an-edit-mode-send-commits-the-edit ()
  "While a held prompt is edited, the composer's send is the edit's commit."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--editing
      ;; Arrange
      (zettel-workspace-test-input--type "the revision")
      ;; Act
      (zettel-workspace--send :user-sent)
      ;; Assert
      (should (equal (plist-get (plist-get (car (plist-get (plist-get (nth 1 (car commits)) :content) :blocks))
                                           :value)
                                :text)
                     "the revision")))))

(ert-deftest zettel-workspace-input-an-edit-mode-send-submits-no-new-prompt ()
  "The commit replaces the held prompt; nothing new is submitted."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--editing
      ;; Arrange
      (zettel-workspace-test-input--type "the revision")
      ;; Act
      (zettel-workspace--send :user-sent)
      ;; Assert
      (should (null zettel-workspace-test-input--submitted)))))

(ert-deftest zettel-workspace-input-an-edit-mode-send-clears-the-composer ()
  "The commit clears and records exactly as a send does."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--editing
      ;; Arrange
      (zettel-workspace-test-input--type "the revision")
      ;; Act
      (zettel-workspace--send :user-sent)
      ;; Assert
      (should (equal (zettel-workspace-test-input--composer-text) "")))))

(ert-deftest zettel-workspace-input-an-edit-mode-canned-send-still-submits ()
  "A caller-composed send is not the composer's, so it is not a commit."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--editing
      ;; Act
      (zettel-workspace--send :command-rebase "rebase please")
      ;; Assert
      (should (and zettel-workspace-test-input--submitted (null commits))))))

(ert-deftest zettel-workspace-input-an-edit-mode-discard-cancels-the-edit ()
  "`C-c C-c' while a held prompt is edited cancels the edit."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--editing
      ;; Arrange
      (zettel-workspace-test-input--type "the revision")
      ;; Act
      (with-current-buffer zettel-workspace-test-input--buffer
        (zettel-workspace-discard-input))
      ;; Assert
      (should (equal cancels '("ws-one"))))))

(ert-deftest zettel-workspace-input-a-discard-with-no-edit-cancels-nothing ()
  "An ordinary discard is only a discard."
  (zettel-workspace-test-input--with
    (let ((cancels nil))
      (cl-letf (((symbol-function 'zettel-workspace-held-edit-active-p) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace-held-edit-cancel) (lambda (ws) (push ws cancels))))
        ;; Act
        (with-current-buffer zettel-workspace-test-input--buffer
          (zettel-workspace-discard-input))
        ;; Assert
        (should (null cancels))))))

;;;; ---- A deferred submission (SubmitPromptDelivery.DEFERRED) ----------

(defun zettel-workspace-test-input--submit-deferred ()
  "Submit one deferred prompt through the composer's ONE submit path."
  (zettel-workspace--input-submit "ws-one" (list :content (list :blocks nil))
                            :deferred-prompt "later" nil nil nil :deferred))

(ert-deftest zettel-workspace-input-a-deferred-submission-asks-for-its-delivery ()
  "The request carries `:delivery :deferred' for the codec to spell."
  (zettel-workspace-test-input--with
    ;; Act
    (zettel-workspace-test-input--submit-deferred)
    ;; Assert
    (should (eq (plist-get (car zettel-workspace-test-input--submitted) :delivery) :deferred))))

(ert-deftest zettel-workspace-input-an-ordinary-submission-names-no-delivery ()
  "An ordinary submission leaves the field absent: absence is ordinary."
  (zettel-workspace-test-input--with
    ;; Act
    (zettel-workspace--input-submit "ws-one" (list :content (list :blocks nil)) :user-sent "now")
    ;; Assert
    (should-not (plist-member (car zettel-workspace-test-input--submitted) :delivery))))

(ert-deftest zettel-workspace-input-a-deferred-submission-is-held-through-a-standing-refusal ()
  "A merge, a cold gate or a session coming up HOLD a deferral on disk.
An ordinary prompt is refused by each; a deferred one already asked for
later, so it goes to the ingress with its delivery and the daemon's retry
holds it until the condition clears."
  (dolist (arm '(:merging :cold-gate :no-session))
    (zettel-workspace-test-input--with
      ;; Arrange
      (setq zettel-workspace-test-input--answer
            `(:response (:arm :error :value (:reason (:arm ,arm :value nil)))))
      ;; Act
      (zettel-workspace-test-input--submit-deferred)
      ;; Assert
      (should (equal (length zettel-workspace-test-input--queued) 1))
      (should (eq (car zettel-workspace-test-input--held-deliveries) :deferred)))))

(ert-deftest zettel-workspace-input-a-deferred-hold-raises-no-page-notice ()
  "A deferral held for later went as asked, so the page is told nothing."
  ;; Arrange.
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    ;; Act.
    (zettel-workspace-test-input--submit-deferred)
    ;; Assert.
    (should (null zettel-workspace-test-input--notices))))

(ert-deftest zettel-workspace-input-a-deferred-hold-through-a-refusal-is-info ()
  "Holding a deferral through a standing condition is an answer, never a warning."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :merging :value nil)))))
    (let ((warned nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        ;; Act
        (zettel-workspace-test-input--submit-deferred))
      ;; Assert
      (should-not warned))))

(ert-deftest zettel-workspace-input-a-deferred-duplicate-is-not-held ()
  "Only a standing condition holds a deferral: a duplicate is still the answer it
is."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :duplicate-submission :value nil)))))
    ;; Act
    (zettel-workspace-test-input--submit-deferred)
    ;; Assert
    (should-not zettel-workspace-test-input--queued)))

(ert-deftest zettel-workspace-input-a-deferred-transport-failure-is-held-deferred ()
  "A deferral the daemon never answered is held on disk still deferred."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer '(:failure (:kind :transport :message "gone")))
    ;; Act
    (zettel-workspace-test-input--submit-deferred)
    ;; Assert
    (should (eq (car zettel-workspace-test-input--held-deliveries) :deferred))))

(ert-deftest zettel-workspace-input-a-deferred-handover-refusal-is-held-deferred ()
  "A deferral refused by a handover is held on disk still deferred."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :not-yet-adopted :value nil)))))
    ;; Act
    (zettel-workspace-test-input--submit-deferred)
    ;; Assert
    (should (eq (car zettel-workspace-test-input--held-deliveries) :deferred))))

;;; test-input.el ends here

;;;; ---- Unsent input across an Emacs restart ---------------------------

(defmacro zettel-workspace-test-input--with-composers (names &rest body)
  "Run BODY with a real composer and history directory for each of NAMES.
Inside BODY, `composers' is an alist (NAME . BUFFER).  The history
functions are the real ones, writing under a fresh temp directory per
workspace, so a save and a later restore meet on disk."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (let ((composers nil)
           (dirs nil))
       (unwind-protect
           (progn
             (dolist (name ,names)
               (let ((dir (make-temp-file "test-unsent-" t))
                     (buf (generate-new-buffer (format " *test-unsent-%s*" name))))
                 (push dir dirs)
                 (with-current-buffer buf
                   (zettel-workspace-input-mode)
                   (setq-local zettel-workspace--owning-workspace name))
                 (zettel-workspace--ws-put name :project-dir dir)
                 (zettel-workspace--ws-put name :input-buffer buf)
                 (push (cons name buf) composers)))
             (setq composers (nreverse composers))
             ,@body)
         (dolist (pair composers)
           (when (buffer-live-p (cdr pair)) (kill-buffer (cdr pair))))
         (dolist (dir dirs) (delete-directory dir t))))))

(defun zettel-workspace-test-input--reborn-composer (name)
  "Replace NAME's composer with a fresh one whose history is read from disk.
This is what an Emacs restart does to it.  Returns the new buffer."
  (let ((old (zettel-workspace--ws-get name :input-buffer))
        (buf (generate-new-buffer (format " *test-unsent-reborn-%s*" name))))
    (kill-buffer old)
    (with-current-buffer buf
      (zettel-workspace-input-mode)
      (setq-local zettel-workspace--owning-workspace name)
      (zettel-workspace--ws-put name :input-buffer buf)
      (zettel-workspace--history-restore name))
    buf))

(ert-deftest zettel-workspace-input-shutdown-saves-every-workspaces-composer ()
  "The shutdown save records each workspace's composer as its unsent head."
  (zettel-workspace-test-input--with-composers '("ws-a" "ws-b")
    (zettel-workspace-test-input--capturing-rungs
      ;; Arrange
      (with-current-buffer (alist-get "ws-a" composers nil nil #'equal) (insert "draft a"))
      (with-current-buffer (alist-get "ws-b" composers nil nil #'equal) (insert "draft b"))
      ;; Act
      (zettel-workspace-input-save-all-on-shutdown)
      ;; Assert
      (should (equal (with-current-buffer (alist-get "ws-a" composers nil nil #'equal)
                       (zettel-workspace--history-unsent-head))
                     "draft a"))
      (should (equal (with-current-buffer (alist-get "ws-b" composers nil nil #'equal)
                       (zettel-workspace--history-unsent-head))
                     "draft b")))))

(ert-deftest zettel-workspace-input-shutdown-save-goes-through-the-discard-save ()
  "The shutdown save is the discard's own save, not a copy of it."
  (zettel-workspace-test-input--with-composers '("ws-a")
    (zettel-workspace-test-input--capturing-rungs
      (let ((calls nil))
        ;; Arrange
        (with-current-buffer (cdar composers) (insert "draft"))
        (cl-letf (((symbol-function 'zettel-workspace--input-save-to-history)
                   (lambda (ws discard) (push (list ws discard) calls))))
          ;; Act
          (zettel-workspace-input-save-all-on-shutdown))
        ;; Assert
        (should (equal calls '(("ws-a" t))))))))

(ert-deftest zettel-workspace-input-shutdown-save-skips-an-empty-composer ()
  "An empty composer records nothing at shutdown."
  (zettel-workspace-test-input--with-composers '("ws-a")
    (zettel-workspace-test-input--capturing-rungs
      ;; Act
      (should (eq (zettel-workspace--input-save-unsent "ws-a") 'empty))
      ;; Assert
      (should (null (buffer-local-value 'zettel-workspace--input-history (cdar composers))))
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--debug "elisp.input.save-unsent ws=ws-a outcome=empty")))))

(ert-deftest zettel-workspace-input-shutdown-save-skips-a-whitespace-only-composer ()
  "A composer holding only whitespace counts as empty."
  (zettel-workspace-test-input--with-composers '("ws-a")
    (zettel-workspace-test-input--capturing-rungs
      ;; Arrange
      (with-current-buffer (cdar composers) (insert "  \n "))
      ;; Act, Assert
      (should (eq (zettel-workspace--input-save-unsent "ws-a") 'empty)))))

(ert-deftest zettel-workspace-input-shutdown-save-skips-a-workspace-with-no-composer ()
  "A workspace whose composer is gone has nothing to save."
  (zettel-workspace-test-input--with-composers '("ws-a")
    (zettel-workspace-test-input--capturing-rungs
      ;; Arrange
      (kill-buffer (cdar composers))
      ;; Act, Assert
      (should (eq (zettel-workspace--input-save-unsent "ws-a") 'no-composer)))))

(ert-deftest zettel-workspace-input-shutdown-save-failure-is-logged-and-the-rest-saved ()
  "One workspace failing to save is an error record; the next still saves."
  (zettel-workspace-test-input--with-composers '("ws-a" "ws-b")
    (zettel-workspace-test-input--capturing-rungs
      ;; Arrange: ws-a has lost its project directory, so its save errors.
      (with-current-buffer (alist-get "ws-a" composers nil nil #'equal) (insert "draft a"))
      (with-current-buffer (alist-get "ws-b" composers nil nil #'equal) (insert "draft b"))
      (zettel-workspace--ws-put "ws-a" :project-dir nil)
      ;; Act
      (zettel-workspace-input-save-all-on-shutdown)
      ;; Assert
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--error "elisp.input.shutdown-save-failed ws=ws-a"))
      (should (equal (with-current-buffer (alist-get "ws-b" composers nil nil #'equal)
                       (zettel-workspace--history-unsent-head))
                     "draft b")))))

(ert-deftest zettel-workspace-input-restore-unsent-fills-the-reborn-composer ()
  "What the composer held at shutdown is in it again after a restart."
  (zettel-workspace-test-input--with-composers '("ws-a")
    (zettel-workspace-test-input--capturing-rungs
      ;; Arrange
      (with-current-buffer (cdar composers) (insert "half a thought"))
      (zettel-workspace-input-save-all-on-shutdown)
      (let ((buf (zettel-workspace-test-input--reborn-composer "ws-a")))
        ;; Act
        (should (eq (zettel-workspace--input-restore-unsent "ws-a") 'restored))
        ;; Assert
        (should (equal (with-current-buffer buf (buffer-string)) "half a thought"))))))

(ert-deftest zettel-workspace-input-restore-unsent-sends-nothing ()
  "Putting the unsent words back never submits them."
  (zettel-workspace-test-input--with-composers '("ws-a")
    (zettel-workspace-test-input--capturing-rungs
      (let ((submits nil))
        ;; Arrange
        (with-current-buffer (cdar composers) (insert "half a thought"))
        (zettel-workspace-input-save-all-on-shutdown)
        (zettel-workspace-test-input--reborn-composer "ws-a")
        (cl-letf (((symbol-function 'zettel-workspace--input-submit)
                   (lambda (&rest args) (push args submits))))
          ;; Act
          (zettel-workspace--input-restore-unsent "ws-a"))
        ;; Assert
        (should (null submits))))))

(ert-deftest zettel-workspace-input-restore-unsent-leaves-standing-text-alone ()
  "A composer that already holds text is not overwritten, and that is logged."
  (zettel-workspace-test-input--with-composers '("ws-a")
    (zettel-workspace-test-input--capturing-rungs
      ;; Arrange
      (with-current-buffer (cdar composers) (insert "the old draft"))
      (zettel-workspace-input-save-all-on-shutdown)
      (let ((buf (zettel-workspace-test-input--reborn-composer "ws-a")))
        (with-current-buffer buf (insert "typed since"))
        ;; Act
        (should (eq (zettel-workspace--input-restore-unsent "ws-a") 'occupied))
        ;; Assert
        (should (equal (with-current-buffer buf (buffer-string)) "typed since"))
        (should (zettel-workspace-test-input--rung-has-p
                 zettel-workspace-test-input--info "elisp.input.restore-unsent ws=ws-a outcome=occupied"))))))

(ert-deftest zettel-workspace-input-restore-unsent-never-restores-a-sent-prompt ()
  "A discard later sent word for word is recorded, so it is never put back."
  (zettel-workspace-test-input--with-composers '("ws-a")
    (zettel-workspace-test-input--capturing-rungs
      ;; Arrange: discard, then send the same words (the send's history push).
      (with-current-buffer (cdar composers)
        (insert "do the thing")
        (zettel-workspace-discard-input)
        (zettel-workspace--history-push "do the thing")
        (zettel-workspace--history-save "ws-a"))
      (let ((buf (zettel-workspace-test-input--reborn-composer "ws-a")))
        ;; Act
        (should (eq (zettel-workspace--input-restore-unsent "ws-a") 'none))
        ;; Assert
        (should (equal (with-current-buffer buf (buffer-string)) ""))))))

(ert-deftest zettel-workspace-input-restore-unsent-skips-a-discard-buried-by-a-send ()
  "A discard followed by a different sent prompt is no longer the unsent head."
  (zettel-workspace-test-input--with-composers '("ws-a")
    (zettel-workspace-test-input--capturing-rungs
      ;; Arrange
      (with-current-buffer (cdar composers)
        (insert "abandoned")
        (zettel-workspace-discard-input)
        (zettel-workspace--history-push "something else")
        (zettel-workspace--history-save "ws-a"))
      (zettel-workspace-test-input--reborn-composer "ws-a")
      ;; Act, Assert
      (should (eq (zettel-workspace--input-restore-unsent "ws-a") 'none)))))

(ert-deftest zettel-workspace-input-restore-unsent-with-no-composer-warns ()
  "Asked to restore into a composer that is gone: a warning, nothing else."
  (zettel-workspace-test-input--with-composers '("ws-a")
    (zettel-workspace-test-input--capturing-rungs
      ;; Arrange
      (kill-buffer (cdar composers))
      ;; Act
      (should (eq (zettel-workspace--input-restore-unsent "ws-a") 'no-composer))
      ;; Assert
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--warn "elisp.input.restore-unsent ws=ws-a outcome=no-composer")))))

(ert-deftest zettel-workspace-input-refusal-restore-puts-the-unsent-marker-back ()
  "A refused send of the unsent words leaves them unsent, as before the send."
  (zettel-workspace-test-input--with-composers '("ws-a")
    (zettel-workspace-test-input--capturing-rungs
      (let ((buf (cdar composers)))
        ;; Arrange
        (cl-letf (((symbol-function 'zettel-workspace-input-clear-attachments) #'ignore))
          (with-current-buffer buf
            (insert "retry me")
            (zettel-workspace-discard-input)
            (insert "retry me"))
          (let ((snapshot (zettel-workspace--input-optimistic-clear "ws-a" "retry me")))
            ;; Act
            (zettel-workspace--input-restore "ws-a" snapshot)))
        ;; Assert
        (should (equal (with-current-buffer buf (zettel-workspace--history-unsent-head))
                       "retry me"))))))

(ert-deftest zettel-workspace-test-input-mode-installs-slash-command-completion ()
  "The composer's mode puts slash-command completion on its own capf list."
  (with-temp-buffer
    (zettel-workspace-input-mode)
    (should (memq #'zettel-workspace-command-completion-at-point completion-at-point-functions))
    (should (local-variable-p 'completion-at-point-functions))))

(ert-deftest zettel-workspace-test-input-mode-installs-workspace-name-marking ()
  "The composer's mode marks open workspaces' names on every edit, buffer-locally."
  (with-temp-buffer
    (zettel-workspace-input-mode)
    (should (memq #'zettel-workspace--workspace-completion-on-change after-change-functions))
    (should (local-variable-p 'after-change-functions))))

;;;; ---- The composer verb call (`zettel-workspace--input-call') -----------------

(defvar zettel-workspace-test-input--call-log nil
  "Every (LEVEL . MESSAGE) the stubbed logging ladder received, newest first.")

(defvar zettel-workspace-test-input--verb-answer nil
  "What the stubbed verb answers: `(:response PLIST)' or `(:failure DETAIL)'.")

(defmacro zettel-workspace-test-input--with-call (&rest body)
  "Run BODY in a composer with the logging ladder recorded.
The stubbed verb answers `zettel-workspace-test-input--verb-answer' and pushes
its requests onto `zettel-workspace-test-input--select-requests'."
  (declare (indent 0))
  `(zettel-workspace-test-input--with
     (let ((zettel-workspace-test-input--select-requests nil)
           (zettel-workspace-test-input--call-log nil))
       (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                  (lambda (_ws fmt &rest args)
                    (push (cons :warn (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-input--call-log)))
                 ((symbol-function 'zettel-workspace--emit-error)
                  (lambda (_ws fmt &rest args)
                    (push (cons :error (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-input--call-log)))
                 ((symbol-function 'zettel-workspace--emit-info)
                  (lambda (_ws fmt &rest args)
                    (push (cons :info (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-input--call-log))))
         ,@body))))

(defun zettel-workspace-test-input--stub-verb (conn request &rest keys)
  "The stubbed verb: record CONN's REQUEST and answer per the bound `answer'."
  (ignore conn)
  (push request zettel-workspace-test-input--select-requests)
  (pcase (car zettel-workspace-test-input--verb-answer)
    (:response (funcall (plist-get keys :on-response) (cadr zettel-workspace-test-input--verb-answer)))
    (:failure (funcall (plist-get keys :on-failure) (cadr zettel-workspace-test-input--verb-answer)))))

(defun zettel-workspace-test-input--call (&optional on-success)
  "Call the stubbed verb `probe' through `zettel-workspace--input-call'.
ON-SUCCESS receives the success value; it defaults to ignoring it."
  (zettel-workspace--input-call
   "ws-one" :op "probe" :prefix "probe" :detail-name "what" :detail 'thing
   :rpc #'zettel-workspace-test-input--stub-verb
   :request (lambda (ref) (list :workspace ref))
   :on-success (or on-success #'ignore)
   :on-refused (lambda (cause) (format "refused %s" (plist-get cause :arm)))))

(defun zettel-workspace-test-input--call-logged-p (level regexp)
  "Return non-nil when a LEVEL record matching REGEXP was logged."
  (cl-some (lambda (entry) (and (eq (car entry) level) (string-match-p regexp (cdr entry))))
           zettel-workspace-test-input--call-log))

(ert-deftest zettel-workspace-test-input-call-sends-the-request-for-the-ref ()
  "The request is built from the daemon-minted ref and the send is logged."
  (zettel-workspace-test-input--with-call
    (let ((zettel-workspace-test-input--verb-answer '(:response (:arm :success :value nil))))
      (zettel-workspace-test-input--call))
    (should (equal zettel-workspace-test-input--select-requests
                   (list (list :workspace zettel-workspace-test-input--ref))))
    (should (zettel-workspace-test-input--call-logged-p :info "elisp.input.probe ws=ws-one what=thing"))))

(ert-deftest zettel-workspace-test-input-call-hands-the-success-value-on ()
  "A success's value reaches ON-SUCCESS and the composer stays quiet."
  (zettel-workspace-test-input--with-call
    (let ((got nil))
      (let ((zettel-workspace-test-input--verb-answer '(:response (:arm :success :value (:outcome 7)))))
        (zettel-workspace-test-input--call (lambda (value) (setq got value))))
      (should (equal got '(:outcome 7)))
      (should-not (zettel-workspace-test-input--notice)))))

(ert-deftest zettel-workspace-test-input-call-refusal-is-logged-and-flashed ()
  "A refusal is logged at WARN with its cause and flashes ON-REFUSED's text."
  (zettel-workspace-test-input--with-call
    (let ((zettel-workspace-test-input--verb-answer '(:response (:arm :error :value (:cause (:arm :ask-not-standing :value nil))))))
      (zettel-workspace-test-input--call))
    (should (zettel-workspace-test-input--call-logged-p :warn "elisp.input.probe-refused .*what=thing.*ask-not-standing"))
    (should (equal (zettel-workspace-test-input--notice) "probe: refused :ask-not-standing"))))

(ert-deftest zettel-workspace-test-input-call-handover-refusal-is-routed-not-warned ()
  "A handover arm goes to the handover walk, never logged as a refusal."
  (zettel-workspace-test-input--with-call
    (let ((routed nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-route-handover)
                 (lambda (_ws cause slug) (setq routed (list cause slug)) t)))
        (let ((zettel-workspace-test-input--verb-answer '(:response (:arm :error :value (:cause (:arm :transferring-away :value nil))))))
          (zettel-workspace-test-input--call)))
      (should (equal routed '((:arm :transferring-away :value nil) "elisp.input.probe-handover-refusal")))
      (should-not (zettel-workspace-test-input--call-logged-p :warn "probe-refused")))))

(ert-deftest zettel-workspace-test-input-call-unknown-arm-is-an-error ()
  "An answer arm the composer does not know is logged at ERROR."
  (zettel-workspace-test-input--with-call
    (let ((zettel-workspace-test-input--verb-answer '(:response (:arm :accepted :value nil))))
      (zettel-workspace-test-input--call))
    (should (zettel-workspace-test-input--call-logged-p :error "elisp.input.probe-unknown-arm .*:accepted"))))

(ert-deftest zettel-workspace-test-input-call-failure-is-logged-and-flashed ()
  "A transport failure is logged at WARN with the detail and flashed."
  (zettel-workspace-test-input--with-call
    (let ((zettel-workspace-test-input--verb-answer '(:failure (:kind :transport :message "down"))))
      (zettel-workspace-test-input--call))
    (should (zettel-workspace-test-input--call-logged-p :warn "elisp.input.probe-failure .*down"))
    (should (equal (zettel-workspace-test-input--notice) "probe: the daemon did not answer"))))

(ert-deftest zettel-workspace-test-input-call-without-a-ref-sends-nothing ()
  "No daemon-minted ref: nothing is sent, the miss is logged and flashed."
  (zettel-workspace-test-input--with-call
    (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
      (let ((zettel-workspace-test-input--verb-answer '(:response (:arm :success :value nil))))
        (zettel-workspace-test-input--call)))
    (should-not zettel-workspace-test-input--select-requests)
    (should (zettel-workspace-test-input--call-logged-p :warn "elisp.input.probe-no-ref"))
    (should (equal (zettel-workspace-test-input--notice) "probe: workspace not ready"))))

(ert-deftest zettel-workspace-test-input-call-without-a-connection-sends-nothing ()
  "No connection: nothing is sent, the miss is logged and flashed."
  (zettel-workspace-test-input--with-call
    (cl-letf (((symbol-function 'zettel-workspace-host-conn-or-primary) (lambda (_ws) nil)))
      (let ((zettel-workspace-test-input--verb-answer '(:response (:arm :success :value nil))))
        (zettel-workspace-test-input--call)))
    (should-not zettel-workspace-test-input--select-requests)
    (should (zettel-workspace-test-input--call-logged-p :warn "elisp.input.probe-no-conn"))
    (should (equal (zettel-workspace-test-input--notice) "probe: no daemon connection"))))

;;;; ---- Numbered answers ---------------------------------------------------

(defvar zettel-workspace-test-input--standing-ask nil
  "The `HostAsk' plist the stubbed host view reports for the composer's workspace.")

(defvar zettel-workspace-test-input--answer-requests nil
  "Every (VERB . REQUEST) a stubbed answer rpc received, newest first.")

(defun zettel-workspace-test-input--question-ask (selection labels)
  "A standing question ask whose shown question is SELECTION over LABELS."
  (list :row '(:value "row-q")
        :kind (list :arm :question
                    :value (list :question-text "Which?"
                                 :selection (list :arm selection
                                                  :value (list :options
                                                               (mapcar (lambda (l) (list :label l)) labels)))))))

(defun zettel-workspace-test-input--permission-ask (standing)
  "A standing permission ask, offering a standing form when STANDING."
  (list :row '(:value "row-p")
        :kind (list :arm :permission :value (list :standing-offered standing))))

(defmacro zettel-workspace-test-input--with-ask (ask &rest body)
  "Run BODY in a composer whose standing ask is ASK and whose answer rpcs succeed."
  (declare (indent 1))
  `(zettel-workspace-test-input--with
     (let ((zettel-workspace-test-input--standing-ask ,ask)
           (zettel-workspace-test-input--answer-requests nil)
           (zettel-workspace-test-input--verb-answer '(:response (:arm :success :value nil))))
       (cl-letf (((symbol-function 'zettel-workspace-host-standing-ask)
                  (lambda (_ws) zettel-workspace-test-input--standing-ask))
                 ((symbol-function 'zettel-workspace-rpc-update-question-draft)
                  (lambda (conn request &rest keys)
                    (push (cons :update-question-draft request) zettel-workspace-test-input--answer-requests)
                    (apply #'zettel-workspace-test-input--stub-verb conn request keys)))
                 ((symbol-function 'zettel-workspace-rpc-answer-permission)
                  (lambda (conn request &rest keys)
                    (push (cons :answer-permission request) zettel-workspace-test-input--answer-requests)
                    (apply #'zettel-workspace-test-input--stub-verb conn request keys))))
         (with-current-buffer zettel-workspace-test-input--buffer
           ,@body)))))

(defun zettel-workspace-test-input--type-digit (char)
  "Type CHAR into the current composer through the digit command."
  (let ((last-command-event char))
    (zettel-workspace-input-digit)))

(ert-deftest zettel-workspace-test-input-permission-buttons-follow-the-drawn-order ()
  "Allow once, always allow only when offered, then deny."
  (should (equal (zettel-workspace--input-permission-buttons '(:standing-offered nil))
                 '(:allow-once :deny)))
  (should (equal (zettel-workspace--input-permission-buttons '(:standing-offered t))
                 '(:allow-once :allow-standing :deny))))

(ert-deftest zettel-workspace-test-input-question-choices-are-its-options-in-order ()
  "A question's choices are picks of its options, in the served order."
  (should (equal (zettel-workspace--input-ask-choices
                  (zettel-workspace-test-input--question-ask :single-select '("a" "b")))
                 '((:verb :pick :row (:value "row-q") :question-text "Which?" :label "a")
                   (:verb :pick :row (:value "row-q") :question-text "Which?" :label "b")))))

(ert-deftest zettel-workspace-test-input-permission-choices-are-its-buttons ()
  "A permission's choices are its buttons, naming the card's row."
  (should (equal (zettel-workspace--input-ask-choices (zettel-workspace-test-input--permission-ask t))
                 '((:verb :permission :row (:value "row-p") :answer :allow-once)
                   (:verb :permission :row (:value "row-p") :answer :allow-standing)
                   (:verb :permission :row (:value "row-p") :answer :deny)))))

(ert-deftest zettel-workspace-test-input-an-unknown-ask-kind-fails-loudly ()
  "An ask kind the composer cannot number is an error, never silence."
  (should-error (zettel-workspace--input-ask-choices '(:row (:value "r") :kind (:arm :survey :value nil)))))

(ert-deftest zettel-workspace-test-input-numbered-choice-cases ()
  "A digit names a choice only from a blank composer, in range, with an ask
standing."
  (dolist (case `(("no ask" nil "" ?1 nil)
                  ("in range" ,(zettel-workspace-test-input--question-ask :single-select '("a" "b")) "" ?2 "b")
                  ("after whitespace" ,(zettel-workspace-test-input--question-ask :single-select '("a" "b")) "  \n " ?1 "a")
                  ("after text" ,(zettel-workspace-test-input--question-ask :single-select '("a" "b")) "x" ?1 nil)
                  ("out of range" ,(zettel-workspace-test-input--question-ask :single-select '("a" "b")) "" ?3 nil)
                  ("zero" ,(zettel-workspace-test-input--question-ask :single-select '("a" "b")) "" ?0 nil)
                  ("not a digit" ,(zettel-workspace-test-input--question-ask :single-select '("a" "b")) "" ?a nil)))
    (pcase-let ((`(,name ,ask ,text ,char ,want) case))
      (zettel-workspace-test-input--with-ask ask
        (insert text)
        (should (equal (list name (plist-get (zettel-workspace--input-numbered-choice "ws-one" char) :label))
                       (list name want)))))))

(ert-deftest zettel-workspace-test-input-a-digit-answers-a-single-select-at-once ()
  "A digit in an empty composer picks the option, sends nothing else, inserts
nothing."
  (zettel-workspace-test-input--with-ask (zettel-workspace-test-input--question-ask :single-select '("a" "b"))
    (zettel-workspace-test-input--type-digit ?2)
    (should (equal zettel-workspace-test-input--answer-requests
                   `((:update-question-draft
                      :workspace ,zettel-workspace-test-input--ref :question (:value "row-q")
                      :edit (:arm :pick :value (:question-text "Which?" :label "b"))))))
    (should (equal (zettel-workspace-test-input--composer-text) ""))
    (should-not zettel-workspace-test-input--submitted)))

(ert-deftest zettel-workspace-test-input-a-digit-toggles-a-multi-select-option ()
  "On a multi-select the digit is the same pick, which the daemon reads as a
toggle."
  (zettel-workspace-test-input--with-ask (zettel-workspace-test-input--question-ask :multi-select '("a" "b"))
    (zettel-workspace-test-input--type-digit ?1)
    (should (equal (plist-get (cdar zettel-workspace-test-input--answer-requests) :edit)
                   '(:arm :pick :value (:question-text "Which?" :label "a"))))))

(ert-deftest zettel-workspace-test-input-a-digit-presses-a-permission-button ()
  "On a permission the digit presses the button in drawn order."
  (dolist (case '((nil ?2 :deny) (t ?2 :allow-standing) (t ?3 :deny) (nil ?1 :allow-once)))
    (pcase-let ((`(,standing ,char ,want) case))
      (zettel-workspace-test-input--with-ask (zettel-workspace-test-input--permission-ask standing)
        (zettel-workspace-test-input--type-digit char)
        (should (equal zettel-workspace-test-input--answer-requests
                       `((:answer-permission
                          :workspace ,zettel-workspace-test-input--ref :permission (:value "row-p")
                          :answer ,want))))))))

(ert-deftest zettel-workspace-test-input-a-digit-with-no-card-is-typed ()
  "With no card standing the digit is inserted and nothing is sent."
  (zettel-workspace-test-input--with-ask nil
    (zettel-workspace-test-input--type-digit ?1)
    (should (equal (zettel-workspace-test-input--composer-text) "1"))
    (should-not zettel-workspace-test-input--answer-requests)))

(ert-deftest zettel-workspace-test-input-a-digit-after-text-is-typed ()
  "A digit after other text is part of the text, even with a card standing."
  (zettel-workspace-test-input--with-ask (zettel-workspace-test-input--question-ask :single-select '("a" "b"))
    (insert "x")
    (zettel-workspace-test-input--type-digit ?1)
    (should (equal (zettel-workspace-test-input--composer-text) "x1"))
    (should-not zettel-workspace-test-input--answer-requests)))

(ert-deftest zettel-workspace-test-input-a-digit-out-of-range-is-typed ()
  "A digit naming no choice of the card is typed."
  (zettel-workspace-test-input--with-ask (zettel-workspace-test-input--permission-ask nil)
    (zettel-workspace-test-input--type-digit ?3)
    (should (equal (zettel-workspace-test-input--composer-text) "3"))
    (should-not zettel-workspace-test-input--answer-requests)))

(ert-deftest zettel-workspace-test-input-control-return-confirms-a-multi-select ()
  "`C-RET' from an empty composer confirms the shown multi-select."
  (zettel-workspace-test-input--with-ask (zettel-workspace-test-input--question-ask :multi-select '("a" "b"))
    (zettel-workspace-input-control-return)
    (should (equal zettel-workspace-test-input--answer-requests
                   `((:update-question-draft
                      :workspace ,zettel-workspace-test-input--ref :question (:value "row-q")
                      :edit (:arm :confirm :value (:question-text "Which?"))))))
    (should-not zettel-workspace-test-input--submitted)))

(ert-deftest zettel-workspace-test-input-control-return-from-an-empty-composer-sends-held-now ()
  "`C-RET' from an empty composer with no multi-select standing sends the held
prompt now."
  (dolist (ask (list (zettel-workspace-test-input--question-ask :single-select '("a"))
                     (zettel-workspace-test-input--permission-ask nil)
                     nil))
    (zettel-workspace-test-input--with-ask ask
      (let ((held nil) (now nil))
        (cl-letf (((symbol-function 'zettel-workspace-send-held-now) (lambda () (setq held t)))
                  ((symbol-function 'zettel-workspace-send-now) (lambda (&optional _ws) (setq now t))))
          (zettel-workspace-input-control-return))
        (should held)
        (should-not now)
        (should-not zettel-workspace-test-input--answer-requests)))))

(ert-deftest zettel-workspace-test-input-control-return-with-text-sends-it-now ()
  "`C-RET' over words sends them now, a multi-select standing or not."
  (dolist (ask (list (zettel-workspace-test-input--question-ask :multi-select '("a")) nil))
    (zettel-workspace-test-input--with-ask ask
      (insert "words")
      (let ((held nil) (now nil))
        (cl-letf (((symbol-function 'zettel-workspace-send-held-now) (lambda () (setq held t)))
                  ((symbol-function 'zettel-workspace-send-now) (lambda (&optional ws) (push ws now))))
          (zettel-workspace-input-control-return))
        (should (equal now (list (zettel-workspace--ws-current-name))))
        (should-not held)
        (should-not zettel-workspace-test-input--answer-requests)))))

(ert-deftest zettel-workspace-test-input-send-now-asks-for-the-now-delivery ()
  "`zettel-workspace-send-now' submits the composer's words as a user send,
delivered now."
  (zettel-workspace-test-input--with
    (with-current-buffer zettel-workspace-test-input--buffer
      (insert "do this now")
      ;; Act
      (zettel-workspace-send-now)
      ;; Assert
      (let ((request (car zettel-workspace-test-input--submitted)))
        (should (eq (plist-get request :delivery) :now))
        (should (eq (plist-get request :origin) :user-sent))
        (should (equal (buffer-string) ""))))))

(ert-deftest zettel-workspace-test-input-send-now-from-an-empty-composer-sends-nothing ()
  "`zettel-workspace-send-now' over nothing submits nothing, as `RET' does."
  (zettel-workspace-test-input--with
    (with-current-buffer zettel-workspace-test-input--buffer
      (cl-letf (((symbol-function 'zettel-workspace-verb-retry-vendor-error) #'ignore))
        ;; Act
        (zettel-workspace-send-now))
      ;; Assert
      (should-not zettel-workspace-test-input--submitted))))

(defmacro zettel-workspace-test-input--with-release (answer &rest body)
  "Run BODY with `zettel-workspace-verbs--send' stubbed to record its requests and
answer ANSWER."
  (declare (indent 1))
  `(let ((zettel-workspace-test-input--release-requests nil)
         (zettel-workspace--input-last-sent-turns (make-hash-table :test #'equal)))
     (cl-letf (((symbol-function 'zettel-workspace-verbs--conn) (lambda (&optional _ws) 'conn))
               ((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) '(:id "ws-id")))
               ((symbol-function 'zettel-workspace-verbs--send)
                (lambda (rpc _conn request &rest keys)
                  (push (list rpc request) zettel-workspace-test-input--release-requests)
                  (let ((answer ,answer))
                    (if (eq (car answer) :success)
                        (funcall (plist-get keys :on-success) nil)
                      (funcall (plist-get keys :on-error) (cdr answer)))))))
       ,@body)))

(defvar zettel-workspace-test-input--release-requests nil
  "The UpdateHeldPrompt requests `zettel-workspace-test-input--with-release'
recorded.")

(ert-deftest zettel-workspace-test-input-send-held-now-releases-the-latest-sent-turn ()
  "`C-RET' releases the turn the composer last sent and leaves the composer alone."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--with-release '(:success)
      (with-current-buffer zettel-workspace-test-input--buffer
        (insert "half written")
        (zettel-workspace--input-remember-sent-turn (zettel-workspace--ws-current-name) '(:value "t1"))
        (zettel-workspace--input-remember-sent-turn (zettel-workspace--ws-current-name) '(:value "t2"))
        (zettel-workspace-send-held-now)
        (should (equal (buffer-string) "half written"))
        (should (equal zettel-workspace-test-input--release-requests
                       '((zettel-workspace-rpc-update-held-prompt
                          (:workspace (:id "ws-id") :turn (:value "t2")
                           :action (:arm :release :value nil))))))))))

(ert-deftest zettel-workspace-test-input-send-held-now-with-nothing-sent-says-so ()
  "With no prompt sent from the composer, `C-RET' says so and calls nothing."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--with-release '(:success)
      (with-current-buffer zettel-workspace-test-input--buffer
        (let ((said nil))
          (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
            (zettel-workspace-send-held-now))
          (should (null zettel-workspace-test-input--release-requests))
          (should (cl-some (lambda (m) (string-match-p "no prompt sent" m)) said)))))))

(ert-deftest zettel-workspace-test-input-send-held-now-refusals-are-said-and-logged ()
  "Each refusal of the release is logged with its cause and worded in the echo
area."
  (dolist (case '((:no-such-hold nil "no longer held")
                  (:already-delivered nil "already delivered")
                  (:being-delivered nil "being delivered")
                  (:release-refused (:cause (:arm :cold-gate :value nil)) "cold gate")))
    (pcase-let ((`(,arm ,value ,text) case))
      (zettel-workspace-test-input--with
        (zettel-workspace-test-input--with-release `(:error :cause (:arm ,arm :value ,value))
          (with-current-buffer zettel-workspace-test-input--buffer
            (zettel-workspace--input-remember-sent-turn (zettel-workspace--ws-current-name) '(:value "t1"))
            (let ((said nil) (logged nil))
              (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) said)))
                        ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into logged)))
                (zettel-workspace-send-held-now))
              (should (cl-some (lambda (m) (string-match-p text m)) said))
              (should (cl-some (lambda (m) (string-match-p "send-held-now-refused .*t1" m)) logged)))))))))

(ert-deftest zettel-workspace-test-input-release-refused-text-words-each-cause-apart ()
  "Each cause of a refused release has a sentence of its own."
  (let ((texts (mapcar (lambda (arm) (zettel-workspace--input-release-refused-text (list :arm arm :value nil)))
                       '(:being-edited :behind-edit :cold-gate :session-refused))))
    (should (= (length (delete-dups (copy-sequence texts))) 4))
    (should-not (member "the daemon will not send that prompt now" texts))))

(ert-deftest zettel-workspace-test-input-release-refused-text-fails-on-an-unknown-cause ()
  "A cause the editor does not know is logged and signalled, never a generic
sentence."
  (let ((logged nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into logged)))
      (should-error (zettel-workspace--input-release-refused-text (list :arm :mystery :value nil))))
    (should (cl-some (lambda (m) (string-match-p "release-refused-unknown-cause .*mystery" m)) logged))))

(ert-deftest zettel-workspace-test-input-send-held-now-leaves-handover-refusals-to-the-dispatcher ()
  "A handover arm is not claimed, so the verbs dispatcher routes it."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--with-release '(:error :cause (:arm :transferring-away :value (:address "a")))
      (with-current-buffer zettel-workspace-test-input--buffer
        (zettel-workspace--input-remember-sent-turn (zettel-workspace--ws-current-name) '(:value "t1"))
        (let ((said nil))
          (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
            (zettel-workspace-send-held-now))
          (should-not (cl-some (lambda (m) (string-match-p "send now:" m)) said)))))))

(ert-deftest zettel-workspace-test-input-control-return-with-text-leaves-the-held-prompt-held ()
  "Words in the composer and a held prompt: the words go now, and no release is
asked."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--with-release '(:success)
      (with-current-buffer zettel-workspace-test-input--buffer
        (insert "go now")
        (zettel-workspace--input-remember-sent-turn (zettel-workspace--ws-current-name) '(:value "t1"))
        (cl-letf (((symbol-function 'zettel-workspace-host-standing-ask) #'ignore))
          (zettel-workspace-input-control-return))
        (should-not zettel-workspace-test-input--release-requests)
        (should (eq (plist-get (car (last zettel-workspace-test-input--submitted)) :delivery) :now))))))

(ert-deftest zettel-workspace-test-input-control-return-from-an-empty-composer-releases-the-held-prompt ()
  "An empty composer and a held prompt: the held prompt goes now, and nothing is
submitted."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--with-release '(:success)
      (with-current-buffer zettel-workspace-test-input--buffer
        (zettel-workspace--input-remember-sent-turn (zettel-workspace--ws-current-name) '(:value "t1"))
        (cl-letf (((symbol-function 'zettel-workspace-host-standing-ask) #'ignore))
          (zettel-workspace-input-control-return))
        (should (= (length zettel-workspace-test-input--release-requests) 1))
        (should-not zettel-workspace-test-input--submitted)))))

(ert-deftest zettel-workspace-test-input-only-a-composer-send-is-remembered ()
  "A minted turn from the composer is remembered, one from a canned send is not."
  (let ((zettel-workspace--input-last-sent-turns (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'zettel-workspace--input-accepted) #'ignore)
              ((symbol-function 'zettel-workspace--run-send-posthooks) #'ignore))
      (zettel-workspace--input-on-success "w" "x" :user-sent '(:arm :turn :value (:turn (:value "c"))) nil)
      (should-not (gethash "w" zettel-workspace--input-last-sent-turns))
      (zettel-workspace--input-on-success "w" "x" :user-sent '(:arm :turn :value (:turn (:value "t"))) t)
      (should (equal (gethash "w" zettel-workspace--input-last-sent-turns) '(:value "t"))))))

(ert-deftest zettel-workspace-test-input-a-settled-card-refusal-says-so ()
  "A card that settled before the answer is refused, logged and flashed."
  (zettel-workspace-test-input--with-ask (zettel-workspace-test-input--question-ask :single-select '("a"))
    (let ((zettel-workspace-test-input--verb-answer
           '(:response (:arm :error :value (:cause (:arm :ask-not-standing :value nil)))))
          (warned nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        (zettel-workspace-test-input--type-digit ?1))
      (should (cl-some (lambda (m) (string-match-p "elisp.input.answer-question-refused .*:label \"a\".*ask-not-standing" m))
                       warned))
      (should (equal (zettel-workspace-test-input--notice) "answer: the card was already answered")))))

(ert-deftest zettel-workspace-test-input-answer-refusal-texts ()
  "Each refusal a numbered answer can meet has its own sentence."
  (should (equal (mapcar (lambda (arm) (zettel-workspace--input-answer-refusal-text (list :arm arm :value nil)))
                         '(:ask-not-standing :ask-session-ended :unserved-value :no-standing-offer :no-session :other))
                 '("the card was already answered"
                   "the question's session ended before it was answered; nothing was sent"
                   "the card no longer offers that choice"
                   "the card offers no always allow" "the workspace has no session"
                   "answer refused"))))

(ert-deftest zettel-workspace-test-input-an-answer-of-no-verb-fails-loudly ()
  "A numbered answer with a verb the composer has no rpc for is an error."
  (should-error (zettel-workspace--input-answer-choice "ws-one" '(:verb :survey :row (:value "r")))))

(ert-deftest zettel-workspace-test-input-digits-are-bound-to-the-numbered-answer ()
  "1-9 run the numbered answer in the composer; 0 stays an ordinary key."
  (dolist (digit (number-sequence ?1 ?9))
    (should (eq (lookup-key zettel-workspace-input-mode-map (string digit)) #'zettel-workspace-input-digit)))
  (should-not (eq (lookup-key zettel-workspace-input-mode-map "0") #'zettel-workspace-input-digit)))

(ert-deftest zettel-workspace-test-input-control-return-is-bound ()
  "`C-RET' runs the confirm-or-postfix command in the composer."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "C-<return>"))
              #'zettel-workspace-input-control-return)))

;;;; ---- Resending a selected prompt, and answering a response's branch ----

(defmacro zettel-workspace-test-input--with-edit-stubs (&rest body)
  "Run BODY with the composer's focus and flash recorded, as `focused' and
`flashed'."
  (declare (indent 0))
  `(let (focused flashed)
     (cl-letf (((symbol-function 'zettel-workspace-input-focus-for-reply) (lambda (ws) (push ws focused)))
               ((symbol-function 'zettel-workspace--input-flash) (lambda (_ws text) (push text flashed))))
       ,@body)))

;;;; ---- Answering a response's branch ----

(ert-deftest zettel-workspace-test-input-compose-entry-opens-a-blank-entry ()
  "A branch click opens a blank entry answering its label, whatever the composer
held."
  (dolist (case '(("an empty composer" "" "3.1 - ")
                  ("a composer ending mid-line" "my draft" "my draft\n3.1 - ")
                  ("a composer ending on a fresh line" "my draft\n" "my draft\n3.1 - ")))
    (zettel-workspace-test-input--focusing nil
      ;; Arrange
      (zettel-workspace-test-input--type (nth 1 case))
      ;; Act
      (zettel-workspace-input-compose-entry "ws-one" "3.1")
      ;; Assert
      (should (equal (list (car case) (zettel-workspace-test-input--composer-text))
                     (list (car case) (nth 2 case)))))))

(ert-deftest zettel-workspace-test-input-compose-entry-focuses-the-composer-in-insert-state ()
  "The composer takes the keyboard in insert state."
  (zettel-workspace-test-input--focusing t
    ;; Act
    (zettel-workspace-input-compose-entry "ws-one" "3.1")
    ;; Assert
    (should (equal (list (selected-window) insert-buffers)
                   (list composer-window (list zettel-workspace-test-input--buffer))))))

(ert-deftest zettel-workspace-test-input-compose-entry-puts-point-after-the-entry ()
  "Point stands right after `LABEL - ', in the composer's window too."
  (zettel-workspace-test-input--focusing t
    ;; Arrange
    (zettel-workspace-test-input--type "my draft")
    (with-current-buffer zettel-workspace-test-input--buffer (goto-char (point-min)))
    (set-window-point composer-window 1)
    ;; Act
    (zettel-workspace-input-compose-entry "ws-one" "3.1")
    ;; Assert
    (let ((end (with-current-buffer zettel-workspace-test-input--buffer (point-max))))
      (should (equal (list (window-point composer-window)
                           (with-current-buffer zettel-workspace-test-input--buffer (point)))
                     (list end end))))))

(ert-deftest zettel-workspace-test-input-compose-entry-is-recorded-at-info ()
  "Opening the entry leaves an INFO record naming the label."
  (zettel-workspace-test-input--focusing t
    ;; Act
    (zettel-workspace-input-compose-entry "ws-one" "3.1")
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "elisp.input.compose-entry ws=ws-one label=3.1" m)) infos))))

(ert-deftest zettel-workspace-test-input-compose-entry-without-a-composer-changes-nothing ()
  "A workspace with no composer has nothing to open an entry in: recorded at WARN."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--with-edit-stubs
      (let (warned)
        (cl-letf (((symbol-function 'zettel-workspace--input-buffer) (lambda (_ws) nil))
                  ((symbol-function 'zettel-workspace--emit-warn)
                   (zettel-workspace-test--record-into warned)))
          ;; Act
          (zettel-workspace-input-compose-entry "ws-one" "3.1"))
        ;; Assert
        (should (and (string-match-p "elisp.input.compose-entry-no-composer ws=ws-one label=3.1" (car warned))
                     (null focused)
                     (equal (zettel-workspace-test-input--composer-text) "")))))))

(ert-deftest zettel-workspace-test-input-resend-is-nil-for-an-empty-composer ()
  "With nothing to send, RET only rolls back."
  (zettel-workspace-test-input--with
    ;; Act / Assert
    (should-not (zettel-workspace--input-resend "ws-one"))))

(ert-deftest zettel-workspace-test-input-resend-sends-the-composer-whole ()
  "The composer's words are resent whole."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "new words")
    ;; Act
    (let ((resend (zettel-workspace--input-resend "ws-one")))
      ;; Assert
      (should (equal (list (plist-get resend :raw) (plist-get (plist-get resend :edit) :arm) (plist-get resend :origin))
                     '("new words" :whole :user-sent))))))

(ert-deftest zettel-workspace-test-input-resend-carries-images-in-place ()
  "A composer holding an image beside its words is resent whole, images in place."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--compose "look " '("/tmp/a.png"))
    ;; Act
    (let ((edit (plist-get (zettel-workspace--input-resend "ws-one") :edit)))
      ;; Assert
      (should (equal (plist-get edit :arm) :whole))
      (should (equal (plist-get (plist-get (plist-get (plist-get edit :value) :said) :content) :blocks)
                     (list (zettel-workspace-test-input--words-block "look ")
                           (zettel-workspace-test-input--image-block "/tmp/a.png")))))))

(ert-deftest zettel-workspace-test-input-resend-refuses-a-missing-image ()
  "A composer holding an image whose file is gone resends nothing, as a send
refuses."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--gone '("/tmp/gone.png"))
    (zettel-workspace-test-input--compose "look " '("/tmp/gone.png"))
    (let (recorded)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into recorded)))
        ;; Act / Assert
        (should-error (zettel-workspace--input-resend "ws-one") :type 'user-error))
      (should (member "elisp.input.send-refused-missing-images ws=ws-one paths=(\"/tmp/gone.png\")"
                      recorded)))))

(ert-deftest zettel-workspace-test-input-resend-mints-a-key-each-time ()
  "Every resend carries a fresh idempotency key."
  (zettel-workspace-test-input--with
    ;; Arrange
    (zettel-workspace-test-input--type "words")
    ;; Act / Assert
    (should-not (equal (plist-get (zettel-workspace--input-resend "ws-one") :key)
                       (plist-get (zettel-workspace--input-resend "ws-one") :key)))))

(ert-deftest zettel-workspace-test-input-selection-return-resends-the-composer-to-a-selected-prompt ()
  "`RET' on a selected prompt with words in the composer rolls back and resends
them."
  (zettel-workspace-test-input--with-host-selection :prompt
    ;; Arrange
    (zettel-workspace-test-input--type "the new words")
    (let (rolled)
      (cl-letf (((symbol-function 'zettel-workspace--input-rollback)
                 (lambda (ws files &optional prompt resend) (push (list ws files prompt (plist-get resend :raw)) rolled))))
        ;; Act
        (zettel-workspace-input-selection-return))
      ;; Assert
      (should (equal rolled '(("ws-one" :keep-files nil "the new words")))))))

(defun zettel-workspace-test-input--resend-of (text)
  "A whole resend of TEXT, as `zettel-workspace--input-resend' builds it."
  (list :raw text :said (zettel-workspace--input-said (list text)) :key "k-resend" :origin :user-sent
        :edit (list :arm :whole :value (list :said (zettel-workspace--input-said (list text))))))

(defun zettel-workspace-test-input--resent (answer)
  "A RollBack success whose resend answered ANSWER."
  (list :response (list :arm :success
                        :value (list :prompt (zettel-workspace-test-input--said) :resend answer))))

(ert-deftest zettel-workspace-test-input-rollback-resend-rides-the-request ()
  "A confirmed rollback with a resend sends it with its key, origin and edit."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--resent '(:arm :success :value (:arm :turn :value (:turn (:value "t2")))))
    ;; Arrange
    (zettel-workspace-test-input--type "new words")
    ;; Act
    (zettel-workspace--input-rollback "ws-one" :keep-files nil (zettel-workspace-test-input--resend-of "new words"))
    ;; Assert
    (should (equal (plist-get (zettel-workspace-test-input--roll-back-sent) :resend)
                   (list :idempotency-key "k-resend" :origin :user-sent
                         :edit (list :arm :whole :value (list :said (zettel-workspace--input-said (list "new words")))))))))

(ert-deftest zettel-workspace-test-input-rollback-resent-clears-the-composer ()
  "The resend's words left the composer, so an accepted resend leaves it empty."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--resent '(:arm :success :value (:arm :turn :value (:turn (:value "t2")))))
    ;; Arrange
    (zettel-workspace-test-input--type "new words")
    ;; Act
    (zettel-workspace--input-rollback "ws-one" :keep-files nil (zettel-workspace-test-input--resend-of "new words"))
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) ""))))

(ert-deftest zettel-workspace-test-input-rollback-refused-restores-the-resend-to-the-composer ()
  "A refused rollback sent nothing, so the composer gets its words back."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--refusal :unseen-prompt nil)
    ;; Arrange
    (zettel-workspace-test-input--type "new words")
    ;; Act
    (zettel-workspace--input-rollback "ws-one" :keep-files nil (zettel-workspace-test-input--resend-of "new words"))
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) "new words"))))

(ert-deftest zettel-workspace-test-input-rollback-failure-restores-the-resend-to-the-composer ()
  "A rollback the daemon never answered sent nothing, so the composer gets its
words back."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (list :failure '(:kind :transport :message "gone"))
    ;; Arrange
    (zettel-workspace-test-input--type "new words")
    ;; Act
    (zettel-workspace--input-rollback "ws-one" :keep-files nil (zettel-workspace-test-input--resend-of "new words"))
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) "new words"))))

(ert-deftest zettel-workspace-test-input-rollback-resend-refused-restores-the-composer ()
  "A resend the daemon refused did not land, so the composer gets its words back."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (zettel-workspace-test-input--resent '(:arm :error :value (:reason (:arm :no-session :value nil))))
    ;; Arrange
    (zettel-workspace-test-input--type "new words")
    ;; Act
    (zettel-workspace--input-rollback "ws-one" :keep-files nil (zettel-workspace-test-input--resend-of "new words"))
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) "new words"))))

(ert-deftest zettel-workspace-test-input-rollback-resend-is-not-refilled-with-the-rolled-back-prompt ()
  "An accepted resend leaves the rolled-back prompt out of the composer."
  (zettel-workspace-test-input--with-rollback
      (zettel-workspace-test-input--plan-answer (zettel-workspace-test-input--plan)) t
      (list :response (list :arm :success
                            :value (list :prompt (zettel-workspace-test-input--said (zettel-workspace-test-input--text-block "old words"))
                                         :resend '(:arm :success :value (:arm :turn :value (:turn (:value "t2")))))))
    ;; Arrange
    (zettel-workspace-test-input--type "new words")
    ;; Act
    (zettel-workspace--input-rollback "ws-one" :keep-files nil (zettel-workspace-test-input--resend-of "new words"))
    ;; Assert
    (should-not (string-match-p "old words" (zettel-workspace-test-input--composer-text)))))

(ert-deftest zettel-workspace-input-set-aside-erases-the-composer ()
  "Setting aside leaves the composer empty."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    ;; Act
    (with-current-buffer buf (zettel-workspace--input-set-aside "ws-q"))
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) ""))))

(ert-deftest zettel-workspace-input-set-aside-answers-the-text-with-its-properties ()
  "The answer's text keeps its text properties, so an image comes back."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert (propertize "my draft" 'zettel-workspace-test-mark t)))
    ;; Act
    (let ((set (with-current-buffer buf (zettel-workspace--input-set-aside "ws-q"))))
      ;; Assert
      (should (equal (plist-get set :text) "my draft"))
      (should (get-text-property 0 'zettel-workspace-test-mark (plist-get set :text))))))

(ert-deftest zettel-workspace-input-set-aside-answers-the-history-item-it-added ()
  "The answer's entry is the very history item the save pushed."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    ;; Act
    (let ((set (with-current-buffer buf (zettel-workspace--input-set-aside "ws-q"))))
      ;; Assert
      (should (eq (plist-get set :entry)
                  (car (buffer-local-value 'zettel-workspace--input-history buf))))
      (should (equal (plist-get set :entry) "my draft")))))

(ert-deftest zettel-workspace-input-set-aside-of-the-ring-head-answers-no-entry ()
  "Words already at the ring's head add no item, so no entry is answered."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf
      (setq zettel-workspace--input-history (list "sent before"))
      (insert "sent before"))
    ;; Act
    (let ((set (with-current-buffer buf (zettel-workspace--input-set-aside "ws-q"))))
      ;; Assert
      (should (equal (plist-get set :text) "sent before"))
      (should-not (plist-get set :entry))
      (should (equal (zettel-workspace-test-input--question-history buf) '("sent before"))))))

(ert-deftest zettel-workspace-input-set-aside-of-a-blank-composer-answers-nil ()
  "A blank composer has nothing to set aside, and adds no history item."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "  "))
    ;; Act / Assert
    (should-not (with-current-buffer buf (zettel-workspace--input-set-aside "ws-q")))
    (should-not (zettel-workspace-test-input--question-history buf))))

(ert-deftest zettel-workspace-input-set-aside-is-shared-by-every-takeover ()
  "An asked question and a highlight both set the draft aside through the helper."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (let (calls)
      (cl-letf (((symbol-function 'zettel-workspace--input-set-aside)
                 (lambda (ws) (push ws calls) nil)))
        ;; Act
        (zettel-workspace-input-response-question "ws-q" :asked)
        (zettel-workspace-input-text-highlighted "ws-q"))
      ;; Assert
      (should (equal calls '("ws-q" "ws-q"))))))

;;;; ---- A highlight in a response sets the draft aside ----

(ert-deftest zettel-workspace-input-a-highlight-clears-the-composer-into-history ()
  "A highlight saves the draft to history and clears the composer."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    ;; Act
    (zettel-workspace-input-text-highlighted "ws-q")
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) ""))
    (should (equal (zettel-workspace-test-input--question-history buf) '("my draft")))))

(ert-deftest zettel-workspace-input-a-highlight-over-an-empty-composer-sets-nothing-aside ()
  "A highlight over an empty composer keeps no draft and records it."
  (zettel-workspace-test-input--with-question
    (let (infos)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos)))
        ;; Act
        (zettel-workspace-input-text-highlighted "ws-q"))
      ;; Assert
      (should-not (buffer-local-value 'zettel-workspace--input-highlight-draft buf))
      (should (member "elisp.input.text-highlighted ws=ws-q outcome=empty draft-len=0 entry=nil" infos)))))

(ert-deftest zettel-workspace-input-a-second-highlight-keeps-the-reply-being-written ()
  "A highlight while a draft is aside leaves the composer's reply alone."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (zettel-workspace-input-text-highlighted "ws-q")
    (with-current-buffer buf (insert "why?"))
    ;; Act
    (zettel-workspace-input-text-highlighted "ws-q")
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) "why?"))
    (should (equal (plist-get (buffer-local-value 'zettel-workspace--input-highlight-draft buf) :text)
                   "my draft"))))

(ert-deftest zettel-workspace-input-a-highlight-with-no-composer-is-recorded ()
  "A workspace with no composer records the highlight and edits nothing."
  (let (infos)
    (cl-letf (((symbol-function 'zettel-workspace--input-buffer) (lambda (_ws) nil))
              ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos)))
      ;; Act
      (zettel-workspace-input-text-highlighted "ws-none"))
    ;; Assert
    (should (member "elisp.input.text-highlighted ws=ws-none outcome=no-composer" infos))))

(ert-deftest zettel-workspace-input-an-accepted-send-puts-the-highlight-draft-back ()
  "The next accepted composer send restores the draft the highlight set aside."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (zettel-workspace-input-text-highlighted "ws-q")
    ;; Act
    (zettel-workspace--input-accepted "ws-q" "why?" :response-revising t)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) "my draft"))
    (should-not (buffer-local-value 'zettel-workspace--input-highlight-draft buf))))

(ert-deftest zettel-workspace-input-a-restored-highlight-draft-leaves-history ()
  "The restored draft's history item is taken out; the sent prompt stays."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (zettel-workspace-input-text-highlighted "ws-q")
    (with-current-buffer buf (zettel-workspace--history-push "why?"))
    ;; Act
    (zettel-workspace--input-restore-highlight-draft "ws-q")
    ;; Assert
    (should (equal (zettel-workspace-test-input--question-history buf) '("why?")))
    (should-not (buffer-local-value 'zettel-workspace--history-discard-entry buf))))

(ert-deftest zettel-workspace-input-a-restored-highlight-draft-reports-its-entries ()
  "The restored draft's entries are reported, since no command ran to do it."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "1.1.2.3 - why"))
    (zettel-workspace-input-text-highlighted "ws-q")
    (let (reported)
      (cl-letf (((symbol-function 'zettel-workspace-prompt-entries-report-now)
                 (lambda () (push (buffer-string) reported))))
        ;; Act
        (zettel-workspace--input-restore-highlight-draft "ws-q"))
      ;; Assert
      (should (equal reported '("1.1.2.3 - why"))))))

(ert-deftest zettel-workspace-input-a-refusal-restore-reports-its-entries ()
  "A refused prompt put back reports the composer's entries."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (let (reported)
      (cl-letf (((symbol-function 'zettel-workspace-prompt-entries-report-now)
                 (lambda () (push (buffer-string) reported)))
                ((symbol-function 'zettel-workspace--history-save) #'ignore))
        ;; Act
        (zettel-workspace--input-restore
         "ws-q" (list :buffer buf :text "1.2 - hm" :point 9 :history nil :history-index nil))
        ;; Assert
        (should (equal reported '("1.2 - hm")))))))

(ert-deftest zettel-workspace-input-a-restored-highlight-draft-keeps-an-older-identical-prompt ()
  "A draft already at the ring's head added no item, so no item is removed."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf
      (setq zettel-workspace--input-history (list "sent before"))
      (insert "sent before"))
    (zettel-workspace-input-text-highlighted "ws-q")
    ;; Act
    (zettel-workspace--input-restore-highlight-draft "ws-q")
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) "sent before"))
    (should (equal (zettel-workspace-test-input--question-history buf) '("sent before")))))

(ert-deftest zettel-workspace-input-a-busy-composer-keeps-its-words-over-the-highlight-draft ()
  "Words typed since the send stay, and the draft is let go, still in history."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (zettel-workspace-input-text-highlighted "ws-q")
    (with-current-buffer buf (insert "next thought"))
    ;; Act
    (let ((outcome (zettel-workspace--input-restore-highlight-draft "ws-q")))
      ;; Assert
      (should (eq outcome 'composer-busy))
      (should (equal (with-current-buffer buf (buffer-string)) "next thought"))
      (should (member "my draft" (zettel-workspace-test-input--question-history buf)))
      (should-not (buffer-local-value 'zettel-workspace--input-highlight-draft buf)))))

(ert-deftest zettel-workspace-input-a-restore-with-nothing-aside-does-nothing ()
  "With no draft set aside the composer and history are untouched."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "typing"))
    ;; Act / Assert
    (should-not (zettel-workspace--input-restore-highlight-draft "ws-q"))
    (should (equal (with-current-buffer buf (buffer-string)) "typing"))))

(ert-deftest zettel-workspace-input-a-restored-highlight-draft-is-recorded ()
  "The restoration is recorded at INFO."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (zettel-workspace-input-text-highlighted "ws-q")
    (let (infos)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos)))
        ;; Act
        (zettel-workspace--input-restore-highlight-draft "ws-q"))
      ;; Assert
      (should (member "elisp.input.highlight-draft ws=ws-q outcome=restored draft-len=8 entry-removed=t" infos)))))

(ert-deftest zettel-workspace-input-a-caller-composed-accept-keeps-the-highlight-draft-aside ()
  "Only a composer send restores the draft: a canned send leaves it aside."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (zettel-workspace-input-text-highlighted "ws-q")
    ;; Act
    (zettel-workspace--input-accepted "ws-q" "/canned" :turn nil)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) ""))
    (should (buffer-local-value 'zettel-workspace--input-highlight-draft buf))))

;;;; ---- A question about a final response ----

(defmacro zettel-workspace-test-input--with-question (&rest body)
  "Run BODY with a real composer `ws-q' and real history, focus recorded.
Inside BODY, `buf' is the composer and `focused' lists each workspace
the composer took the keyboard for."
  (declare (indent 0))
  `(zettel-workspace-test-input--with-composers '("ws-q")
     (let ((buf (cdr (assoc "ws-q" composers)))
           (focused nil))
       (cl-letf (((symbol-function 'zettel-workspace-input-focus-for-reply)
                  (lambda (ws) (push ws focused) nil)))
         ,@body))))

(defun zettel-workspace-test-input--question-history (buf)
  "BUF's history ring, newest first, as plain strings."
  (mapcar #'substring-no-properties (buffer-local-value 'zettel-workspace--input-history buf)))

(ert-deftest zettel-workspace-input-a-question-sets-the-draft-aside-into-history ()
  "An asked question saves the draft to history and clears the composer."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    ;; Act
    (zettel-workspace-input-response-question "ws-q" :asked)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) ""))
    (should (equal (car (zettel-workspace-test-input--question-history buf)) "my draft"))
    (should (zettel-workspace--input-question-standing-p "ws-q"))))

(ert-deftest zettel-workspace-input-a-question-takes-the-keyboard ()
  "An asked question puts the keyboard in the composer."
  (zettel-workspace-test-input--with-question
    ;; Act
    (zettel-workspace-input-response-question "ws-q" :asked)
    ;; Assert
    (should (equal focused '("ws-q")))))

(ert-deftest zettel-workspace-input-withdrawing-the-question-puts-the-draft-back ()
  "A withdrawn question restores the draft it set aside."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (zettel-workspace-input-response-question "ws-q" :asked)
    (with-current-buffer buf (insert "half a question"))
    ;; Act
    (zettel-workspace-input-response-question "ws-q" :withdrawn)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) "my draft"))
    (should (member "half a question" (zettel-workspace-test-input--question-history buf)))
    (should-not (zettel-workspace--input-question-standing-p "ws-q"))))

(ert-deftest zettel-workspace-input-withdrawing-a-question-with-no-draft-leaves-the-composer-empty ()
  "A question asked over an empty composer restores nothing."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (zettel-workspace-input-response-question "ws-q" :asked)
    (with-current-buffer buf (insert "why?"))
    ;; Act
    (zettel-workspace-input-response-question "ws-q" :withdrawn)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) ""))))

(ert-deftest zettel-workspace-input-a-moved-question-keeps-the-composer-and-the-draft ()
  "A question moving to another response edits nothing."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (zettel-workspace-input-response-question "ws-q" :asked)
    (with-current-buffer buf (insert "why?"))
    ;; Act
    (zettel-workspace-input-response-question "ws-q" :moved)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) "why?"))
    (should (equal (buffer-local-value 'zettel-workspace--input-question-draft buf) "my draft"))))

(ert-deftest zettel-workspace-input-a-taken-question-lets-the-draft-go ()
  "A sent question lets the set-aside draft go, untouched in history."
  (zettel-workspace-test-input--with-question
    ;; Arrange
    (with-current-buffer buf (insert "my draft"))
    (zettel-workspace-input-response-question "ws-q" :asked)
    (setq focused nil)
    ;; Act
    (zettel-workspace-input-response-question "ws-q" :taken)
    ;; Assert
    (should-not (buffer-local-value 'zettel-workspace--input-question-draft buf))
    (should-not (zettel-workspace--input-question-standing-p "ws-q"))
    (should (equal (car (zettel-workspace-test-input--question-history buf)) "my draft"))
    (should-not focused)))

(ert-deftest zettel-workspace-input-a-question-with-no-composer-is-recorded ()
  "A workspace with no composer records the change and edits nothing."
  (let (warns)
    (cl-letf (((symbol-function 'zettel-workspace--input-buffer) (lambda (_ws) nil))
              ((symbol-function 'zettel-workspace--emit-warn) (zettel-workspace-test--record-into warns)))
      ;; Act
      (zettel-workspace-input-response-question "ws-none" :asked))
    ;; Assert
    (should (member "elisp.input.response-question-no-composer ws=ws-none change=:asked" warns))))

(ert-deftest zettel-workspace-input-an-unknown-question-change-is-fatal ()
  "A change this composer does not know is a broken decoder."
  (let (fatals)
    (cl-letf (((symbol-function 'zettel-workspace--emit-fatal)
               (lambda (ws fmt &rest args) (push (zettel-workspace-log-site-render fmt args) fatals)
                 (error "fatal %s" ws))))
      ;; Act / Assert
      (should-error (zettel-workspace-input-response-question "ws-q" :sideways))
      (should (equal fatals '("elisp.input.response-question-unknown-change ws=ws-q change=:sideways"))))))

(defconst zettel-workspace-test-input--question-sent-answer
  '(:response (:arm :success
               :value (:arm :question-sent :value (:row (:value "row-1") :recipient "main (doom)")))))

(ert-deftest zettel-workspace-input-a-sent-question-is-accepted-and-said ()
  "A `question_sent' answer clears the composer and names the recipient."
  (zettel-workspace-test-input--with
    ;; Arrange
    (setq zettel-workspace-test-input--answer zettel-workspace-test-input--question-sent-answer)
    (zettel-workspace-test-input--type "why?")
    ;; Act
    (zettel-workspace--send :user-sent)
    ;; Assert
    (should (equal (zettel-workspace-test-input--composer-text) ""))
    (should (member "[zettel] Asked main (doom)…" zettel-workspace-test-input--messages))))

;;;; ---- zettel-workspace--input-string-parts --------------------------------------

(defun zettel-workspace-test-input--marked (path)
  "Return the one image-marker character for the PNG at PATH."
  (propertize "￼" zettel-workspace--input-image-marker-property
              (list :path path :media-type "image/png")))

(ert-deftest zettel-workspace-input-string-parts-reads-words-alone ()
  "Text with no marker is one part, its words without properties."
  (should (equal (zettel-workspace--input-string-parts (propertize "fix it" 'face 'bold))
                 '("fix it"))))

(ert-deftest zettel-workspace-input-string-parts-reads-an-empty-text-as-nothing ()
  "An empty text has no parts."
  (should (equal (zettel-workspace--input-string-parts "") nil)))

(ert-deftest zettel-workspace-input-string-parts-reads-images-in-place ()
  "Each marker is its image, in its place among the words."
  (should (equal (zettel-workspace--input-string-parts
                  (concat "look " (zettel-workspace-test-input--marked "/a.png") " and"))
                 '("look " (:path "/a.png" :media-type "image/png") " and"))))

(ert-deftest zettel-workspace-input-string-parts-reads-two-like-markers-as-two-images ()
  "Two adjacent markers carrying the same plist are two images."
  (let ((marker (zettel-workspace-test-input--marked "/a.png")))
    (should (equal (zettel-workspace--input-string-parts (concat marker marker))
                   '((:path "/a.png" :media-type "image/png")
                     (:path "/a.png" :media-type "image/png"))))))

(ert-deftest zettel-workspace-input-parts-reads-the-composer-through-string-parts ()
  "The composer's reader is the string reader over the buffer's text."
  (with-temp-buffer
    (insert "look " (zettel-workspace-test-input--marked "/a.png"))
    (let ((read-text nil))
      (cl-letf* ((string-parts (symbol-function 'zettel-workspace--input-string-parts))
                 ((symbol-function 'zettel-workspace--input-string-parts)
                  (lambda (text) (setq read-text text) (funcall string-parts text))))
        (should (equal (zettel-workspace--input-parts)
                       '("look " (:path "/a.png" :media-type "image/png"))))
        (should (equal-including-properties read-text (buffer-string)))))))

;;;; ---- `M-s-RET': update the response the entries answer ---------------

(ert-deftest zettel-workspace-test-input-update-response-asks-for-the-update-delivery ()
  "`zettel-workspace-send-update-response' submits the composer as a user send
asking
for the `:update-response' delivery."
  (zettel-workspace-test-input--with
    (with-current-buffer zettel-workspace-test-input--buffer
      (insert "1.1 - say more")
      ;; Act
      (zettel-workspace-send-update-response)
      ;; Assert
      (let ((request (car zettel-workspace-test-input--submitted)))
        (should (eq (plist-get request :delivery) :update-response))
        (should (eq (plist-get request :origin) :user-sent))))))

(ert-deftest zettel-workspace-test-input-update-response-is-bound-to-meta-super-return ()
  "`M-s-RET' in the composer updates the response."
  (should (eq (lookup-key zettel-workspace-input-mode-map (kbd "M-s-<return>"))
              #'zettel-workspace-send-update-response)))

(ert-deftest zettel-workspace-test-input-update-response-refusal-keeps-the-text ()
  "A refused update restores the composer so the entries can be corrected."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :update-response-refused
                                                    :value (:detail "the prompt has no entry"))))))
    (zettel-workspace-test-input--type "just words")
    (zettel-workspace-send-update-response)
    (should (equal (zettel-workspace-test-input--composer-text) "just words"))))

(ert-deftest zettel-workspace-test-input-update-response-refusal-is-not-queued ()
  "A re-drive would meet the same refusal, so nothing is held."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :update-response-refused
                                                    :value (:detail "no entry"))))))
    (zettel-workspace-test-input--type "just words")
    (zettel-workspace-send-update-response)
    (should-not zettel-workspace-test-input--queued)))

(ert-deftest zettel-workspace-test-input-update-response-refusal-says-the-daemons-reason ()
  "The echo names the daemon's detail, and the refusal is recorded at INFO."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer
          '(:response (:arm :error :value (:reason (:arm :update-response-refused
                                                    :value (:detail "the prompt has no entry"))))))
    (zettel-workspace-test-input--type "just words")
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace-send-update-response)
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--info "elisp.input.refused-update-response"))
      (should-not (zettel-workspace-test-input--rung-has-p
                   zettel-workspace-test-input--error "elisp.input.unknown-error-arm")))
    (should (seq-some (lambda (m) (string-match-p "response not updated (the prompt has no entry)" m))
                      zettel-workspace-test-input--messages))))

(ert-deftest zettel-workspace-test-input-update-response-transport-failure-is-not-held ()
  "An update is about the response as it stands now: it is never written to
the held-prompt ingress, and the person is told it was not sent."
  (zettel-workspace-test-input--with
    (setq zettel-workspace-test-input--answer '(:failure (:kind :transport :message "gone")))
    (zettel-workspace-test-input--type "1.1 - more")
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace-send-update-response)
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--error "elisp.input.update-response-transport-failure")))
    (should-not zettel-workspace-test-input--queued)
    (should (seq-some (lambda (m) (string-match-p "not held" m)) zettel-workspace-test-input--messages))))

;;;; ---- A composer send is never repeatable by evil's `.' ----------------

(ert-deftest zettel-workspace-test-input-declare-aborts-repeat-for-every-send-command ()
  "The declaring helper hands each listed command to evil's abort declaration."
  (let (declared)
    (cl-letf (((symbol-function 'evil-declare-abort-repeat)
               (lambda (cmd) (push cmd declared))))
      (zettel-workspace--input-declare-send-commands-abort-repeat))
    (should (equal (sort (copy-sequence declared) #'string<)
                   (sort (copy-sequence zettel-workspace--input-send-commands) #'string<)))))

(ert-deftest zettel-workspace-test-input-send-records-what-started-it ()
  "The send record names the command, key, keyboard macro and evil repeat state."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace-test-input--capturing-rungs
      (let ((this-command 'zettel-workspace-send)
            (last-input-event ?\r)
            (executing-kbd-macro nil))
        (zettel-workspace--send :user-sent))
      (let ((record (seq-find (lambda (m) (string-prefix-p "elisp.input.send ws=" m))
                              zettel-workspace-test-input--info)))
        (should record)
        (should (string-match-p "this-command=zettel-workspace-send" record))
        (should (string-match-p "last-input-event=RET" record))
        (should (string-match-p "kbd-macro=nil" record))
        (should (string-match-p "evil-recording-repeat=" record))
        (should (string-match-p "evil-repeat-info-len=" record))))))

(ert-deftest zettel-workspace-test-input-send-record-flags-a-keyboard-macro ()
  "A send run by a keyboard macro says so."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace-test-input--capturing-rungs
      (let ((executing-kbd-macro [?x]))
        (zettel-workspace--send :user-sent))
      (should (seq-some (lambda (m) (string-match-p "kbd-macro=t" m))
                        zettel-workspace-test-input--info)))))

(ert-deftest zettel-workspace-test-input-optimistic-clear-is-recorded-at-info-with-held-text ()
  "The clear record sits at info and says whether the composer held text."
  (zettel-workspace-test-input--with
    (zettel-workspace-test-input--type "hello")
    (zettel-workspace-test-input--capturing-rungs
      (zettel-workspace--input-optimistic-clear "ws-one" "hello")
      (should (zettel-workspace-test-input--rung-has-p
               zettel-workspace-test-input--info "elisp.input.optimistic-clear ws="))
      (should (seq-some (lambda (m) (string-match-p "composer-held-text=t" m))
                        zettel-workspace-test-input--info))
      (should-not (zettel-workspace-test-input--rung-has-p
                   zettel-workspace-test-input--debug "elisp.input.optimistic-clear")))))
