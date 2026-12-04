;;; test-prompt-summary.el --- ERT tests for prompt-summary.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   AGENT_REPL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-prompt-summary.el -f ert-run-tests-batch-and-exit
;;
;; THIS FILE IS THE MODULE'S ONE REAL VENDOR EXEC SITE, and the first thing
;; these tests assert is that it REFUSES under
;; `AGENT_REPL_FORBID_VENDOR_CALLS' -- refuses, never fakes.  A fabricated
;; summary would be a fallback: the feature is a real vendor call or it is
;; nothing, and a made-up title displayed as a real one is worse than no
;; title.
;;
;; Because the suite normally runs WITH that variable set, every test that
;; needs the unguarded path clears it explicitly for its own body, and the
;; two process boundaries are stubbed so no subprocess is ever spawned
;; either way.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Fixtures ----

(defvar agent-repl-test-ps--started nil
  "Summary runs, as (DIR CMD INPUT).")

(defvar agent-repl-test-ps--state nil
  "Workspace plist writes the stubbed `--ws-put' recorded.")

(defmacro agent-repl-test-ps--with (&rest body)
  "Run BODY with the summary run and the workspace store stubbed."
  (declare (indent 0))
  `(let ((agent-repl-test-ps--started nil)
         (agent-repl-test-ps--state nil)
         (agent-repl--prompt-summary-forbid-warned nil))
     (cl-letf (((symbol-function 'agent-repl--prompt-summary-run)
                (lambda (dir cmd input _callback)
                  (push (list dir cmd input) agent-repl-test-ps--started)
                  'fake-process))
               ((symbol-function 'agent-repl--ws-put)
                (lambda (_ws key value) (push (cons key value) agent-repl-test-ps--state)))
               ((symbol-function 'agent-repl--ws-get) (lambda (_ws _key) nil))
               ((symbol-function 'agent-repl--state-save) (lambda (_ws) nil))
               ((symbol-function 'agent-repl--prompt-summary-redisplay) (lambda (_ws) nil))
               ((symbol-function 'agent-repl--prompt-summary-collect-context)
                (lambda (_ws) nil)))
       ,@body)))

(defmacro agent-repl-test-ps--unguarded (&rest body)
  "Run BODY with the vendor-call guard explicitly CLEARED for this process."
  (declare (indent 0))
  `(let ((process-environment
          (cons (concat agent-repl--prompt-summary-forbid-env "=")
                process-environment)))
     ;; `setenv' to nil removes the variable outright, which is what an
     ;; ordinary interactive session looks like.
     (setenv agent-repl--prompt-summary-forbid-env nil)
     ,@body))

;;;; ---- The vendor-call guard ----

(ert-deftest agent-repl-ps-refuses-under-the-forbid-variable ()
  "The one real vendor exec site refuses when vendor calls are forbidden."
  (agent-repl-test-ps--with
    (setenv agent-repl--prompt-summary-forbid-env "1")
    (should (agent-repl--prompt-summary-forbidden-p "ws-one"))))

(ert-deftest agent-repl-ps-kickoff-spawns-nothing-when-forbidden ()
  "A forbidden process spawns no summary: refusal, not a faked answer."
  (agent-repl-test-ps--with
    (setenv agent-repl--prompt-summary-forbid-env "1")
    (agent-repl--kickoff-prompt-summary "ws-one" "a reasonably long prompt to summarize")
    (should-not agent-repl-test-ps--started)))

(ert-deftest agent-repl-ps-forbidden-writes-no-pending-placeholder ()
  "A refusal leaves no pending state behind to display forever."
  (agent-repl-test-ps--with
    (setenv agent-repl--prompt-summary-forbid-env "1")
    (agent-repl--kickoff-prompt-summary "ws-one" "a reasonably long prompt to summarize")
    (should-not (assq :last-prompt-summary-pending agent-repl-test-ps--state))))

(defvar agent-repl-test-ps--info nil
  "Lines the stubbed info rung recorded, newest first.")

(defvar agent-repl-test-ps--warn nil
  "Lines the stubbed warn rung recorded, newest first.")

(defmacro agent-repl-test-ps--capturing-rungs (&rest body)
  "Run BODY with the info and warn rungs captured instead of logged."
  (declare (indent 0))
  `(let ((agent-repl-test-ps--info nil)
         (agent-repl-test-ps--warn nil))
     (cl-letf (((symbol-function 'agent-repl--emit-info)
                (agent-repl-test--record-into agent-repl-test-ps--info))
               ((symbol-function 'agent-repl--emit-warn)
                (agent-repl-test--record-into agent-repl-test-ps--warn)))
       ,@body)))

(ert-deftest agent-repl-ps-refusal-is-recorded-at-info ()
  "The configured refusal is a record at INFO, naming the environment variable."
  (agent-repl-test-ps--with
    (agent-repl-test-ps--capturing-rungs
      (setenv agent-repl--prompt-summary-forbid-env "1")
      (should (agent-repl--prompt-summary-forbidden-p "ws-one"))
      (should (equal (list (format "elisp.prompt-summary.vendor-calls-forbidden env=%s -- prompt summaries are disabled for this process"
                                   agent-repl--prompt-summary-forbid-env))
                     agent-repl-test-ps--info)))))

(ert-deftest agent-repl-ps-refusal-uses-no-warn-rung ()
  "The expected configuration never reaches the warn rung."
  (agent-repl-test-ps--with
    (agent-repl-test-ps--capturing-rungs
      (setenv agent-repl--prompt-summary-forbid-env "1")
      (should (agent-repl--prompt-summary-forbidden-p "ws-one"))
      (should-not agent-repl-test-ps--warn))))

(ert-deftest agent-repl-ps-refusal-is-recorded-once ()
  "The refusal is a standing configuration fact, so it is recorded once."
  (agent-repl-test-ps--with
    (agent-repl-test-ps--capturing-rungs
      (setenv agent-repl--prompt-summary-forbid-env "1")
      (should (agent-repl--prompt-summary-forbidden-p "ws-one"))
      ;; Still forbidden on the second ask, and still only recorded once.
      (should (agent-repl--prompt-summary-forbidden-p "ws-one"))
      (should (= 1 (length agent-repl-test-ps--info))))))

(ert-deftest agent-repl-ps-not-forbidden-without-the-variable ()
  "With the variable unset the guard permits the call."
  (agent-repl-test-ps--with
    (agent-repl-test-ps--unguarded
      (should-not (agent-repl--prompt-summary-forbidden-p "ws-one")))))

;;;; ---- The headless command ----

(ert-deftest agent-repl-ps-command-uses-headless-print-mode ()
  "The summary runs headless: one prompt on stdin, one answer on stdout."
  (should (member "-p" (agent-repl--prompt-summary-command))))

(ert-deftest agent-repl-ps-command-names-the-configured-program ()
  "The program is the configured executable, not a hard-coded name."
  (let ((agent-repl-prompt-summary-program "some-vendor-cli"))
    (should (equal (car (agent-repl--prompt-summary-command)) "some-vendor-cli"))))

(ert-deftest agent-repl-ps-command-passes-the-configured-model ()
  "The summary model is passed through as `--model'."
  (let ((agent-repl-prompt-summary-model "haiku"))
    (let ((cmd (agent-repl--prompt-summary-command)))
      (should (equal (nth (1+ (cl-position "--model" cmd :test #'equal)) cmd) "haiku")))))

;;;; ---- The spawn path, with the guard cleared ----

(ert-deftest agent-repl-ps-kickoff-spawns-when-permitted ()
  "With vendor calls permitted a long enough prompt spawns the summary."
  (agent-repl-test-ps--with
    (agent-repl-test-ps--unguarded
      (agent-repl--kickoff-prompt-summary "ws-one" "a reasonably long prompt to summarize")
      (should (equal (length agent-repl-test-ps--started) 1)))))

(ert-deftest agent-repl-ps-kickoff-marks-pending-when-permitted ()
  "A spawned summary shows a pending placeholder until it resolves."
  (agent-repl-test-ps--with
    (agent-repl-test-ps--unguarded
      (agent-repl--kickoff-prompt-summary "ws-one" "a reasonably long prompt to summarize")
      (should (eq (cdr (assq :last-prompt-summary-pending agent-repl-test-ps--state)) t)))))

(ert-deftest agent-repl-ps-kickoff-skipped-when-disabled ()
  "The feature's own switch is honored before anything else."
  (agent-repl-test-ps--with
    (agent-repl-test-ps--unguarded
      (let ((agent-repl-prompt-summary-enabled nil))
        (agent-repl--kickoff-prompt-summary "ws-one" "a reasonably long prompt")
        (should-not agent-repl-test-ps--started)))))

(ert-deftest agent-repl-ps-kickoff-skipped-without-a-workspace ()
  "There is nowhere to write a summary without a workspace to write it to."
  (agent-repl-test-ps--with
    (agent-repl-test-ps--unguarded
      (agent-repl--kickoff-prompt-summary nil "a reasonably long prompt")
      (should-not agent-repl-test-ps--started))))

(ert-deftest agent-repl-ps-kickoff-skipped-for-trivial-input ()
  "A trivial prompt has no title worth a vendor call."
  (agent-repl-test-ps--with
    (agent-repl-test-ps--unguarded
      (agent-repl--kickoff-prompt-summary "ws-one" "/clear")
      (should-not agent-repl-test-ps--started))))

(ert-deftest agent-repl-ps-kickoff-skipped-for-a-non-string-prompt ()
  "A non-string prompt is a caller defect, refused rather than formatted."
  (agent-repl-test-ps--with
    (agent-repl-test-ps--unguarded
      (agent-repl--kickoff-prompt-summary "ws-one" 42)
      (should-not agent-repl-test-ps--started))))

(ert-deftest agent-repl-ps-spawn-runs-from-an-empty-private-directory ()
  "The summary runs from a directory of its own, never the shared temp root.
Its startup index walks the working directory, and the temp root's walk
cost up to seven cores per summary."
  (let* ((temporary-file-directory (file-name-as-directory (make-temp-file "ps-tmp" t)))
         (seen-dir nil))
    (unwind-protect
        (agent-repl-test-ps--with
          (agent-repl-test-ps--unguarded
            (cl-letf (((symbol-function 'agent-repl--prompt-summary-run)
                       (lambda (dir _cmd _input _callback)
                         (setq seen-dir (file-name-as-directory dir))
                         'fake-process)))
              (agent-repl--prompt-summary-spawn "ws-one" "a reasonably long prompt to summarize"))))
      (delete-directory temporary-file-directory t))
    (should (equal seen-dir (file-name-as-directory
                             (expand-file-name "agent-repl-prompt-summary" temporary-file-directory))))
    (should-not (equal seen-dir temporary-file-directory))))

(ert-deftest agent-repl-ps-directory-is-created-when-missing ()
  "The private directory is made on demand, so a fresh temp root works."
  (let ((temporary-file-directory (file-name-as-directory (make-temp-file "ps-tmp" t))))
    (unwind-protect
        (let ((dir (agent-repl--prompt-summary-directory)))
          (should (file-directory-p dir))
          (should (equal (directory-files dir nil directory-files-no-dot-files-regexp) nil)))
      (delete-directory temporary-file-directory t))))

(ert-deftest agent-repl-ps-spawn-fails-loudly-when-its-directory-cannot-be-made ()
  "A private directory that cannot be made spawns nothing and says so."
  (let ((warned nil))
    (agent-repl-test-ps--with
      (agent-repl-test-ps--unguarded
        (cl-letf (((symbol-function 'make-directory)
                   (lambda (&rest _) (error "Permission denied")))
                  ((symbol-function 'agent-repl--emit-warn)
                   (agent-repl-test--record-into warned)))
          (should-not (agent-repl--prompt-summary-spawn "ws-one" "a reasonably long prompt to summarize"))
          (should-not agent-repl-test-ps--started))))
    (should (cl-some (lambda (w) (string-match-p "prompt-summary: spawn failed.*Permission denied" w)) warned))))

;;;; ---- The boundaries are registered ----

(ert-deftest agent-repl-ps-run-is-a-registered-boundary ()
  "The summary run is a registered external boundary, so tests cannot reach a shell."
  (should (memq 'agent-repl--prompt-summary-run
                agent-repl--external-boundary-functions)))

(ert-deftest agent-repl-ps-run-goes-through-async-command ()
  "The summary shares the one async runner, its input fed as the program's stdin."
  ;; Arrange: the real run, captured before the harness guarded it.
  (let ((real (cdr (assq 'agent-repl--prompt-summary-run
                         agent-repl-test--external-original-functions)))
        (ran nil))
    (cl-letf (((symbol-function 'agent-repl--async-command)
               (lambda (&rest args) (setq ran args) 'fake-process)))
      ;; Act
      (should (eq (funcall real "/tmp/ps" '("claude" "-p") "the prompt" #'ignore)
                  'fake-process)))
    ;; Assert
    (should (equal ran '("prompt-summary" "/tmp/ps" ("claude" "-p") ignore "the prompt")))))

(ert-deftest agent-repl-ps-spawn-feeds-the-built-input ()
  "The run is fed the prompt and its context as built for it."
  (agent-repl-test-ps--with
    (agent-repl-test-ps--unguarded
      (cl-letf (((symbol-function 'agent-repl--prompt-summary-build-input)
                 (lambda (raw _context) (concat "INPUT:" raw))))
        (agent-repl--prompt-summary-spawn "ws-one" "a reasonably long prompt to summarize"))
      (should (equal (nth 2 (car agent-repl-test-ps--started))
                     "INPUT:a reasonably long prompt to summarize")))))

;;;; ---- Truncation and cleaning ----

(ert-deftest agent-repl-ps-truncate-keeps-a-single-line-summary ()
  "A single-line summary is returned unchanged."
  (should (equal (agent-repl--prompt-summary-truncate "short title") "short title")))

(ert-deftest agent-repl-ps-truncate-collapses-newlines ()
  "A multi-line summary collapses to one line: the mode line has one."
  (should (equal (agent-repl--prompt-summary-truncate "two\n  lines") "two lines")))

(ert-deftest agent-repl-ps-truncate-answers-empty-for-whitespace ()
  "An all-whitespace summary is no summary, and answers the empty string."
  (should (equal (agent-repl--prompt-summary-truncate "   \n ") "")))

(ert-deftest agent-repl-ps-skip-p-rejects-a-bare-digit ()
  "A bare numeral is an answer to a prompt, with no title to summarize."
  (should (agent-repl--prompt-summary-skip-p "2")))

(ert-deftest agent-repl-ps-skip-p-rejects-a-bare-yes ()
  "A one-character confirmation must not blow away the previous summary."
  (should (agent-repl--prompt-summary-skip-p "y")))

(ert-deftest agent-repl-ps-skip-p-rejects-an-argumentless-slash-command ()
  "A lone slash command carries no content to summarize."
  (should (agent-repl--prompt-summary-skip-p "/clear")))

(ert-deftest agent-repl-ps-skip-p-rejects-empty-input ()
  "Nothing typed is nothing to summarize."
  (should (agent-repl--prompt-summary-skip-p "   ")))

(ert-deftest agent-repl-ps-skip-p-accepts-a-real-prompt ()
  "A real prompt is worth summarizing."
  (should-not (agent-repl--prompt-summary-skip-p
               "please refactor the roster reconciliation to walk children")))

;;;; ---- Tests: attach-all manual recovery command ----
;;
;; `agent-repl-prompt-summary-attach-all' is deliberately not run at load (see
;; the note at the end of prompt-summary.el); it survives as the interactive
;; recovery command, so it has no elisp caller.  These pin it.

(ert-deftest agent-repl-ps-attach-all-attaches-to-a-live-vterm-buffer ()
  "A workspace with a live vterm buffer gets the segment attached."
  (agent-repl-test--with-clean-state
    (let ((attached nil))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws1")))
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (_ws _key) (current-buffer)))
                ((symbol-function 'agent-repl--prompt-summary-attach-to-mode-line)
                 (lambda (buf) (setq attached buf))))
        (agent-repl-prompt-summary-attach-all)
        (should (eq attached (current-buffer)))))))

(ert-deftest agent-repl-ps-attach-all-skips-a-workspace-without-a-vterm-buffer ()
  "No live vterm buffer means nothing is attached for that workspace."
  (agent-repl-test--with-clean-state
    (let ((attached nil))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws1")))
                ((symbol-function 'agent-repl--ws-get) (lambda (_ws _key) nil))
                ((symbol-function 'agent-repl--prompt-summary-attach-to-mode-line)
                 (lambda (buf) (setq attached buf))))
        (agent-repl-prompt-summary-attach-all)
        (should-not attached)))))

;;;; ---- The run's completion callback ----

(ert-deftest agent-repl-ps-callback-applies-a-clean-summary ()
  "A run that succeeded with output applies its cleaned summary."
  (agent-repl-test-ps--with
    (let ((applied nil))
      (cl-letf (((symbol-function 'agent-repl--prompt-summary-apply)
                 (lambda (ws raw summary) (setq applied (list ws raw summary)))))
        (funcall (agent-repl--prompt-summary-make-callback "ws" "raw") t
                 "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"  a summary  \\n\"}\n")
        (should (equal applied '("ws" "raw" "a summary.")))))))

;;;; ---- The run's event stream and its spend ----

(defconst agent-repl-test-ps--call-line
  "{\"type\":\"assistant\",\"message\":{\"id\":\"m1\",\"model\":\"claude-haiku-5-5\",\"usage\":{\"input_tokens\":3,\"output_tokens\":%d,\"cache_read_input_tokens\":0,\"cache_creation_input_tokens\":2000,\"cache_creation\":{\"ephemeral_1h_input_tokens\":500}}}}"
  "One stream line of call m1, its output count a format argument.")

(ert-deftest agent-repl-ps-read-stream-answers-the-result-and-each-call-once ()
  "A call restated as it streamed is one call, at its last restatement."
  (let ((stream (agent-repl--prompt-summary-read-stream
                 (concat (format agent-repl-test-ps--call-line 4) "\n"
                         (format agent-repl-test-ps--call-line 9) "\n"
                         "{\"type\":\"result\",\"result\":\"done\"}\n"))))
    (should (equal (plist-get stream :result) "done"))
    (should-not (plist-get stream :failure))
    (should (= (plist-get stream :lines) 3))
    (should (equal (plist-get stream :calls)
                   '((:model "claude-haiku-5-5"
                      :tokens (:uncached-input 3 :cache-read 0 :cache-write-5m 1500 :cache-write-1h 500 :output 9)))))))

(ert-deftest agent-repl-ps-read-stream-skips-plain-text-and-the-clis-own-messages ()
  "A plain-text complaint is no stream line, and a <synthetic> message no call."
  (let ((stream (agent-repl--prompt-summary-read-stream
                 (concat "auth failed\n"
                         "{\"type\":\"assistant\",\"message\":{\"id\":\"m2\",\"model\":\"<synthetic>\",\"usage\":{\"input_tokens\":0,\"output_tokens\":0}}}\n"))))
    (should-not (plist-get stream :result))
    (should-not (plist-get stream :calls))
    (should (= (plist-get stream :lines) 1))))

(defconst agent-repl-test-ps--api-error-stream
  (concat "{\"type\":\"system\",\"subtype\":\"hook_started\"}\n"
          "{\"type\":\"system\",\"subtype\":\"init\",\"model\":\"claude-haiku-5-5\"}\n"
          "{\"type\":\"assistant\",\"message\":{\"id\":\"m3\",\"model\":\"<synthetic>\",\"content\":[{\"type\":\"text\",\"text\":\"API Error: 529 Overloaded\"}],\"usage\":{\"input_tokens\":0,\"output_tokens\":0}},\"error\":\"overloaded\"}\n"
          "{\"type\":\"result\",\"subtype\":\"error_during_execution\",\"is_error\":true,\"api_error_status\":529,\"result\":\"API Error: 529 Overloaded\",\"terminal_reason\":\"api_error\"}\n")
  "The stream of a run the vendor failed: hook and init events, the CLI's
<synthetic> message stating the API error, and the error envelope.")

(ert-deftest agent-repl-ps-read-stream-reads-the-vendors-api-error ()
  "A run ended on an api_error states the vendor's failure, and no call."
  (let ((stream (agent-repl--prompt-summary-read-stream agent-repl-test-ps--api-error-stream)))
    (should (equal (plist-get stream :failure)
                   '(:terminal-reason "api_error" :subtype "error_during_execution" :status 529
                     :error "overloaded" :message "API Error: 529 Overloaded")))
    (should-not (plist-get stream :calls))
    (should (= (plist-get stream :lines) 4))))

(ert-deftest agent-repl-ps-read-stream-reads-an-error-envelope-alone ()
  "An envelope saying is_error is a failure, its result text the message."
  (let ((stream (agent-repl--prompt-summary-read-stream
                 "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":true,\"result\":\"Credit balance is too low\"}\n")))
    (should (equal (plist-get stream :failure)
                   '(:terminal-reason nil :subtype "success" :status nil
                     :error nil :message "Credit balance is too low")))))

(ert-deftest agent-repl-ps-read-stream-reads-a-terminal-reason-other-than-completed ()
  "An envelope ending on any terminal_reason but completed is a failure."
  (let ((stream (agent-repl--prompt-summary-read-stream
                 "{\"type\":\"result\",\"is_error\":false,\"result\":\"\",\"terminal_reason\":\"max_turns\"}\n")))
    (should (equal (plist-get (plist-get stream :failure) :terminal-reason) "max_turns"))
    (should-not (plist-get (plist-get stream :failure) :message))))

(ert-deftest agent-repl-ps-read-stream-reads-a-completed-envelope-as-no-failure ()
  "An envelope ending completed, not is_error, is no failure."
  (let ((stream (agent-repl--prompt-summary-read-stream
                 "{\"type\":\"result\",\"is_error\":false,\"result\":\"a summary\",\"terminal_reason\":\"completed\"}\n")))
    (should-not (plist-get stream :failure))))

(ert-deftest agent-repl-ps-read-stream-reads-a-synthetic-message-with-no-envelope-as-a-failure ()
  "A run that ends on the CLI's <synthetic> message, with no envelope, failed."
  (let ((stream (agent-repl--prompt-summary-read-stream
                 "{\"type\":\"assistant\",\"message\":{\"model\":\"<synthetic>\",\"content\":[{\"type\":\"text\",\"text\":\"API Error: 500\"}]},\"error\":\"server_error\"}\n")))
    (should (equal (plist-get stream :failure)
                   '(:terminal-reason nil :subtype nil :status nil
                     :error "server_error" :message "API Error: 500")))))

(ert-deftest agent-repl-ps-read-stream-caps-a-long-failure-message ()
  "A failure message past the cap is cut to the cap."
  (let* ((long (make-string 2000 ?x))
         (stream (agent-repl--prompt-summary-read-stream
                  (format "{\"type\":\"result\",\"is_error\":true,\"result\":\"%s\"}\n" long)))
         (message (plist-get (plist-get stream :failure) :message)))
    (should (= (length message) agent-repl--prompt-summary-failure-message-cap))
    (should (string-suffix-p "…" message))))

(ert-deftest agent-repl-ps-a-run-reports-its-calls-for-its-workspace ()
  "The callback reports the run's calls under the prompt-summary cause."
  (agent-repl-test-ps--with
    (let ((sent nil))
      (cl-letf (((symbol-function 'agent-repl--prompt-summary-apply) #'ignore)
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (_ws key) (when (eq key :ref) '(:id "w1" :dir "/w"))))
                ((symbol-function 'agent-repl-link-newest) (lambda () 'conn))
                ((symbol-function 'agent-repl-rpc-report-vendor-spend)
                 (lambda (conn request &rest _keys) (setq sent (list conn request)))))
        (funcall (agent-repl--prompt-summary-make-callback "ws" "raw") t
                 (concat (format agent-repl-test-ps--call-line 4) "\n{\"type\":\"result\",\"result\":\"a summary\"}\n"))
        (should (eq (car sent) 'conn))
        (should (equal (plist-get (cadr sent) :workspace) '(:id "w1" :dir "/w")))
        (should (equal (plist-get (cadr sent) :cause) "VENDOR_CALL_CAUSE_PROMPT_SUMMARY"))
        (should (= (length (plist-get (cadr sent) :calls)) 1))
        (should (stringp (plist-get (cadr sent) :config-dir)))))))

(ert-deftest agent-repl-ps-a-call-with-no-ref-is-recorded-unreported ()
  "A workspace the daemon never named sends nothing and says so at INFO."
  (let ((infos nil) (sent nil))
    (cl-letf (((symbol-function 'agent-repl--ws-get) (lambda (&rest _) nil))
              ((symbol-function 'agent-repl-link-newest) (lambda () 'conn))
              ((symbol-function 'agent-repl-rpc-report-vendor-spend) (lambda (&rest _) (setq sent t)))
              ((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos)))
      (agent-repl--prompt-summary-report-spend "ws" '((:model "m" :tokens nil)))
      (should-not sent)
      (should (string-match-p "reason=no-ref" (car infos))))))

(ert-deftest agent-repl-ps-a-refused-spend-report-is-recorded-at-error ()
  "A report the daemon refused is a defect, recorded at ERROR with its detail."
  (let ((errors nil))
    (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
      (agent-repl--prompt-summary-spend-answered
       "ws" '((:model "m")) '(:arm :error :value (:arm :invalid :value (:detail "names no model"))))
      (should (equal (car errors) "elisp.prompt-summary.spend-refused calls=1 detail=\"names no model\"")))))

(ert-deftest agent-repl-ps-the-command-reads-the-event-stream ()
  "The summary run asks the CLI for its event stream."
  (let ((cmd (agent-repl--prompt-summary-command)))
    (should (member "stream-json" cmd))
    (should (member "--verbose" cmd))))

(ert-deftest agent-repl-ps-callback-rejects-a-failed-run-and-clears-pending ()
  "A failed run applies nothing, warns with what it said, and clears pending."
  (agent-repl-test-ps--with
    (let ((applied nil) (warned nil))
      (cl-letf (((symbol-function 'agent-repl--prompt-summary-apply)
                 (lambda (&rest _) (setq applied t)))
                ((symbol-function 'agent-repl--ws-get) (lambda (_ws _key) "raw"))
                ((symbol-function 'agent-repl--emit-warn)
                 (lambda (ws site &rest values)
                   (push (cons ws (cons (agent-repl-log-site-render site values) values)) warned))))
        (funcall (agent-repl--prompt-summary-make-callback "ws" "raw") nil "auth failed\n")
        (should-not applied)
        (should (equal (car warned)
                       '("ws" "prompt-summary: run rejected result; clearing pending ok=nil output=\"auth failed\" current-raw-len=3"
                         nil "auth failed" 3)))
        (should (member '(:last-prompt-summary-pending) agent-repl-test-ps--state))))))

(ert-deftest agent-repl-ps-callback-logs-a-run-the-network-failed-without-warning ()
  "A failed run while the workspace stands in its network fault logs, never warns."
  (agent-repl-test-ps--with
    (let ((warned nil) (logged nil))
      (cl-letf (((symbol-function 'agent-repl--ws-get) (lambda (_ws _key) "raw"))
                ((symbol-function 'agent-repl--ws-known-p) (lambda (_ws) t))
                ((symbol-function 'agent-repl--ws-render-status) (lambda (_ws) :network-fault))
                ((symbol-function 'agent-repl--emit-warn)
                 (lambda (ws site &rest values)
                   (push (cons ws (cons (agent-repl-log-site-render site values) values)) warned)))
                ((symbol-function 'agent-repl--emit-log)
                 (lambda (ws site &rest values)
                   (push (cons ws (cons (agent-repl-log-site-render site values) values)) logged))))
        (funcall (agent-repl--prompt-summary-make-callback "ws" "raw") nil "getaddrinfo ENOTFOUND api.anthropic.com\n")
        (should-not warned)
        (should (member '("ws" "prompt-summary: run rejected result while the network fault stands; clearing pending cause=network-fault ok=nil output=\"getaddrinfo ENOTFOUND api.anthropic.com\" current-raw-len=3"
                          nil "getaddrinfo ENOTFOUND api.anthropic.com" 3)
                        logged))
        (should (member '(:last-prompt-summary-pending) agent-repl-test-ps--state))))))

(defmacro agent-repl-test-ps--rejecting (faulted &rest body)
  "Run BODY with the rejection's log sites recorded into `warned' and `logged'.
FAULTED is whether the workspace stands in its network fault."
  (declare (indent 1))
  `(agent-repl-test-ps--with
     (let ((warned nil) (logged nil) (applied nil))
       (cl-letf (((symbol-function 'agent-repl--prompt-summary-apply)
                  (lambda (&rest _) (setq applied t)))
                 ((symbol-function 'agent-repl--ws-get) (lambda (_ws _key) "raw"))
                 ((symbol-function 'agent-repl--ws-known-p) (lambda (_ws) t))
                 ((symbol-function 'agent-repl--ws-render-status)
                  (lambda (_ws) (and ,faulted :network-fault)))
                 ((symbol-function 'agent-repl--emit-warn)
                  (lambda (ws site &rest values)
                    (push (cons ws (cons (agent-repl-log-site-render site values) values)) warned)))
                 ((symbol-function 'agent-repl--emit-log)
                  (lambda (ws site &rest values)
                    (push (cons ws (cons (agent-repl-log-site-render site values) values)) logged))))
         ,@body))))

(ert-deftest agent-repl-ps-callback-warns-the-vendors-failure-not-the-stream ()
  "A run the vendor failed warns once naming the failure, never the stream."
  (agent-repl-test-ps--rejecting nil
    (funcall (agent-repl--prompt-summary-make-callback "ws" "raw") nil agent-repl-test-ps--api-error-stream)
    (should-not applied)
    (should (equal warned
                   '(("ws" "prompt-summary: run rejected the vendor's failure; clearing pending ok=nil terminal-reason=api_error subtype=error_during_execution status=529 error=overloaded message=\"API Error: 529 Overloaded\" current-raw-len=3"
                      nil "api_error" "error_during_execution" 529 "overloaded" "API Error: 529 Overloaded" 3))))
    (should (member '(:last-prompt-summary-pending) agent-repl-test-ps--state))))

(ert-deftest agent-repl-ps-callback-rejects-a-failed-run-that-exited-cleanly ()
  "A failed run's result text is the vendor's error, never a summary."
  (agent-repl-test-ps--rejecting nil
    (funcall (agent-repl--prompt-summary-make-callback "ws" "raw") t agent-repl-test-ps--api-error-stream)
    (should-not applied)
    (should (string-match-p "rejected the vendor's failure; clearing pending ok=t terminal-reason=api_error" (cadr (car warned))))))

(ert-deftest agent-repl-ps-callback-logs-the-vendors-failure-while-the-network-fault-stands ()
  "A vendor failure while the workspace stands in its network fault logs, never warns."
  (agent-repl-test-ps--rejecting t
    (funcall (agent-repl--prompt-summary-make-callback "ws" "raw") nil agent-repl-test-ps--api-error-stream)
    (should-not warned)
    (should (member '("ws" "prompt-summary: run rejected the vendor's failure while the network fault stands; clearing pending cause=network-fault ok=nil terminal-reason=api_error subtype=error_during_execution status=529 error=overloaded message=\"API Error: 529 Overloaded\" current-raw-len=3"
                      nil "api_error" "error_during_execution" 529 "overloaded" "API Error: 529 Overloaded" 3)
                    logged))))

(ert-deftest agent-repl-ps-callback-warns-a-stream-with-no-answer-by-its-size ()
  "A stream that neither answered nor failed warns its size, never its text."
  (agent-repl-test-ps--rejecting nil
    (let ((output "{\"type\":\"system\",\"subtype\":\"init\"}\n"))
      (funcall (agent-repl--prompt-summary-make-callback "ws" "raw") t output)
      (should-not applied)
      (should (equal warned
                     `(("ws" ,(format "prompt-summary: run rejected a stream with no answer; clearing pending ok=t stream-lines=1 stdout-len=%d current-raw-len=3" (length output))
                        t 1 ,(length output) 3)))))))

(ert-deftest agent-repl-ps-callback-logs-a-stream-with-no-answer-while-the-network-fault-stands ()
  "A stream with no answer while the network fault stands logs, never warns."
  (agent-repl-test-ps--rejecting t
    (funcall (agent-repl--prompt-summary-make-callback "ws" "raw") nil "{\"type\":\"system\",\"subtype\":\"init\"}\n")
    (should-not warned)
    (should (cl-some (lambda (entry)
                       (string-match-p "rejected a stream with no answer while the network fault stands; clearing pending cause=network-fault ok=nil stream-lines=1"
                                       (cadr entry)))
                     logged))))

(ert-deftest agent-repl-ps-network-faulted-p-reads-the-roster-arm ()
  "A workspace is network-faulted exactly when its roster arm says so."
  (dolist (case '((:network-fault . t) (:done . nil) (nil . nil)))
    (cl-letf (((symbol-function 'agent-repl--ws-known-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl--ws-render-status) (lambda (_ws) (car case))))
      (should (eq (and (agent-repl--prompt-summary-network-faulted-p "ws") t) (cdr case))))))

(ert-deftest agent-repl-ps-network-faulted-p-is-nil-for-an-unknown-workspace ()
  "A workspace this Emacs no longer knows is not network-faulted."
  (cl-letf (((symbol-function 'agent-repl--ws-known-p) (lambda (_ws) nil))
            ((symbol-function 'agent-repl--ws-render-status)
             (lambda (_ws) (error "the status of an unknown workspace is never read"))))
    (should-not (agent-repl--prompt-summary-network-faulted-p "gone"))))

(ert-deftest agent-repl-ps-callback-rejects-an-empty-summary ()
  "A run that succeeded with nothing to say applies nothing."
  (agent-repl-test-ps--with
    (let ((applied nil))
      (cl-letf (((symbol-function 'agent-repl--prompt-summary-apply)
                 (lambda (&rest _) (setq applied t)))
                ((symbol-function 'agent-repl--emit-warn) #'ignore))
        (funcall (agent-repl--prompt-summary-make-callback "ws" "raw") t "  \n")
        (should-not applied)))))

(ert-deftest agent-repl-ps-callback-leaves-a-newer-prompts-pending-alone ()
  "A failed run for a superseded prompt neither warns nor clears pending."
  (agent-repl-test-ps--with
    (let ((warned nil))
      (cl-letf (((symbol-function 'agent-repl--ws-get) (lambda (_ws _key) "newer"))
                ((symbol-function 'agent-repl--emit-warn)
                 (lambda (&rest args) (push args warned))))
        (funcall (agent-repl--prompt-summary-make-callback "ws" "raw") nil "")
        (should-not warned)
        (should-not agent-repl-test-ps--state)))))

(provide 'test-prompt-summary)

;;; test-prompt-summary.el ends here
