;;; test-prompt-summary.el --- ERT tests for prompt-summary.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-prompt-summary.el -f ert-run-tests-batch-and-exit
;;
;; THIS FILE IS THE MODULE'S ONE REAL VENDOR EXEC SITE, and the first thing
;; these tests assert is that it REFUSES under
;; `ZETTEL_FORBID_VENDOR_CALLS' -- refuses, never fakes.  A fabricated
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

(defvar zettel-workspace-test-ps--started nil
  "Summary runs, as (DIR CMD INPUT).")

(defvar zettel-workspace-test-ps--state nil
  "Workspace plist writes the stubbed `--ws-put' recorded.")

(defmacro zettel-workspace-test-ps--with (&rest body)
  "Run BODY with the summary run and the workspace store stubbed."
  (declare (indent 0))
  `(let ((zettel-workspace-test-ps--started nil)
         (zettel-workspace-test-ps--state nil)
         (zettel-workspace--prompt-summary-forbid-warned nil))
     (cl-letf (((symbol-function 'zettel-workspace--prompt-summary-run)
                (lambda (dir cmd input _callback)
                  (push (list dir cmd input) zettel-workspace-test-ps--started)
                  'fake-process))
               ((symbol-function 'zettel-workspace--ws-put)
                (lambda (_ws key value) (push (cons key value) zettel-workspace-test-ps--state)))
               ((symbol-function 'zettel-workspace--ws-get) (lambda (_ws _key) nil))
               ((symbol-function 'zettel-workspace--state-save) (lambda (_ws) nil))
               ((symbol-function 'zettel-workspace--prompt-summary-redisplay) (lambda (_ws) nil))
               ((symbol-function 'zettel-workspace--prompt-summary-collect-context)
                (lambda (_ws) nil)))
       ,@body)))

(defmacro zettel-workspace-test-ps--unguarded (&rest body)
  "Run BODY with the vendor-call guard explicitly CLEARED for this process."
  (declare (indent 0))
  `(let ((process-environment
          (cons (concat zettel-workspace--prompt-summary-forbid-env "=")
                process-environment)))
     ;; `setenv' to nil removes the variable outright, which is what an
     ;; ordinary interactive session looks like.
     (setenv zettel-workspace--prompt-summary-forbid-env nil)
     ,@body))

;;;; ---- The vendor-call guard ----

(ert-deftest zettel-workspace-ps-refuses-under-the-forbid-variable ()
  "The one real vendor exec site refuses when vendor calls are forbidden."
  (zettel-workspace-test-ps--with
    (setenv zettel-workspace--prompt-summary-forbid-env "1")
    (should (zettel-workspace--prompt-summary-forbidden-p "ws-one"))))

(ert-deftest zettel-workspace-ps-kickoff-spawns-nothing-when-forbidden ()
  "A forbidden process spawns no summary: refusal, not a faked answer."
  (zettel-workspace-test-ps--with
    (setenv zettel-workspace--prompt-summary-forbid-env "1")
    (zettel-workspace--kickoff-prompt-summary "ws-one" "a reasonably long prompt to summarize")
    (should-not zettel-workspace-test-ps--started)))

(ert-deftest zettel-workspace-ps-forbidden-writes-no-pending-placeholder ()
  "A refusal leaves no pending state behind to display forever."
  (zettel-workspace-test-ps--with
    (setenv zettel-workspace--prompt-summary-forbid-env "1")
    (zettel-workspace--kickoff-prompt-summary "ws-one" "a reasonably long prompt to summarize")
    (should-not (assq :last-prompt-summary-pending zettel-workspace-test-ps--state))))

(defvar zettel-workspace-test-ps--info nil
  "Lines the stubbed info rung recorded, newest first.")

(defvar zettel-workspace-test-ps--warn nil
  "Lines the stubbed warn rung recorded, newest first.")

(defmacro zettel-workspace-test-ps--capturing-rungs (&rest body)
  "Run BODY with the info and warn rungs captured instead of logged."
  (declare (indent 0))
  `(let ((zettel-workspace-test-ps--info nil)
         (zettel-workspace-test-ps--warn nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-into zettel-workspace-test-ps--info))
               ((symbol-function 'zettel-workspace--emit-warn)
                (zettel-workspace-test--record-into zettel-workspace-test-ps--warn)))
       ,@body)))

(ert-deftest zettel-workspace-ps-refusal-is-recorded-at-info ()
  "The configured refusal is a record at INFO, naming the environment variable."
  (zettel-workspace-test-ps--with
    (zettel-workspace-test-ps--capturing-rungs
      (setenv zettel-workspace--prompt-summary-forbid-env "1")
      (should (zettel-workspace--prompt-summary-forbidden-p "ws-one"))
      (should (equal (list (format "elisp.prompt-summary.vendor-calls-forbidden env=%s -- prompt summaries are disabled for this process"
                                   zettel-workspace--prompt-summary-forbid-env))
                     zettel-workspace-test-ps--info)))))

(ert-deftest zettel-workspace-ps-refusal-uses-no-warn-rung ()
  "The expected configuration never reaches the warn rung."
  (zettel-workspace-test-ps--with
    (zettel-workspace-test-ps--capturing-rungs
      (setenv zettel-workspace--prompt-summary-forbid-env "1")
      (should (zettel-workspace--prompt-summary-forbidden-p "ws-one"))
      (should-not zettel-workspace-test-ps--warn))))

(ert-deftest zettel-workspace-ps-refusal-is-recorded-once ()
  "The refusal is a standing configuration fact, so it is recorded once."
  (zettel-workspace-test-ps--with
    (zettel-workspace-test-ps--capturing-rungs
      (setenv zettel-workspace--prompt-summary-forbid-env "1")
      (should (zettel-workspace--prompt-summary-forbidden-p "ws-one"))
      ;; Still forbidden on the second ask, and still only recorded once.
      (should (zettel-workspace--prompt-summary-forbidden-p "ws-one"))
      (should (= 1 (length zettel-workspace-test-ps--info))))))

(ert-deftest zettel-workspace-ps-not-forbidden-without-the-variable ()
  "With the variable unset the guard permits the call."
  (zettel-workspace-test-ps--with
    (zettel-workspace-test-ps--unguarded
      (should-not (zettel-workspace--prompt-summary-forbidden-p "ws-one")))))

;;;; ---- The headless command ----

(ert-deftest zettel-workspace-ps-command-uses-headless-print-mode ()
  "The summary runs headless: one prompt on stdin, one answer on stdout."
  (should (member "-p" (zettel-workspace--prompt-summary-command))))

(ert-deftest zettel-workspace-ps-command-names-the-configured-program ()
  "The program is the configured executable, not a hard-coded name."
  (let ((zettel-workspace-prompt-summary-program "some-vendor-cli"))
    (should (equal (car (zettel-workspace--prompt-summary-command)) "some-vendor-cli"))))

(ert-deftest zettel-workspace-ps-command-passes-the-configured-model ()
  "The summary model is passed through as `--model'."
  (let ((zettel-workspace-prompt-summary-model "haiku"))
    (let ((cmd (zettel-workspace--prompt-summary-command)))
      (should (equal (nth (1+ (cl-position "--model" cmd :test #'equal)) cmd) "haiku")))))

;;;; ---- The spawn path, with the guard cleared ----

(ert-deftest zettel-workspace-ps-kickoff-spawns-when-permitted ()
  "With vendor calls permitted a long enough prompt spawns the summary."
  (zettel-workspace-test-ps--with
    (zettel-workspace-test-ps--unguarded
      (zettel-workspace--kickoff-prompt-summary "ws-one" "a reasonably long prompt to summarize")
      (should (equal (length zettel-workspace-test-ps--started) 1)))))

(ert-deftest zettel-workspace-ps-kickoff-marks-pending-when-permitted ()
  "A spawned summary shows a pending placeholder until it resolves."
  (zettel-workspace-test-ps--with
    (zettel-workspace-test-ps--unguarded
      (zettel-workspace--kickoff-prompt-summary "ws-one" "a reasonably long prompt to summarize")
      (should (eq (cdr (assq :last-prompt-summary-pending zettel-workspace-test-ps--state)) t)))))

(ert-deftest zettel-workspace-ps-kickoff-skipped-when-disabled ()
  "The feature's own switch is honored before anything else."
  (zettel-workspace-test-ps--with
    (zettel-workspace-test-ps--unguarded
      (let ((zettel-workspace-prompt-summary-enabled nil))
        (zettel-workspace--kickoff-prompt-summary "ws-one" "a reasonably long prompt")
        (should-not zettel-workspace-test-ps--started)))))

(ert-deftest zettel-workspace-ps-kickoff-skipped-without-a-workspace ()
  "There is nowhere to write a summary without a workspace to write it to."
  (zettel-workspace-test-ps--with
    (zettel-workspace-test-ps--unguarded
      (zettel-workspace--kickoff-prompt-summary nil "a reasonably long prompt")
      (should-not zettel-workspace-test-ps--started))))

(ert-deftest zettel-workspace-ps-kickoff-skipped-for-trivial-input ()
  "A trivial prompt has no title worth a vendor call."
  (zettel-workspace-test-ps--with
    (zettel-workspace-test-ps--unguarded
      (zettel-workspace--kickoff-prompt-summary "ws-one" "/clear")
      (should-not zettel-workspace-test-ps--started))))

(ert-deftest zettel-workspace-ps-kickoff-skipped-for-a-non-string-prompt ()
  "A non-string prompt is a caller defect, refused rather than formatted."
  (zettel-workspace-test-ps--with
    (zettel-workspace-test-ps--unguarded
      (zettel-workspace--kickoff-prompt-summary "ws-one" 42)
      (should-not zettel-workspace-test-ps--started))))

(ert-deftest zettel-workspace-ps-spawn-runs-from-an-empty-private-directory ()
  "The summary runs from a directory of its own, never the shared temp root.
Its startup index walks the working directory, and the temp root's walk
cost up to seven cores per summary."
  (let* ((temporary-file-directory (file-name-as-directory (make-temp-file "ps-tmp" t)))
         (seen-dir nil))
    (unwind-protect
        (zettel-workspace-test-ps--with
          (zettel-workspace-test-ps--unguarded
            (cl-letf (((symbol-function 'zettel-workspace--prompt-summary-run)
                       (lambda (dir _cmd _input _callback)
                         (setq seen-dir (file-name-as-directory dir))
                         'fake-process)))
              (zettel-workspace--prompt-summary-spawn "ws-one" "a reasonably long prompt to summarize"))))
      (delete-directory temporary-file-directory t))
    (should (equal seen-dir (file-name-as-directory
                             (expand-file-name "zettel-workspace-prompt-summary" temporary-file-directory))))
    (should-not (equal seen-dir temporary-file-directory))))

(ert-deftest zettel-workspace-ps-directory-is-created-when-missing ()
  "The private directory is made on demand, so a fresh temp root works."
  (let ((temporary-file-directory (file-name-as-directory (make-temp-file "ps-tmp" t))))
    (unwind-protect
        (let ((dir (zettel-workspace--prompt-summary-directory)))
          (should (file-directory-p dir))
          (should (equal (directory-files dir nil directory-files-no-dot-files-regexp) nil)))
      (delete-directory temporary-file-directory t))))

(ert-deftest zettel-workspace-ps-spawn-fails-loudly-when-its-directory-cannot-be-made ()
  "A private directory that cannot be made spawns nothing and says so."
  (let ((warned nil))
    (zettel-workspace-test-ps--with
      (zettel-workspace-test-ps--unguarded
        (cl-letf (((symbol-function 'make-directory)
                   (lambda (&rest _) (error "Permission denied")))
                  ((symbol-function 'zettel-workspace--emit-warn)
                   (zettel-workspace-test--record-into warned)))
          (should-not (zettel-workspace--prompt-summary-spawn "ws-one" "a reasonably long prompt to summarize"))
          (should-not zettel-workspace-test-ps--started))))
    (should (cl-some (lambda (w) (string-match-p "prompt-summary: spawn failed.*Permission denied" w)) warned))))

;;;; ---- The boundaries are registered ----

(ert-deftest zettel-workspace-ps-run-is-a-registered-boundary ()
  "The summary run is a registered external boundary, so tests cannot reach a
shell."
  (should (memq 'zettel-workspace--prompt-summary-run
                zettel-workspace--external-boundary-functions)))

(ert-deftest zettel-workspace-ps-run-goes-through-async-command ()
  "The summary shares the one async runner, its input fed as the program's stdin."
  ;; Arrange: the real run, captured before the harness guarded it.
  (let ((real (cdr (assq 'zettel-workspace--prompt-summary-run
                         zettel-workspace-test--external-original-functions)))
        (ran nil))
    (cl-letf (((symbol-function 'zettel-workspace--async-command)
               (lambda (&rest args) (setq ran args) 'fake-process)))
      ;; Act
      (should (eq (funcall real "/tmp/ps" '("claude" "-p") "the prompt" #'ignore)
                  'fake-process)))
    ;; Assert
    (should (equal ran '("prompt-summary" "/tmp/ps" ("claude" "-p") ignore "the prompt")))))

(ert-deftest zettel-workspace-ps-spawn-feeds-the-built-input ()
  "The run is fed the prompt and its context as built for it."
  (zettel-workspace-test-ps--with
    (zettel-workspace-test-ps--unguarded
      (cl-letf (((symbol-function 'zettel-workspace--prompt-summary-build-input)
                 (lambda (raw _context) (concat "INPUT:" raw))))
        (zettel-workspace--prompt-summary-spawn "ws-one" "a reasonably long prompt to summarize"))
      (should (equal (nth 2 (car zettel-workspace-test-ps--started))
                     "INPUT:a reasonably long prompt to summarize")))))

;;;; ---- Truncation and cleaning ----

(ert-deftest zettel-workspace-ps-truncate-keeps-a-single-line-summary ()
  "A single-line summary is returned unchanged."
  (should (equal (zettel-workspace--prompt-summary-truncate "short title") "short title")))

(ert-deftest zettel-workspace-ps-truncate-collapses-newlines ()
  "A multi-line summary collapses to one line: the mode line has one."
  (should (equal (zettel-workspace--prompt-summary-truncate "two\n  lines") "two lines")))

(ert-deftest zettel-workspace-ps-truncate-answers-empty-for-whitespace ()
  "An all-whitespace summary is no summary, and answers the empty string."
  (should (equal (zettel-workspace--prompt-summary-truncate "   \n ") "")))

(ert-deftest zettel-workspace-ps-skip-p-rejects-a-bare-digit ()
  "A bare numeral is an answer to a prompt, with no title to summarize."
  (should (zettel-workspace--prompt-summary-skip-p "2")))

(ert-deftest zettel-workspace-ps-skip-p-rejects-a-bare-yes ()
  "A one-character confirmation must not blow away the previous summary."
  (should (zettel-workspace--prompt-summary-skip-p "y")))

(ert-deftest zettel-workspace-ps-skip-p-rejects-an-argumentless-slash-command ()
  "A lone slash command carries no content to summarize."
  (should (zettel-workspace--prompt-summary-skip-p "/clear")))

(ert-deftest zettel-workspace-ps-skip-p-rejects-empty-input ()
  "Nothing typed is nothing to summarize."
  (should (zettel-workspace--prompt-summary-skip-p "   ")))

(ert-deftest zettel-workspace-ps-skip-p-accepts-a-real-prompt ()
  "A real prompt is worth summarizing."
  (should-not (zettel-workspace--prompt-summary-skip-p
               "please refactor the roster reconciliation to walk children")))

;;;; ---- Tests: attach-all manual recovery command ----
;;
;; `zettel-workspace-prompt-summary-attach-all' is deliberately not run at load (see
;; the note at the end of prompt-summary.el); it survives as the interactive
;; recovery command, so it has no elisp caller.  These pin it.

(ert-deftest zettel-workspace-ps-attach-all-attaches-to-a-live-vterm-buffer ()
  "A workspace with a live vterm buffer gets the segment attached."
  (zettel-workspace-test--with-clean-state
    (let ((attached nil))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws1")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (_ws _key) (current-buffer)))
                ((symbol-function 'zettel-workspace--prompt-summary-attach-to-mode-line)
                 (lambda (buf) (setq attached buf))))
        (zettel-workspace-prompt-summary-attach-all)
        (should (eq attached (current-buffer)))))))

(ert-deftest zettel-workspace-ps-attach-all-skips-a-workspace-without-a-vterm-buffer ()
  "No live vterm buffer means nothing is attached for that workspace."
  (zettel-workspace-test--with-clean-state
    (let ((attached nil))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws1")))
                ((symbol-function 'zettel-workspace--ws-get) (lambda (_ws _key) nil))
                ((symbol-function 'zettel-workspace--prompt-summary-attach-to-mode-line)
                 (lambda (buf) (setq attached buf))))
        (zettel-workspace-prompt-summary-attach-all)
        (should-not attached)))))

;;;; ---- The run's completion callback ----

(ert-deftest zettel-workspace-ps-callback-applies-a-clean-summary ()
  "A run that succeeded with output applies its cleaned summary."
  (zettel-workspace-test-ps--with
    (let ((applied nil))
      (cl-letf (((symbol-function 'zettel-workspace--prompt-summary-apply)
                 (lambda (ws raw summary) (setq applied (list ws raw summary)))))
        (funcall (zettel-workspace--prompt-summary-make-callback "ws" "raw") t
                 "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"  a summary  \\n\"}\n")
        (should (equal applied '("ws" "raw" "a summary.")))))))

;;;; ---- The run's event stream and its spend ----

(defconst zettel-workspace-test-ps--call-line
  "{\"type\":\"assistant\",\"message\":{\"id\":\"m1\",\"model\":\"claude-haiku-5-5\",\"usage\":{\"input_tokens\":3,\"output_tokens\":%d,\"cache_read_input_tokens\":0,\"cache_creation_input_tokens\":2000,\"cache_creation\":{\"ephemeral_1h_input_tokens\":500}}}}"
  "One stream line of call m1, its output count a format argument.")

(ert-deftest zettel-workspace-ps-read-stream-answers-the-result-and-each-call-once ()
  "A call restated as it streamed is one call, at its last restatement."
  (let ((stream (zettel-workspace--prompt-summary-read-stream
                 (concat (format zettel-workspace-test-ps--call-line 4) "\n"
                         (format zettel-workspace-test-ps--call-line 9) "\n"
                         "{\"type\":\"result\",\"result\":\"done\"}\n"))))
    (should (equal (plist-get stream :result) "done"))
    (should-not (plist-get stream :failure))
    (should (= (plist-get stream :lines) 3))
    (should (equal (plist-get stream :calls)
                   '((:model "claude-haiku-5-5"
                      :tokens (:uncached-input 3 :cache-read 0 :cache-write-5m 1500 :cache-write-1h 500 :output 9)))))))

(ert-deftest zettel-workspace-ps-read-stream-skips-plain-text-and-the-clis-own-messages ()
  "A plain-text complaint is no stream line, and a <synthetic> message no call."
  (let ((stream (zettel-workspace--prompt-summary-read-stream
                 (concat "auth failed\n"
                         "{\"type\":\"assistant\",\"message\":{\"id\":\"m2\",\"model\":\"<synthetic>\",\"usage\":{\"input_tokens\":0,\"output_tokens\":0}}}\n"))))
    (should-not (plist-get stream :result))
    (should-not (plist-get stream :calls))
    (should (= (plist-get stream :lines) 1))))

(defconst zettel-workspace-test-ps--api-error-stream
  (concat "{\"type\":\"system\",\"subtype\":\"hook_started\"}\n"
          "{\"type\":\"system\",\"subtype\":\"init\",\"model\":\"claude-haiku-5-5\"}\n"
          "{\"type\":\"assistant\",\"message\":{\"id\":\"m3\",\"model\":\"<synthetic>\",\"content\":[{\"type\":\"text\",\"text\":\"API Error: 529 Overloaded\"}],\"usage\":{\"input_tokens\":0,\"output_tokens\":0}},\"error\":\"overloaded\"}\n"
          "{\"type\":\"result\",\"subtype\":\"error_during_execution\",\"is_error\":true,\"api_error_status\":529,\"result\":\"API Error: 529 Overloaded\",\"terminal_reason\":\"api_error\"}\n")
  "The stream of a run the vendor failed: hook and init events, the CLI's
<synthetic> message stating the API error, and the error envelope.")

(ert-deftest zettel-workspace-ps-read-stream-reads-the-vendors-api-error ()
  "A run ended on an api_error states the vendor's failure, and no call."
  (let ((stream (zettel-workspace--prompt-summary-read-stream zettel-workspace-test-ps--api-error-stream)))
    (should (equal (plist-get stream :failure)
                   '(:terminal-reason "api_error" :subtype "error_during_execution" :status 529
                     :error "overloaded" :message "API Error: 529 Overloaded")))
    (should-not (plist-get stream :calls))
    (should (= (plist-get stream :lines) 4))))

(ert-deftest zettel-workspace-ps-read-stream-reads-an-error-envelope-alone ()
  "An envelope saying is_error is a failure, its result text the message."
  (let ((stream (zettel-workspace--prompt-summary-read-stream
                 "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":true,\"result\":\"Credit balance is too low\"}\n")))
    (should (equal (plist-get stream :failure)
                   '(:terminal-reason nil :subtype "success" :status nil
                     :error nil :message "Credit balance is too low")))))

(ert-deftest zettel-workspace-ps-read-stream-reads-a-terminal-reason-other-than-completed ()
  "An envelope ending on any terminal_reason but completed is a failure."
  (let ((stream (zettel-workspace--prompt-summary-read-stream
                 "{\"type\":\"result\",\"is_error\":false,\"result\":\"\",\"terminal_reason\":\"max_turns\"}\n")))
    (should (equal (plist-get (plist-get stream :failure) :terminal-reason) "max_turns"))
    (should-not (plist-get (plist-get stream :failure) :message))))

(ert-deftest zettel-workspace-ps-read-stream-reads-a-completed-envelope-as-no-failure ()
  "An envelope ending completed, not is_error, is no failure."
  (let ((stream (zettel-workspace--prompt-summary-read-stream
                 "{\"type\":\"result\",\"is_error\":false,\"result\":\"a summary\",\"terminal_reason\":\"completed\"}\n")))
    (should-not (plist-get stream :failure))))

(ert-deftest zettel-workspace-ps-read-stream-reads-a-synthetic-message-with-no-envelope-as-a-failure ()
  "A run that ends on the CLI's <synthetic> message, with no envelope, failed."
  (let ((stream (zettel-workspace--prompt-summary-read-stream
                 "{\"type\":\"assistant\",\"message\":{\"model\":\"<synthetic>\",\"content\":[{\"type\":\"text\",\"text\":\"API Error: 500\"}]},\"error\":\"server_error\"}\n")))
    (should (equal (plist-get stream :failure)
                   '(:terminal-reason nil :subtype nil :status nil
                     :error "server_error" :message "API Error: 500")))))

(ert-deftest zettel-workspace-ps-read-stream-caps-a-long-failure-message ()
  "A failure message past the cap is cut to the cap."
  (let* ((long (make-string 2000 ?x))
         (stream (zettel-workspace--prompt-summary-read-stream
                  (format "{\"type\":\"result\",\"is_error\":true,\"result\":\"%s\"}\n" long)))
         (message (plist-get (plist-get stream :failure) :message)))
    (should (= (length message) zettel-workspace--prompt-summary-failure-message-cap))
    (should (string-suffix-p "…" message))))

(ert-deftest zettel-workspace-ps-a-run-reports-its-calls-for-its-workspace ()
  "The callback reports the run's calls under the prompt-summary cause."
  (zettel-workspace-test-ps--with
    (let ((sent nil))
      (cl-letf (((symbol-function 'zettel-workspace--prompt-summary-apply) #'ignore)
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (_ws key) (when (eq key :ref) '(:id "w1" :dir "/w"))))
                ((symbol-function 'zettel-workspace-link-newest) (lambda () 'conn))
                ((symbol-function 'zettel-workspace-rpc-report-vendor-spend)
                 (lambda (conn request &rest _keys) (setq sent (list conn request)))))
        (funcall (zettel-workspace--prompt-summary-make-callback "ws" "raw") t
                 (concat (format zettel-workspace-test-ps--call-line 4) "\n{\"type\":\"result\",\"result\":\"a summary\"}\n"))
        (should (eq (car sent) 'conn))
        (should (equal (plist-get (cadr sent) :workspace) '(:id "w1" :dir "/w")))
        (should (equal (plist-get (cadr sent) :cause) "VENDOR_CALL_CAUSE_PROMPT_SUMMARY"))
        (should (= (length (plist-get (cadr sent) :calls)) 1))
        (should (stringp (plist-get (cadr sent) :config-dir)))))))

(ert-deftest zettel-workspace-ps-a-call-with-no-ref-is-recorded-unreported ()
  "A workspace the daemon never named sends nothing and says so at INFO."
  (let ((infos nil) (sent nil))
    (cl-letf (((symbol-function 'zettel-workspace--ws-get) (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace-link-newest) (lambda () 'conn))
              ((symbol-function 'zettel-workspace-rpc-report-vendor-spend) (lambda (&rest _) (setq sent t)))
              ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos)))
      (zettel-workspace--prompt-summary-report-spend "ws" '((:model "m" :tokens nil)))
      (should-not sent)
      (should (string-match-p "reason=no-ref" (car infos))))))

(ert-deftest zettel-workspace-ps-a-refused-spend-report-is-recorded-at-error ()
  "A report the daemon refused is a defect, recorded at ERROR with its detail."
  (let ((errors nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors)))
      (zettel-workspace--prompt-summary-spend-answered
       "ws" '((:model "m")) '(:arm :error :value (:arm :invalid :value (:detail "names no model"))))
      (should (equal (car errors) "elisp.prompt-summary.spend-refused calls=1 detail=\"names no model\"")))))

(ert-deftest zettel-workspace-ps-the-command-reads-the-event-stream ()
  "The summary run asks the CLI for its event stream."
  (let ((cmd (zettel-workspace--prompt-summary-command)))
    (should (member "stream-json" cmd))
    (should (member "--verbose" cmd))))

(ert-deftest zettel-workspace-ps-callback-rejects-a-failed-run-and-clears-pending ()
  "A failed run applies nothing, warns with what it said, and clears pending."
  (zettel-workspace-test-ps--with
    (let ((applied nil) (warned nil))
      (cl-letf (((symbol-function 'zettel-workspace--prompt-summary-apply)
                 (lambda (&rest _) (setq applied t)))
                ((symbol-function 'zettel-workspace--ws-get) (lambda (_ws _key) "raw"))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (lambda (ws site &rest values)
                   (push (cons ws (cons (zettel-workspace-log-site-render site values) values)) warned))))
        (funcall (zettel-workspace--prompt-summary-make-callback "ws" "raw") nil "auth failed\n")
        (should-not applied)
        (should (equal (car warned)
                       '("ws" "prompt-summary: run rejected result; clearing pending ok=nil output=\"auth failed\" current-raw-len=3"
                         nil "auth failed" 3)))
        (should (member '(:last-prompt-summary-pending) zettel-workspace-test-ps--state))))))

(ert-deftest zettel-workspace-ps-callback-logs-a-run-the-network-failed-without-warning ()
  "A failed run while the workspace stands in its network fault logs, never warns."
  (zettel-workspace-test-ps--with
    (let ((warned nil) (logged nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-get) (lambda (_ws _key) "raw"))
                ((symbol-function 'zettel-workspace--ws-known-p) (lambda (_ws) t))
                ((symbol-function 'zettel-workspace--ws-render-status) (lambda (_ws) :network-fault))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (lambda (ws site &rest values)
                   (push (cons ws (cons (zettel-workspace-log-site-render site values) values)) warned)))
                ((symbol-function 'zettel-workspace--emit-log)
                 (lambda (ws site &rest values)
                   (push (cons ws (cons (zettel-workspace-log-site-render site values) values)) logged))))
        (funcall (zettel-workspace--prompt-summary-make-callback "ws" "raw") nil "getaddrinfo ENOTFOUND api.anthropic.com\n")
        (should-not warned)
        (should (member '("ws" "prompt-summary: run rejected result while the network fault stands; clearing pending cause=network-fault ok=nil output=\"getaddrinfo ENOTFOUND api.anthropic.com\" current-raw-len=3"
                          nil "getaddrinfo ENOTFOUND api.anthropic.com" 3)
                        logged))
        (should (member '(:last-prompt-summary-pending) zettel-workspace-test-ps--state))))))

(defmacro zettel-workspace-test-ps--rejecting (faulted &rest body)
  "Run BODY with the rejection's log sites recorded into `warned' and `logged'.
FAULTED is whether the workspace stands in its network fault."
  (declare (indent 1))
  `(zettel-workspace-test-ps--with
     (let ((warned nil) (logged nil) (applied nil))
       (cl-letf (((symbol-function 'zettel-workspace--prompt-summary-apply)
                  (lambda (&rest _) (setq applied t)))
                 ((symbol-function 'zettel-workspace--ws-get) (lambda (_ws _key) "raw"))
                 ((symbol-function 'zettel-workspace--ws-known-p) (lambda (_ws) t))
                 ((symbol-function 'zettel-workspace--ws-render-status)
                  (lambda (_ws) (and ,faulted :network-fault)))
                 ((symbol-function 'zettel-workspace--emit-warn)
                  (lambda (ws site &rest values)
                    (push (cons ws (cons (zettel-workspace-log-site-render site values) values)) warned)))
                 ((symbol-function 'zettel-workspace--emit-log)
                  (lambda (ws site &rest values)
                    (push (cons ws (cons (zettel-workspace-log-site-render site values) values)) logged))))
         ,@body))))

(ert-deftest zettel-workspace-ps-callback-warns-the-vendors-failure-not-the-stream ()
  "A run the vendor failed warns once naming the failure, never the stream."
  (zettel-workspace-test-ps--rejecting nil
    (funcall (zettel-workspace--prompt-summary-make-callback "ws" "raw") nil zettel-workspace-test-ps--api-error-stream)
    (should-not applied)
    (should (equal warned
                   '(("ws" "prompt-summary: run rejected the vendor's failure; clearing pending ok=nil terminal-reason=api_error subtype=error_during_execution status=529 error=overloaded message=\"API Error: 529 Overloaded\" current-raw-len=3"
                      nil "api_error" "error_during_execution" 529 "overloaded" "API Error: 529 Overloaded" 3))))
    (should (member '(:last-prompt-summary-pending) zettel-workspace-test-ps--state))))

(ert-deftest zettel-workspace-ps-callback-rejects-a-failed-run-that-exited-cleanly ()
  "A failed run's result text is the vendor's error, never a summary."
  (zettel-workspace-test-ps--rejecting nil
    (funcall (zettel-workspace--prompt-summary-make-callback "ws" "raw") t zettel-workspace-test-ps--api-error-stream)
    (should-not applied)
    (should (string-match-p "rejected the vendor's failure; clearing pending ok=t terminal-reason=api_error" (cadr (car warned))))))

(ert-deftest zettel-workspace-ps-callback-logs-the-vendors-failure-while-the-network-fault-stands ()
  "A vendor failure while the workspace stands in its network fault logs, never
warns."
  (zettel-workspace-test-ps--rejecting t
    (funcall (zettel-workspace--prompt-summary-make-callback "ws" "raw") nil zettel-workspace-test-ps--api-error-stream)
    (should-not warned)
    (should (member '("ws" "prompt-summary: run rejected the vendor's failure while the network fault stands; clearing pending cause=network-fault ok=nil terminal-reason=api_error subtype=error_during_execution status=529 error=overloaded message=\"API Error: 529 Overloaded\" current-raw-len=3"
                      nil "api_error" "error_during_execution" 529 "overloaded" "API Error: 529 Overloaded" 3)
                    logged))))

(ert-deftest zettel-workspace-ps-callback-warns-a-stream-with-no-answer-by-its-size ()
  "A stream that neither answered nor failed warns its size, never its text."
  (zettel-workspace-test-ps--rejecting nil
    (let ((output "{\"type\":\"system\",\"subtype\":\"init\"}\n"))
      (funcall (zettel-workspace--prompt-summary-make-callback "ws" "raw") t output)
      (should-not applied)
      (should (equal warned
                     `(("ws" ,(format "prompt-summary: run rejected a stream with no answer; clearing pending ok=t stream-lines=1 stdout-len=%d current-raw-len=3" (length output))
                        t 1 ,(length output) 3)))))))

(ert-deftest zettel-workspace-ps-callback-logs-a-stream-with-no-answer-while-the-network-fault-stands ()
  "A stream with no answer while the network fault stands logs, never warns."
  (zettel-workspace-test-ps--rejecting t
    (funcall (zettel-workspace--prompt-summary-make-callback "ws" "raw") nil "{\"type\":\"system\",\"subtype\":\"init\"}\n")
    (should-not warned)
    (should (cl-some (lambda (entry)
                       (string-match-p "rejected a stream with no answer while the network fault stands; clearing pending cause=network-fault ok=nil stream-lines=1"
                                       (cadr entry)))
                     logged))))

(ert-deftest zettel-workspace-ps-network-faulted-p-reads-the-roster-arm ()
  "A workspace is network-faulted exactly when its roster arm says so."
  (dolist (case '((:network-fault . t) (:done . nil) (nil . nil)))
    (cl-letf (((symbol-function 'zettel-workspace--ws-known-p) (lambda (_ws) t))
              ((symbol-function 'zettel-workspace--ws-render-status) (lambda (_ws) (car case))))
      (should (eq (and (zettel-workspace--prompt-summary-network-faulted-p "ws") t) (cdr case))))))

(ert-deftest zettel-workspace-ps-network-faulted-p-is-nil-for-an-unknown-workspace ()
  "A workspace this Emacs no longer knows is not network-faulted."
  (cl-letf (((symbol-function 'zettel-workspace--ws-known-p) (lambda (_ws) nil))
            ((symbol-function 'zettel-workspace--ws-render-status)
             (lambda (_ws) (error "the status of an unknown workspace is never read"))))
    (should-not (zettel-workspace--prompt-summary-network-faulted-p "gone"))))

(ert-deftest zettel-workspace-ps-callback-rejects-an-empty-summary ()
  "A run that succeeded with nothing to say applies nothing."
  (zettel-workspace-test-ps--with
    (let ((applied nil))
      (cl-letf (((symbol-function 'zettel-workspace--prompt-summary-apply)
                 (lambda (&rest _) (setq applied t)))
                ((symbol-function 'zettel-workspace--emit-warn) #'ignore))
        (funcall (zettel-workspace--prompt-summary-make-callback "ws" "raw") t "  \n")
        (should-not applied)))))

(ert-deftest zettel-workspace-ps-callback-leaves-a-newer-prompts-pending-alone ()
  "A failed run for a superseded prompt neither warns nor clears pending."
  (zettel-workspace-test-ps--with
    (let ((warned nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-get) (lambda (_ws _key) "newer"))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (lambda (&rest args) (push args warned))))
        (funcall (zettel-workspace--prompt-summary-make-callback "ws" "raw") nil "")
        (should-not warned)
        (should-not zettel-workspace-test-ps--state)))))

(provide 'test-prompt-summary)

;;; test-prompt-summary.el ends here
