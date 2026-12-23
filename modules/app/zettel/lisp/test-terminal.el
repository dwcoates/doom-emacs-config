;;; test-terminal.el --- ERT tests for Zettel terminal.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-terminal.el -f ert-run-tests-batch-and-exit
;;
;; terminal.el runs a shell code block's command in the terminal popup and
;; closes the popup when the shell reports the command's exit.  Batch Emacs
;; has no vterm and no Doom popup, so the toggle, the send and the popup's
;; window are stubbed: what these tests pin is which buffer is shown, what
;; text reaches it, which run is awaited, and when the window is closed.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Local harness ----

(defvar vterm-eval-cmds)

(defvar zettel-workspace-test-terminal--shown nil
  "Terminal buffers whose popup window is shown.")

(defvar zettel-workspace-test-terminal--sent nil
  "Each (BUFFER TEXT) the send function was handed, newest first.")

(defvar zettel-workspace-test-terminal--deleted nil
  "Each buffer whose window was deleted, newest first.")

(defvar zettel-workspace-test-terminal--logs nil
  "Each (LEVEL MESSAGE) logged during a test, newest first.")

(defvar zettel-workspace-test-terminal--messages nil
  "Each minibuffer message during a test, newest first.")

(defvar zettel-workspace-test-terminal--agent-sends nil
  "Each (ORIGIN TEXT WS) sent to the agent during a test, newest first.")

(defmacro zettel-workspace-test-terminal--with-harness (toggle &rest body)
  "Run BODY with the terminal's edges stubbed and TOGGLE as `SPC o t'.
TOGGLE is a function of the shown list answering the buffer it toggles."
  (declare (indent 1))
  `(let ((zettel-workspace-test-terminal--shown nil)
         (zettel-workspace-test-terminal--sent nil)
         (zettel-workspace-test-terminal--deleted nil)
         (zettel-workspace-test-terminal--logs nil)
         (zettel-workspace-test-terminal--messages nil)
         (zettel-workspace-test-terminal--agent-sends nil)
         (zettel-workspace-terminal--runs (make-hash-table :test 'eq))
         (zettel-workspace-terminal-toggle-function (lambda (_arg) (funcall ,toggle)))
         (zettel-workspace-terminal-send-function
          (lambda (buffer text) (push (list buffer text) zettel-workspace-test-terminal--sent))))
     (cl-letf (((symbol-function 'zettel-workspace--ws-dir) (lambda (_ws) "/work/tree"))
               ((symbol-function 'get-buffer-window)
                (lambda (buffer &rest _) (and (memq buffer zettel-workspace-test-terminal--shown) 'window)))
               ((symbol-function 'delete-window)
                (lambda (_window)
                  (let ((buffer (car zettel-workspace-test-terminal--shown)))
                    (push buffer zettel-workspace-test-terminal--deleted)
                    (setq zettel-workspace-test-terminal--shown (cdr zettel-workspace-test-terminal--shown)))))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (_ws fmt &rest args) (push (list :info (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-terminal--logs)))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (_ws fmt &rest args) (push (list :error (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-terminal--logs)))
               ((symbol-function 'zettel-workspace--send)
                (lambda (origin text ws) (push (list origin text ws) zettel-workspace-test-terminal--agent-sends)))
               ((symbol-function 'message)
                (lambda (fmt &rest args) (push (apply #'format fmt args) zettel-workspace-test-terminal--messages))))
       ,@body)))

(defun zettel-workspace-test-terminal--toggling (buffer)
  "A toggle of BUFFER's popup: shows it when hidden, hides it when shown."
  (lambda ()
    (if (memq buffer zettel-workspace-test-terminal--shown)
        (setq zettel-workspace-test-terminal--shown (delq buffer zettel-workspace-test-terminal--shown))
      (push buffer zettel-workspace-test-terminal--shown))
    buffer))

(defun zettel-workspace-test-terminal--logged (level prefix)
  "The first LEVEL record whose message starts with PREFIX, or nil."
  (cl-find-if (lambda (record) (and (eq (car record) level) (string-prefix-p prefix (cadr record))))
              zettel-workspace-test-terminal--logs))

(defmacro zettel-workspace-test-terminal--with-buffer (var &rest body)
  "Run BODY with VAR bound to a fresh stand-in terminal buffer."
  (declare (indent 1))
  `(let ((,var (generate-new-buffer " *test-terminal*")))
     (unwind-protect (progn ,@body)
       (when (buffer-live-p ,var) (kill-buffer ,var)))))

;;;; ---- The wrapped command ----

;; Temp-file names with a space exercise the shell quoting.
(ert-deftest zettel-workspace-test-terminal-wrap-groups-tees-and-reports-the-command ()
  "The command runs in a group teed to the output file, then printf reports the
token and status."
  (should (equal (zettel-workspace-terminal-wrap "ls -la" "7" "/tmp/o u" "/tmp/s")
                 (concat "( trap : INT; { ( ls -la\n); echo $? >/tmp/s; } 2>&1 | tee /tmp/o\\ u; "
                         "printf '\\033]51;Ezettel-workspace-terminal-finished "
                         "\"%s\" \"%s\"\\033\\\\' 7 \"$(cat /tmp/s)\" )"))))

(ert-deftest zettel-workspace-test-terminal-wrap-drops-the-command-s-trailing-newline ()
  "A code block's trailing newline does not leave an empty line in the group."
  (should (string-prefix-p "( trap : INT; { ( make all\n); " (zettel-workspace-terminal-wrap "make all\n\n" "1" "/o" "/s"))))

;; A real shell, a real SIGINT to the foreground group: the wrapped command's
;; finish still prints, with an empty status.
(defun zettel-workspace-test-terminal--interrupt-wrapped (shell)
  "Run a sleeping wrapped command under interactive SHELL, interrupt it, answer the
finish line."
  (let* ((out (make-temp-file "ar-term-" nil ".out"))
         (st (make-temp-file "ar-term-" nil ".status"))
         (wrapped (zettel-workspace-terminal-wrap "sleep 30" "9" out st))
         (script (make-temp-file "ar-term-" nil ".py"))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file script
            (insert "import pty, os, sys, time, select\n"
                    "pid, fd = pty.fork()\n"
                    "if pid == 0: os.execvp(sys.argv[1], [sys.argv[1], '-i'])\n"
                    "def rd(t):\n out=b''\n end=time.time()+t\n"
                    " while time.time()<end:\n"
                    "  r,_,_=select.select([fd],[],[],0.1)\n"
                    "  if r:\n"
                    "   try: out+=os.read(fd,4096)\n"
                    "   except OSError: break\n"
                    " return out\n"
                    "rd(1.5)\nos.write(fd, sys.argv[2].encode()+b'\\n')\nrd(1.0)\n"
                    "os.write(fd, b'\\x03')\nprint(rd(2.0).decode(errors='replace'))\n"
                    "os.write(fd, b'exit\\n')\n"))
          (setq result (with-temp-buffer
                         (call-process "python3" nil t nil "-I" script shell wrapped)
                         (buffer-string))))
      (mapc #'delete-file (list out st script)))
    result))

(ert-deftest zettel-workspace-test-terminal-wrap-interrupted-under-bash-still-reports-an-empty-status ()
  "C-c on the running command still prints the finish escape, with no status."
  (should (string-match-p "51;Ezettel-workspace-terminal-finished \"9\" \"\"\e"
                          (or (zettel-workspace-test-terminal--interrupt-wrapped "/bin/bash") ""))))

(ert-deftest zettel-workspace-test-terminal-wrap-interrupted-under-zsh-still-reports-an-empty-status ()
  "The same under zsh, the shell the terminal popup runs."
  (should (string-match-p "51;Ezettel-workspace-terminal-finished \"9\" \"\"\e"
                          (or (zettel-workspace-test-terminal--interrupt-wrapped "/bin/zsh") ""))))

;;;; ---- Running a command ----

(ert-deftest zettel-workspace-test-terminal-run-shows-the-popup-and-sends-the-wrapped-command ()
  "A hidden popup is toggled open once, and the wrapped command is sent to it."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Act
      (zettel-workspace-terminal-run "ws-1" "ls -la")
      ;; Assert
      (let ((token (plist-get (gethash buffer zettel-workspace-terminal--runs) :token)))
        (should (equal zettel-workspace-test-terminal--shown (list buffer)))
        (should (equal zettel-workspace-test-terminal--sent
                       (list (list buffer (zettel-workspace-terminal-wrap
                                           "ls -la" token
                                           (plist-get (gethash buffer zettel-workspace-terminal--runs) :output)
                                           (plist-get (gethash buffer zettel-workspace-terminal--runs) :status))))))
        (should (zettel-workspace-test-terminal--logged :info "elisp.terminal.run ws=ws-1"))))))

(ert-deftest zettel-workspace-test-terminal-run-leaves-a-shown-popup-shown ()
  "A popup already shown is toggled closed and back open, ending shown."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Arrange
      (push buffer zettel-workspace-test-terminal--shown)
      ;; Act
      (zettel-workspace-terminal-run "ws-1" "ls")
      ;; Assert
      (should (equal zettel-workspace-test-terminal--shown (list buffer)))
      (should (= (length zettel-workspace-test-terminal--sent) 1)))))

(ert-deftest zettel-workspace-test-terminal-run-that-shows-no-terminal-is-an-error ()
  "A toggle that never shows a terminal is logged, and nothing is sent or awaited."
  (zettel-workspace-test-terminal--with-harness (lambda () nil)
    ;; Act
    (zettel-workspace-terminal-run "ws-1" "ls")
    ;; Assert
    (should (zettel-workspace-test-terminal--logged :error "elisp.terminal.show-failed ws=ws-1 dir=\"/work/tree\""))
    (should (null zettel-workspace-test-terminal--sent))
    (should (zerop (hash-table-count zettel-workspace-terminal--runs)))))

(ert-deftest zettel-workspace-test-terminal-run-replaces-the-awaited-run ()
  "A second run in the same terminal is the one awaited, naming what it replaced."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Arrange
      (zettel-workspace-terminal-run "ws-1" "sleep 100")
      (let ((first (plist-get (gethash buffer zettel-workspace-terminal--runs) :token)))
        ;; Act
        (zettel-workspace-terminal-run "ws-1" "ls")
        ;; Assert
        (should-not (equal (plist-get (gethash buffer zettel-workspace-terminal--runs) :token) first))
        (should (zettel-workspace-test-terminal--logged :info "elisp.terminal.run ws=ws-1"))
        (should (string-suffix-p (format "replaced=%s" first)
                                 (cadr (zettel-workspace-test-terminal--logged :info "elisp.terminal.run"))))))))

(ert-deftest zettel-workspace-test-terminal-run-replacing-a-run-deletes-its-temp-files ()
  "The replaced run's output and status files are deleted, the new run's exist."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Arrange
      (zettel-workspace-terminal-run "ws-1" "sleep 100")
      (let ((first (gethash buffer zettel-workspace-terminal--runs)))
        ;; Act
        (zettel-workspace-terminal-run "ws-1" "ls")
        ;; Assert
        (should-not (file-exists-p (plist-get first :output)))
        (should-not (file-exists-p (plist-get first :status)))
        (should (file-exists-p (plist-get (gethash buffer zettel-workspace-terminal--runs) :output)))))))

(ert-deftest zettel-workspace-test-terminal-killing-the-terminal-forgets-its-run ()
  "A terminal buffer that dies takes its awaited run with it."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Arrange
      (zettel-workspace-terminal-run "ws-1" "ls")
      (let ((run (gethash buffer zettel-workspace-terminal--runs)))
        ;; Act
        (kill-buffer buffer)
        ;; Assert
        (should (zerop (hash-table-count zettel-workspace-terminal--runs)))
        (should-not (file-exists-p (plist-get run :output)))
        (should-not (file-exists-p (plist-get run :status)))))))

;;;; ---- The shell's finish report ----

(defun zettel-workspace-test-terminal--finish (buffer status output)
  "Run \"ls\" in BUFFER, write OUTPUT as its output, and finish it with STATUS.
Answers the finished run's plist."
  (zettel-workspace-terminal-run "ws-1" "ls")
  (let ((run (gethash buffer zettel-workspace-terminal--runs)))
    (write-region output nil (plist-get run :output) nil 'silent)
    (with-current-buffer buffer (zettel-workspace-terminal-finished (plist-get run :token) status))
    run))

(defun zettel-workspace-test-terminal--words (n)
  "A string of N words."
  (mapconcat (lambda (i) (format "w%d" i)) (number-sequence 1 n) " "))

(ert-deftest zettel-workspace-test-terminal-finished-closes-the-popup ()
  "The awaited run's finish closes the popup, forgets the run, and is logged."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Arrange
      (zettel-workspace-terminal-run "ws-1" "ls")
      (let ((token (plist-get (gethash buffer zettel-workspace-terminal--runs) :token)))
        ;; Act
        (with-current-buffer buffer (zettel-workspace-terminal-finished token "0"))
        ;; Assert
        (should (equal zettel-workspace-test-terminal--deleted (list buffer)))
        (should (zerop (hash-table-count zettel-workspace-terminal--runs)))
        (should (zettel-workspace-test-terminal--logged :info "elisp.terminal.finished ws=ws-1"))
        (should (null zettel-workspace-test-terminal--messages))))))

(ert-deftest zettel-workspace-test-terminal-finished-with-a-failure-still-closes-and-says-so ()
  "A non-zero status closes the popup too, and the minibuffer names the status."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Arrange
      (zettel-workspace-terminal-run "ws-1" "false")
      (let ((token (plist-get (gethash buffer zettel-workspace-terminal--runs) :token)))
        ;; Act
        (with-current-buffer buffer (zettel-workspace-terminal-finished token "1"))
        ;; Assert
        (should (equal zettel-workspace-test-terminal--deleted (list buffer)))
        (should (equal zettel-workspace-test-terminal--messages
                       '("zettel: the command exited with status 1; SPC o t shows its output")))))))

(ert-deftest zettel-workspace-test-terminal-finished-interrupted-closes-and-says-so ()
  "An empty status closes the popup and the minibuffer says it was interrupted."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Arrange
      (zettel-workspace-terminal-run "ws-1" "sleep 30")
      (let ((token (plist-get (gethash buffer zettel-workspace-terminal--runs) :token)))
        ;; Act
        (with-current-buffer buffer (zettel-workspace-terminal-finished token ""))
        ;; Assert
        (should (equal zettel-workspace-test-terminal--deleted (list buffer)))
        (should (equal zettel-workspace-test-terminal--messages
                       '("zettel: the command was interrupted; SPC o t shows its output")))))))

(ert-deftest zettel-workspace-test-terminal-finished-interrupted-sends-the-agent-a-report ()
  "An interrupted run reaches the agent with its output so far, like a finished
one."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Act
      (zettel-workspace-test-terminal--finish buffer "" "partial line")
      (let ((text (cadr (car zettel-workspace-test-terminal--agent-sends))))
        ;; Assert
        (should (string-match-p "It was interrupted before it exited" text))
        (should (string-match-p "partial line" text))
        (should-not (string-match-p "exit status \\(?:0\\|1\\)" text))))))

(ert-deftest zettel-workspace-test-terminal-finished-large-interrupted-tells-the-agent-to-read ()
  "A large interrupted output names its file and says it was interrupted."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Act
      (let* ((run (zettel-workspace-test-terminal--finish buffer "" (zettel-workspace-test-terminal--words 800)))
             (text (cadr (car zettel-workspace-test-terminal--agent-sends))))
        ;; Assert
        (should (string-match-p "The command was interrupted; read the file" text))
        (delete-file (plist-get run :output))))))

(ert-deftest zettel-workspace-test-terminal-finished-of-a-stale-run-closes-nothing ()
  "A finish naming a run no longer awaited leaves the popup and the run alone."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Arrange
      (zettel-workspace-terminal-run "ws-1" "ls")
      ;; Act
      (with-current-buffer buffer (zettel-workspace-terminal-finished "stale" "0"))
      ;; Assert
      (should (null zettel-workspace-test-terminal--deleted))
      (should (= (hash-table-count zettel-workspace-terminal--runs) 1))
      (should (zettel-workspace-test-terminal--logged :info "elisp.terminal.stale-finish")))))

(ert-deftest zettel-workspace-test-terminal-finished-sends-short-output-inline ()
  "Output under the word limit reaches the agent in the message, and the files go."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Act
      (let ((run (zettel-workspace-test-terminal--finish buffer "0" "hello world\n")))
        ;; Assert
        (should (= (length zettel-workspace-test-terminal--agent-sends) 1))
        (pcase-let ((`(,origin ,text ,ws) (car zettel-workspace-test-terminal--agent-sends)))
          (should (eq origin :command-terminal-output))
          (should (equal ws "ws-1"))
          (should (string-match-p "It succeeded (exit status 0)" text))
          (should (string-match-p "```sh\nls\n```" text))
          (should (string-match-p "Output:\n```\nhello world\n```" text)))
        (should-not (file-exists-p (plist-get run :output)))
        (should-not (file-exists-p (plist-get run :status)))))))

(ert-deftest zettel-workspace-test-terminal-finished-sends-short-failure-output-inline ()
  "A failed command's short output is sent inline, the failure stated."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Act
      (zettel-workspace-test-terminal--finish buffer "2" "boom")
      ;; Assert
      (let ((text (cadr (car zettel-workspace-test-terminal--agent-sends))))
        (should (string-match-p "It failed (exit status 2)" text))
        (should (string-match-p "Output:\n```\nboom\n```" text))))))

(ert-deftest zettel-workspace-test-terminal-finished-with-no-output-says-so ()
  "A command that printed nothing is reported as printing nothing."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Act
      (zettel-workspace-test-terminal--finish buffer "0" "")
      ;; Assert
      (should (string-match-p "It printed no output\\."
                              (cadr (car zettel-workspace-test-terminal--agent-sends)))))))

(ert-deftest zettel-workspace-test-terminal-finished-499-words-is-still-inline ()
  "The boundary below the limit: 499 words go inline."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Act
      (zettel-workspace-test-terminal--finish buffer "0" (zettel-workspace-test-terminal--words 499))
      ;; Assert
      (should (string-match-p "Output:" (cadr (car zettel-workspace-test-terminal--agent-sends)))))))

(ert-deftest zettel-workspace-test-terminal-finished-500-words-goes-by-path-and-says-skip-on-success ()
  "At the limit the output stays in its file; success tells the agent not to read
it."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Act
      (let* ((run (zettel-workspace-test-terminal--finish buffer "0" (zettel-workspace-test-terminal--words 500)))
             (text (cadr (car zettel-workspace-test-terminal--agent-sends))))
        ;; Assert
        (should (file-exists-p (plist-get run :output)))
        (should-not (file-exists-p (plist-get run :status)))
        (should (string-match-p "500 words, [0-9]+ bytes" text))
        (should (string-match-p (regexp-quote (plist-get run :output)) text))
        (should (string-match-p "you do not need to read the file" text))
        (should-not (string-match-p "w250" text))
        (delete-file (plist-get run :output))))))

(ert-deftest zettel-workspace-test-terminal-finished-large-failure-tells-the-agent-to-read ()
  "A large failing output names its file and says to read it."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Act
      (let* ((run (zettel-workspace-test-terminal--finish buffer "1" (zettel-workspace-test-terminal--words 800)))
             (text (cadr (car zettel-workspace-test-terminal--agent-sends))))
        ;; Assert
        (should (string-match-p "It failed (exit status 1)" text))
        (should (string-match-p "read the file to find out why" text))
        (delete-file (plist-get run :output))))))

(ert-deftest zettel-workspace-test-terminal-report-strips-ansi-escapes ()
  "Color escapes in the captured output do not reach the agent."
  (let ((file (make-temp-file "zettel-workspace-test-terminal-")))
    (unwind-protect
        (progn
          (write-region "\e[31mred\e[0m text" nil file nil 'silent)
          ;; Act / Assert
          (should (string-match-p "Output:\n```\nred text\n```"
                                  (car (zettel-workspace-terminal-report "ls" "0" file)))))
      (delete-file file))))

(ert-deftest zettel-workspace-test-terminal-finished-with-an-unreadable-output-logs-and-sends-nothing ()
  "A missing output file is an error in the log, and nothing reaches the agent."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Arrange
      (zettel-workspace-terminal-run "ws-1" "ls")
      (let ((run (gethash buffer zettel-workspace-terminal--runs)))
        (delete-file (plist-get run :output))
        ;; Act
        (with-current-buffer buffer (zettel-workspace-terminal-finished (plist-get run :token) "0"))
        ;; Assert
        (should (null zettel-workspace-test-terminal--agent-sends))
        (should (zettel-workspace-test-terminal--logged :error "elisp.terminal.deliver-failed ws=ws-1"))))))

(ert-deftest zettel-workspace-test-terminal-finished-of-a-stale-run-sends-nothing ()
  "A stale finish does not reach the agent."
  (zettel-workspace-test-terminal--with-buffer buffer
    (zettel-workspace-test-terminal--with-harness (zettel-workspace-test-terminal--toggling buffer)
      ;; Arrange
      (zettel-workspace-terminal-run "ws-1" "ls")
      ;; Act
      (with-current-buffer buffer (zettel-workspace-terminal-finished "stale" "0"))
      ;; Assert
      (should (null zettel-workspace-test-terminal--agent-sends)))))

(ert-deftest zettel-workspace-test-terminal-install-lets-vterm-call-the-finish ()
  "Installing lists the finish function in `vterm-eval-cmds', once."
  (let ((vterm-eval-cmds '(("find-file" find-file))))
    ;; Act
    (zettel-workspace-terminal-install)
    (zettel-workspace-terminal-install)
    ;; Assert
    (should (equal vterm-eval-cmds
                   (list (list "zettel-workspace-terminal-finished" #'zettel-workspace-terminal-finished)
                         '("find-file" find-file))))))

;;; test-terminal.el ends here
