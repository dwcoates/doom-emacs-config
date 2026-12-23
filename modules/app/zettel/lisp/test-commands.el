;;; test-commands.el --- ERT tests for Zettel commands.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-commands.el -f ert-run-tests-batch-and-exit
;;
;; The composer pipeline (`zettel-workspace--send') is stubbed and RECORDS what it
;; was handed, because that is exactly what these tests are about: every
;; canned prompt family composes TEXT and hands it to the one send pipeline
;; under ITS OWN origin.  The origin is the load-bearing assertion -- the
;; vocabulary is closed and durable so a stored turn traces back to the
;; editor situation that caused it, and a family sending the wrong value
;; silently corrupts that record.
;;
;; What is NOT here went with the code: the workspace snapshot and its
;; revival picker, client tab ordering, the interrupt family, and
;; close/kill/nuke (verbs.el owns them, and test-verbs.el covers them).

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(defvar zettel-workspace-roster--tab-numbers)

;;;; ---- Fixtures ----

(defvar zettel-workspace-test-commands--sent nil
  "Submissions the stubbed pipeline received, as (ORIGIN TEXT WS).")

(defmacro zettel-workspace-test-commands--with (&rest body)
  "Run BODY with the composer pipeline stubbed and a current workspace."
  (declare (indent 0))
  `(let ((zettel-workspace-test-commands--sent nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-one"))
               ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () "ws-one"))
               ((symbol-function 'zettel-workspace--send)
                (lambda (origin &optional prompt ws _force)
                  (push (list origin prompt ws) zettel-workspace-test-commands--sent)
                  "key-1"))
               ((symbol-function 'message) (lambda (&rest _) nil)))
       ,@body)))

(defun zettel-workspace-test-commands--origin ()
  "Return the origin of the single recorded submission."
  (nth 0 (car zettel-workspace-test-commands--sent)))

(defun zettel-workspace-test-commands--text ()
  "Return the text of the single recorded submission."
  (nth 1 (car zettel-workspace-test-commands--sent)))

;;;; ---- Every family's own origin ----

(ert-deftest zettel-workspace-test-commands-diff-family-origin ()
  "The diff-analysis family sends `:command-diff-analysis'."
  (zettel-workspace-test-commands--with
    (zettel-workspace-explain-diff-worktree)
    (should (eq (zettel-workspace-test-commands--origin) :command-diff-analysis))))

(ert-deftest zettel-workspace-test-commands-explain-origin ()
  "`zettel-workspace-explain' sends `:command-explain-context'."
  (zettel-workspace-test-commands--with
    (cl-letf (((symbol-function 'zettel-workspace--context-reference) (lambda () "a.el:3")))
      (zettel-workspace-explain)
      (should (eq (zettel-workspace-test-commands--origin) :command-explain-context)))))

(ert-deftest zettel-workspace-test-commands-explain-prompt-origin ()
  "`zettel-workspace-explain-prompt' sends `:command-explain-prompt'."
  (zettel-workspace-test-commands--with
    (cl-letf (((symbol-function 'zettel-workspace--context-reference) (lambda () "a.el:3"))
              ((symbol-function 'read-string) (lambda (&rest _) "why is this here")))
      (zettel-workspace-explain-prompt)
      (should (eq (zettel-workspace-test-commands--origin) :command-explain-prompt)))))

(ert-deftest zettel-workspace-test-commands-update-pr-origin ()
  "`zettel-workspace-update-pr' sends `:command-update-pr'."
  (zettel-workspace-test-commands--with
    (zettel-workspace-update-pr)
    (should (eq (zettel-workspace-test-commands--origin) :command-update-pr))))

(ert-deftest zettel-workspace-test-commands-rebase-origin ()
  "The rebase dispatch sends `:command-rebase'."
  (zettel-workspace-test-commands--with
    (zettel-workspace--rebase-onto-origin-master-callback "ws-one" t "")
    (should (eq (zettel-workspace-test-commands--origin) :command-rebase))))

(ert-deftest zettel-workspace-test-commands-create-or-update-pr-origin ()
  "The PR command sends `:command-create-or-update-pr'."
  (zettel-workspace-test-commands--with
    (cl-letf (((symbol-function 'zettel-workspace--read-input-buffer) (lambda (_ws) "")))
      (zettel-workspace-create-or-update-pr)
      (should (eq (zettel-workspace-test-commands--origin) :command-create-or-update-pr)))))

;;;; ---- Composed text ----

(ert-deftest zettel-workspace-test-commands-diff-text-names-the-scope ()
  "A diff command's text names WHICH changes it means."
  (zettel-workspace-test-commands--with
    (zettel-workspace-explain-diff-staged)
    (should (string-match-p "staged changes" (zettel-workspace-test-commands--text)))))

(ert-deftest zettel-workspace-test-commands-diff-text-carries-the-family-prompt ()
  "A diff command's text carries its family's instruction."
  (zettel-workspace-test-commands--with
    (zettel-workspace-run-lint-head)
    (should (string-match-p (regexp-quote zettel-workspace-run-lint-prompt)
                            (zettel-workspace-test-commands--text)))))

(ert-deftest zettel-workspace-test-commands-branch-scope-uses-the-branch-spec ()
  "The branch scope resolves to `zettel-workspace-branch-diff-spec'."
  (zettel-workspace-test-commands--with
    (zettel-workspace-explain-diff-branch)
    (should (string-match-p (regexp-quote zettel-workspace-branch-diff-spec)
                            (zettel-workspace-test-commands--text)))))

(ert-deftest zettel-workspace-test-commands-update-pr-diff-uses-its-override ()
  "The update-pr-diff family overrides the standard scope wording."
  (zettel-workspace-test-commands--with
    (zettel-workspace-update-pr-diff-worktree)
    (should (string-match-p "Do not consider staged changes"
                            (zettel-workspace-test-commands--text)))))

(ert-deftest zettel-workspace-test-commands-explain-text-carries-the-reference ()
  "The explain command names the context it wants explained."
  (zettel-workspace-test-commands--with
    (cl-letf (((symbol-function 'zettel-workspace--context-reference) (lambda () "a.el:3-9")))
      (zettel-workspace-explain)
      (should (string-match-p "a\\.el:3-9" (zettel-workspace-test-commands--text))))))

(ert-deftest zettel-workspace-test-commands-explain-prompt-empty-sends-nothing ()
  "An empty answer to the explain prompt submits nothing."
  (zettel-workspace-test-commands--with
    (cl-letf (((symbol-function 'zettel-workspace--context-reference) (lambda () "a.el:3"))
              ((symbol-function 'read-string) (lambda (&rest _) "")))
      (zettel-workspace-explain-prompt)
      (should-not zettel-workspace-test-commands--sent))))

;;;; ---- Every family generates every scope ----

(ert-deftest zettel-workspace-test-commands-each-family-defines-every-scope ()
  "The macro generates one command per scope for every family.
Asserted as a table rather than one test per command: the claim is about
the GENERATOR, and thirty-five near-identical tests would assert the same
thing thirty-five times."
  (dolist (family '("explain-diff" "update-pr-diff" "run-tests" "run-lint"
                    "run-all" "test-quality" "test-coverage"))
    (dolist (scope '("worktree" "staged" "uncommitted" "head" "branch"))
      (should (fboundp (intern (format "zettel-workspace-%s-%s" family scope)))))))

;;;; ---- The PR prompt builder ----

(ert-deftest zettel-workspace-test-commands-pr-prompt-carries-every-base-flag ()
  "With nothing excluded the prompt carries the whole base flag list."
  (let ((prompt (zettel-workspace--build-create-or-update-pr-prompt nil)))
    (dolist (flag zettel-workspace-create-or-update-pr-base-flags)
      (should (string-match-p (regexp-quote flag) prompt)))))

(ert-deftest zettel-workspace-test-commands-pr-prompt-drops-an-excluded-flag ()
  "An exclusion removes exactly its own flag."
  (let ((prompt (zettel-workspace--build-create-or-update-pr-prompt '(no-self-certified))))
    (should-not (string-match-p "--self-certified" prompt))
    (should (string-match-p "--add-to-merge-queue" prompt))))

(ert-deftest zettel-workspace-test-commands-pr-prompt-never-waits-for-the-merge ()
  "The prompt enqueues a self-certified PR but never asks the skill to wait.
The merge is learned from the owned pull request's follow instead."
  (let ((prompt (zettel-workspace--build-create-or-update-pr-prompt nil)))
    (should (string-match-p "--self-certified" prompt))
    (should (string-match-p "--add-to-merge-queue" prompt))
    (should-not (string-match-p "--wait-for-merge" prompt))))

(ert-deftest zettel-workspace-test-commands-pr-prompt-names-the-skill ()
  "The prompt invokes the skill it means."
  (should (string-prefix-p "/create-or-update-pr"
                           (zettel-workspace--build-create-or-update-pr-prompt nil))))

(ert-deftest zettel-workspace-test-commands-pr-prompt-refuses-a-malformed-exclusion ()
  "An exclusion symbol not spelled `no-FLAG' is a caller defect."
  (should-error (zettel-workspace--build-create-or-update-pr-prompt '(self-certified))))

(ert-deftest zettel-workspace-test-commands-pr-prompt-refuses-an-unknown-exclusion ()
  "An exclusion matching no base flag is a typo that would silently keep it."
  (should-error (zettel-workspace--build-create-or-update-pr-prompt '(no-nonexistent))))

(ert-deftest zettel-workspace-test-commands-pr-prefixes-the-composer-text ()
  "The composer's current text is prepended to the PR prompt."
  (zettel-workspace-test-commands--with
    (cl-letf (((symbol-function 'zettel-workspace--read-input-buffer)
               (lambda (_ws) "focus on the codec  ")))
      (zettel-workspace-create-or-update-pr)
      (should (string-prefix-p "focus on the codec /create-or-update-pr"
                               (zettel-workspace-test-commands--text))))))

(ert-deftest zettel-workspace-test-commands-pr-paste-inserts-and-sends-nothing ()
  "The paste variant touches no workspace state and contacts nobody."
  (zettel-workspace-test-commands--with
    (with-temp-buffer
      (zettel-workspace-create-or-update-pr-paste)
      (should (string-match-p "`/create-or-update-pr" (buffer-string))))
    (should-not zettel-workspace-test-commands--sent)))

;;;; ---- The rebase fetch gate ----

(ert-deftest zettel-workspace-test-commands-rebase-fetch-failure-sends-nothing ()
  "A failed fetch skips the dispatch: rebasing onto a stale ref is worse."
  (zettel-workspace-test-commands--with
    (zettel-workspace--rebase-onto-origin-master-callback "ws-one" nil "network down")
    (should-not zettel-workspace-test-commands--sent)))

(ert-deftest zettel-workspace-test-commands-rebase-runs-fetch-first ()
  "The command fetches origin before asking the agent to rebase."
  (zettel-workspace-test-commands--with
    (let ((fetched nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-dir) (lambda (_ws) "/tmp/wt"))
                ((symbol-function 'zettel-workspace--async-git)
                 (lambda (_label root args _cb) (setq fetched (list root args)))))
        (zettel-workspace-rebase-onto-origin-master)
        (should (equal fetched '("/tmp/wt" ("fetch" "origin"))))))))

;;;; ---- The release push ----

(defmacro zettel-workspace-test-commands--with-release-push (&rest body)
  "Run BODY with the release push's runner, logs and echo area recorded.
Binds `ran' to the runner's arguments, `logged' to (LEVEL SCOPE TEXT)
records, and `said' to the last echo-area text."
  (declare (indent 0))
  `(let ((ran nil) (logged nil) (said nil)
         (zettel-workspace--config-file "/repo/modules/app/zettel/config.el"))
     (cl-letf (((symbol-function 'zettel-workspace--async-command)
                (lambda (&rest args) (setq ran args)))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (ws fmt &rest args) (push (list :info ws (zettel-workspace-log-site-render fmt args)) logged)))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (ws fmt &rest args) (push (list :error ws (zettel-workspace-log-site-render fmt args)) logged)))
               ((symbol-function 'message)
                (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-push-release-runs-the-script-from-the-module ()
  "The command runs the module's own `bin/push-release.sh' from the module
directory."
  (zettel-workspace-test-commands--with-release-push
    ;; Act
    (zettel-workspace-push-release)
    ;; Assert
    (should (equal ran (list "push-release" "/repo/modules/app/zettel/"
                             '("/repo/modules/app/zettel/bin/push-release.sh")
                             #'zettel-workspace--push-release-callback)))
    (should (equal (car logged)
                   (list :info zettel-workspace--push-release-log-scope
                         "elisp.commands.push-release-start script=/repo/modules/app/zettel/bin/push-release.sh")))))

(ert-deftest zettel-workspace-test-commands-push-release-success-shows-the-verdict ()
  "A pushed release echoes the script's last line and records its output at info."
  (zettel-workspace-test-commands--with-release-push
    ;; Act
    (zettel-workspace--push-release-callback t "To origin\n[push-release] pushed master at 0.157.0\n")
    ;; Assert
    (should (equal said "zettel: [push-release] pushed master at 0.157.0"))
    (should (equal (car (car logged)) :info))
    (should (string-match-p "push-release-complete" (nth 2 (car logged))))))

(ert-deftest zettel-workspace-test-commands-push-release-failure-is-an-error ()
  "A refused push records the whole output at error and echoes the script's
verdict."
  (zettel-workspace-test-commands--with-release-push
    ;; Act
    (zettel-workspace--push-release-callback nil "[pre-push] REFUSED\n[push-release] origin took neither\n")
    ;; Assert
    (should (equal said "zettel: release push failed: [push-release] origin took neither"))
    (should (equal (nth 0 (car logged)) :error))
    (should (equal (nth 1 (car logged)) zettel-workspace--push-release-log-scope))
    (should (string-match-p "push-release-failed output=.*REFUSED" (nth 2 (car logged))))))

(ert-deftest zettel-workspace-test-commands-push-release-failure-without-output ()
  "A script killed before it printed still reports its failure."
  (zettel-workspace-test-commands--with-release-push
    ;; Act
    (zettel-workspace--push-release-callback nil "")
    ;; Assert
    (should (equal said "zettel: release push failed: the script printed nothing"))
    (should (equal (car (car logged)) :error))))

;;;; ---- File references ----

(ert-deftest zettel-workspace-test-commands-file-ref-without-a-region ()
  "Without a region the reference is file:line."
  (zettel-workspace-test--with-clean-state
    (with-temp-buffer
      (insert "one\ntwo\nthree\n")
      (goto-char (point-min))
      (forward-line 1)
      (cl-letf (((symbol-function 'zettel-workspace--buffer-relative-path) (lambda () "a.el"))
                ((symbol-function 'use-region-p) (lambda () nil)))
        (should (equal (zettel-workspace--format-file-ref) "a.el:2"))))))

(ert-deftest zettel-workspace-test-commands-file-ref-with-a-region ()
  "With a region the reference is file:start-end."
  (zettel-workspace-test--with-clean-state
    (with-temp-buffer
      (insert "one\ntwo\nthree\nfour\n")
      (cl-letf (((symbol-function 'zettel-workspace--buffer-relative-path) (lambda () "a.el"))
                ((symbol-function 'use-region-p) (lambda () t))
                ((symbol-function 'region-beginning) (lambda () (point-min)))
                ((symbol-function 'region-end) (lambda () (point-max)))
                ((symbol-function 'deactivate-mark) (lambda (&rest _) nil)))
        (should (equal (zettel-workspace--format-file-ref) "a.el:1-5"))))))

(ert-deftest zettel-workspace-test-commands-relative-path-refuses-a-non-file-buffer ()
  "A buffer visiting no file has no reference to format."
  (zettel-workspace-test-commands--with
    (with-temp-buffer
      (should-error (zettel-workspace--buffer-relative-path) :type 'user-error))))

(ert-deftest zettel-workspace-test-commands-copy-reference-kills-the-ref ()
  "Copying puts the reference on the kill ring."
  (zettel-workspace-test-commands--with
    (cl-letf (((symbol-function 'zettel-workspace--format-file-ref) (lambda () "a.el:7")))
      (let ((kill-ring nil))
        (zettel-workspace-copy-reference)
        (should (equal (current-kill 0) "a.el:7"))))))

(ert-deftest zettel-workspace-test-commands-copy-workspace-name-kills-the-name ()
  "Copying the workspace name puts it on the kill ring."
  (zettel-workspace-test-commands--with
    (let ((kill-ring nil))
      (zettel-workspace-copy-workspace-name)
      (should (equal (current-kill 0) "ws-one")))))

(ert-deftest zettel-workspace-test-commands-copy-workspace-name-refuses-without-one ()
  "Outside a workspace there is no name to copy."
  (zettel-workspace-test-commands--with
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil)))
      (should-error (zettel-workspace-copy-workspace-name) :type 'user-error))))

;;;; ---- Opening code through the shared popup ----

(ert-deftest zettel-workspace-test-commands-link-code-uses-the-shared-popup ()
  "Every open-a-file affordance goes through the ONE popup subroutine.
Divergence between its call sites is a defect by ruling, which is why
this site has no display logic of its own to test."
  (zettel-workspace-test-commands--with
    (let ((opened nil))
      (cl-letf (((symbol-function 'zettel-workspace-popup-open)
                 (lambda (path &optional line) (setq opened (list path line)) 'buf)))
        (zettel-workspace-link-code "/tmp/a.el" 12)
        (should (equal opened '("/tmp/a.el" 12)))))))

(ert-deftest zettel-workspace-test-commands-link-code-expands-the-path ()
  "The path is expanded, so a caller may pass a relative one."
  (zettel-workspace-test-commands--with
    (let ((opened nil))
      (cl-letf (((symbol-function 'zettel-workspace-popup-open)
                 (lambda (path &optional _line) (setq opened path) 'buf)))
        (zettel-workspace-link-code "a.el" 1)
        (should (file-name-absolute-p opened))))))

(ert-deftest zettel-workspace-test-commands-link-code-adopts-into-a-workspace ()
  "With a workspace given, the buffer joins that workspace's perspective."
  (zettel-workspace-test-commands--with
    (let ((adopted nil))
      (cl-letf (((symbol-function 'zettel-workspace-popup-open) (lambda (&rest _) 'buf))
                ((symbol-function 'zettel-workspace--ws-resolve-persp) (lambda (_ws) 'persp))
                ((symbol-function 'zettel-workspace--ws-add-buffer)
                 (lambda (buf persp &optional _nd) (setq adopted (list buf persp)))))
        (zettel-workspace-link-code "/tmp/a.el" 1 nil "ws-two")
        (should (equal adopted '(buf persp)))))))

;;;; ---- Onboarding a directory ----

(ert-deftest zettel-workspace-test-commands-add-project-registers-the-dir ()
  "Onboarding a directory REGISTERS it: the daemon mints the identity."
  (zettel-workspace-test-commands--with
    (let ((registered nil))
      (cl-letf (((symbol-function 'file-directory-p) (lambda (_d) t))
                ((symbol-function 'zettel-workspace--ws-register-project) (lambda (_d) nil))
                ((symbol-function 'zettel-workspace-link-primary) (lambda () 'conn))
                ((symbol-function 'zettel-workspace-host-register)
                 (lambda (conn dir on-done &optional _workspace _on-refused)
                   (setq registered (list conn dir))
                   (funcall on-done '(:id "new-id" :dir "/tmp/proj/"))))
                ((symbol-function 'zettel-workspace-switch-to-project) (lambda (_p) nil)))
        (zettel-workspace-add-project-workspace "/tmp/proj")
        (should (equal registered '(conn "/tmp/proj/")))))))

(ert-deftest zettel-workspace-test-commands-add-project-refuses-a-non-directory ()
  "A path that is not a directory is not a workspace."
  (zettel-workspace-test-commands--with
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_d) nil)))
      (should-error (zettel-workspace-add-project-workspace "/tmp/not-a-dir")
                    :type 'user-error))))

(defmacro zettel-workspace-test-commands--registering (answer &rest body)
  "Run BODY with `zettel-workspace-add-project-workspace' answered by ANSWER.
ANSWER is the ref `zettel-workspace-host-register' hands its callback, or nil
for a register the daemon refused."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (cl-letf (((symbol-function 'file-directory-p) (lambda (_d) t))
               ;; The register's landing waits for the roster to give the
               ;; minted ref a tab, so these tests deliver that arrival
               ;; themselves (`zettel-workspace-test-commands--tab-arrives').
               ((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
               ((symbol-function 'zettel-workspace--ws-register-project) (lambda (_d) nil))
               ((symbol-function 'zettel-workspace-link-primary) (lambda () 'conn))
               ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "elsewhere"))
               ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () "elsewhere"))
               ((symbol-function 'run-at-time) (lambda (&rest _) nil))
               ((symbol-function 'message) (lambda (&rest _) nil))
               ((symbol-function 'zettel-workspace-host-register)
                (lambda (_conn _dir on-done &optional _workspace _on-refused)
                  (funcall on-done ,answer))))
       ,@body)))

(defun zettel-workspace-test-commands--tab-arrives (id name)
  "Deliver the roster arrival that gives the minted ID a tab called NAME.
A minted ref is the daemon's ANSWER; the workspace itself reaches Emacs
on the roster stream, and the landing waits for it
\(`zettel-workspace-verbs--pending-landing-fire')."
  (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id)
             (lambda (want) (and (equal want id) name))))
    (zettel-workspace-verbs--pending-landing-fire)))

(ert-deftest zettel-workspace-test-commands-add-project-arms-the-registered-panels ()
  "Registering a directory arms the minted workspace to SHOW ITSELF.
The switch waits for the answer, so by the time it runs the directory IS
a workspace and the landing arm is no longer a no-op."
  ;; Arrange
  (zettel-workspace-test-commands--registering (list :id "new-id" :dir "/tmp/proj/")
    (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir)
               (lambda (dir) (and (equal dir "/tmp/proj/") "registered")))
              ((symbol-function 'zettel-workspace--ws-switch-project) (lambda (_p) nil)))
      ;; Act
      (zettel-workspace-add-project-workspace "/tmp/proj")
      (zettel-workspace-test-commands--tab-arrives "new-id" "registered")
      ;; Assert
      (should (zettel-workspace--ws-get "registered" :pending-show-panels)))))

(ert-deftest zettel-workspace-test-commands-add-project-arms-nothing-before-the-tab ()
  "A register whose tab has not reached the roster arms NOTHING yet.
The directory is not a workspace until the roster opens its tab, so an
arm attempted here would be the no-op that left the user on magit."
  ;; Arrange
  (zettel-workspace-test-commands--registering (list :id "new-id" :dir "/tmp/proj/")
    (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir)
               (lambda (dir) (and (equal dir "/tmp/proj/") "registered")))
              ((symbol-function 'zettel-workspace--ws-switch-project) (lambda (_p) nil)))
      ;; Act
      (zettel-workspace-add-project-workspace "/tmp/proj")
      ;; Assert
      (should-not (zettel-workspace--ws-get "registered" :pending-show-panels)))))

(ert-deftest zettel-workspace-test-commands-add-project-lands-on-the-panel-not-magit ()
  "A registered workspace comes up on its own panel, never on magit status.
The recorded switch runs the real landing policy, so a magit status
opened over the new workspace's panel shows up here as a magit call."
  ;; Arrange
  (zettel-workspace-test-commands--registering (list :id "new-id" :dir "/tmp/proj/")
    (let (magit-dirs)
      (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir)
                 (lambda (dir) (and (equal dir "/tmp/proj/") "registered")))
                ((symbol-function 'doom-real-buffer-list) (lambda (&optional _b) nil))
                ((symbol-function 'zettel-workspace--magit-status-same-window)
                 (lambda (dir) (push dir magit-dirs)))
                ((symbol-function 'zettel-workspace--ws-switch-project)
                 (lambda (dir) (zettel-workspace--ws-switch-project-display dir))))
        ;; Act
        (zettel-workspace-add-project-workspace "/tmp/proj")
        (zettel-workspace-test-commands--tab-arrives "new-id" "registered")
        ;; Assert
        (should-not magit-dirs)))))

(ert-deftest zettel-workspace-test-commands-add-project-claims-its-arrival-as-registered ()
  "Registering a directory leaves `registered\=' for the tab about to arrive.
Opening a workspace opens its panels, whichever verb opened it (owner
ruling, 2026-09-13, item 6), and the roster row is where that happens."
  ;; Arrange
  (zettel-workspace-test-commands--registering (list :id "new-id" :dir "/tmp/proj/")
    (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir)
               (lambda (dir) (and (equal dir "/tmp/proj/") "registered")))
              ((symbol-function 'zettel-workspace--ws-switch-project) (lambda (_p) nil)))
      ;; Act
      (zettel-workspace-add-project-workspace "/tmp/proj")
      ;; Assert
      (should (equal (zettel-workspace--panels-take-arrival-reason "new-id") "registered")))))

(ert-deftest zettel-workspace-test-commands-add-project-switched-away-from-arms-nothing ()
  "A register the user switched away from in Emacs does not land on arrival."
  ;; Arrange
  (zettel-workspace-test-commands--registering (list :id "new-id" :dir "/tmp/proj/")
    (let ((zettel-workspace-host--editor-switches 0)
          (landed nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir)
                 (lambda (dir) (and (equal dir "/tmp/proj/") "registered")))
                ((symbol-function 'zettel-workspace-switch-to-project)
                 (lambda (dir) (setq landed dir))))
        (zettel-workspace-add-project-workspace "/tmp/proj")
        (setq zettel-workspace-host--editor-switches 1)
        ;; Act
        (zettel-workspace-test-commands--tab-arrives "new-id" "registered")
        ;; Assert
        (should-not landed)))))

(ert-deftest zettel-workspace-test-commands-add-project-refused-arms-nothing ()
  "A register the daemon REFUSED moves the user nowhere.
There is no workspace to come up on, so nothing is switched to and
nothing is armed."
  ;; Arrange
  (zettel-workspace-test-commands--registering nil
    (let (switched)
      (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_dir) "registered"))
                ((symbol-function 'zettel-workspace--ws-switch-project)
                 (lambda (dir) (push dir switched))))
        ;; Act
        (zettel-workspace-add-project-workspace "/tmp/proj")
        ;; Assert
        (should-not switched)
        (should-not (zettel-workspace--ws-get "registered" :pending-show-panels))))))

(defun zettel-workspace-test-commands--registering-phases (answer)
  "Return the progress phases `zettel-workspace-add-project-workspace' reported.
ANSWER is the ref the register answered with, or nil for a refusal."
  (let (phases)
    (cl-letf (((symbol-function 'zettel-workspace-workspace-progress-report)
               (lambda (kind phase &rest _) (push (cons kind phase) phases))))
      (zettel-workspace-test-commands--registering answer
        (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_dir) nil))
                  ((symbol-function 'zettel-workspace-verbs-select-minted) (lambda (_ref _dispatched-at) nil)))
          (zettel-workspace-add-project-workspace "/tmp/proj"))))
    (nreverse phases)))

(ert-deftest zettel-workspace-test-commands-add-project-reports-the-request-leaving ()
  "The gesture leaves a mark before the daemon has answered anything."
  ;; Arrange / Act.
  (let ((phases (zettel-workspace-test-commands--registering-phases
                 '(:id "minted" :dir "/tmp/proj"))))
    ;; Assert.
    (should (equal (car phases) '(:register . :requested)))))

(ert-deftest zettel-workspace-test-commands-add-project-reports-its-completion ()
  "A register the daemon accepted says so, not only in the log."
  ;; Arrange / Act.
  (let ((phases (zettel-workspace-test-commands--registering-phases
                 '(:id "minted" :dir "/tmp/proj"))))
    ;; Assert.
    (should (member '(:register . :completed) phases))))

(ert-deftest zettel-workspace-test-commands-add-project-reports-a-refusal-loudly ()
  "A register that did not land is SAID, not merely logged: a silent refusal
is indistinguishable from a success that did not move the user."
  ;; Arrange / Act.
  (let ((phases (zettel-workspace-test-commands--registering-phases nil)))
    ;; Assert.
    (should (member '(:register . :failed) phases))))

(defun zettel-workspace-test-commands--refused-sentence (refusal)
  "Return the :failed sentence `zettel-workspace-add-project-workspace' reported
when the daemon answered the register with REFUSAL, a decoded error."
  (let (sentence)
    (zettel-workspace-test--with-clean-state
      (cl-letf (((symbol-function 'file-directory-p) (lambda (_d) t))
                ((symbol-function 'zettel-workspace--ws-register-project) (lambda (_d) nil))
                ((symbol-function 'zettel-workspace-link-primary) (lambda () 'conn))
                ((symbol-function 'message) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace-workspace-progress-report)
                 (lambda (kind phase &optional detail)
                   (when (and (eq kind :register) (eq phase :failed))
                     (setq sentence detail))))
                ((symbol-function 'zettel-workspace-host-register)
                 (lambda (_conn _dir _on-done &optional _workspace on-refused)
                   (funcall on-refused refusal))))
        (zettel-workspace-add-project-workspace "/tmp/proj")))
    sentence))

(ert-deftest zettel-workspace-test-commands-add-project-says-a-temporary-folder-refusal ()
  "A register refused for a temporary folder says which folder and why."
  ;; Arrange / Act.
  (let ((sentence (zettel-workspace-test-commands--refused-sentence
                   '(:cause (:arm :inside-temporary-directory
                             :value (:dir "/private/tmp/proj" :temporary-root "/private/tmp"))))))
    ;; Assert.
    (should (equal sentence "/private/tmp/proj is inside the temporary directory /private/tmp; Zettel does not register temporary folders"))))

(ert-deftest zettel-workspace-test-commands-add-project-says-a-not-a-worktree-refusal ()
  "A register refused because the directory is no worktree says so."
  ;; Arrange / Act.
  (let ((sentence (zettel-workspace-test-commands--refused-sentence
                   '(:cause (:arm :not-a-worktree :value nil)))))
    ;; Assert.
    (should (equal sentence "/tmp/proj/ is not a git worktree"))))

(ert-deftest zettel-workspace-test-commands-add-project-claims-no-completion-on-a-refusal ()
  "A refused register never claims the workspace was registered."
  ;; Arrange / Act.
  (let ((phases (zettel-workspace-test-commands--registering-phases nil)))
    ;; Assert.
    (should-not (member '(:register . :completed) phases))))

;;;; ---- Navigation over roster order ----

(defun zettel-workspace-test-commands--row (name id at-ms &optional closed updated-ms)
  "Return a decoded roster row for NAME carrying the last-selected AT-MS.
UPDATED-MS is its update recency (`RosterRowLastUpdated'), defaulting to
AT-MS, or 0 when neither is given: every row states one."
  (list :workspace (list :workspace (list :id id :dir (concat "/tmp/" name)))
        :attention nil
        :last-selected (when at-ms (list :at-ms at-ms))
        :last-updated (list :at-ms (or updated-ms at-ms 0))
        :name (list :text name)
        :status (list :arm :ready :value nil)
        :current (list :current nil)
        :when '(:arm :no-turn-running :value nil)
        :detail (list :branch nil :parent-branch nil :summary nil)
        :finished (list :finished (and closed t))))

(defun zettel-workspace-test-commands--roster (rows &optional backlogged merged)
  "Return a decoded roster carrying ROWS: the open ones in one repo space.
The space's lead is the repository's main workspace: the open row of ROWS
whose directory is the repository's
(`zettel-workspace-test-commands--main-row'),
else one never selected, named `main (repo)' and offered as its
repository, `repo'.  A closed one of ROWS is listed in
the closed stream, as the daemon lists it.  BACKLOGGED is the backlog's
rows.  MERGED are merged rows, which no stream carries: the Recently
Merged summary only counts them, and their rows are paged
(`zettel-workspace-test-commands--with-merged-pages')."
  (let* ((open (seq-remove #'zettel-workspace-roster-row-finished-p rows))
         (closed (seq-filter #'zettel-workspace-roster-row-finished-p rows))
         (main (seq-find (lambda (row) (equal (plist-get (zettel-workspace-roster-row-ref row) :dir) "/tmp"))
                         open))
         (lead (or main (zettel-workspace-test-commands--main-row "id-repo-main" nil))))
    (list :repository
          (list :spaces (zettel-workspace-test--number-tabs
                         (list (zettel-workspace-test--repository-space
                                lead "repo" (list :id "r" :dir "/tmp")
                                (zettel-workspace-test--open-rows (remq main open))))))
          :backlog (list :header (list :label (list :text "Backlog"))
                        :backlog-rows (zettel-workspace-test--backlog-rows backlogged))
          :recently-merged (list :header (list :label (list :text "m")
                                               :count (list :workspaces (length merged)))
                                 :groups (and merged
                                              (list (list :header (list :label (list :text "repo"))
                                                          :summary (list :count (list :merges (length merged))))))
                                 :merged-revision (list :revision 1))
          :finished (zettel-workspace-test--finished-rows closed)
          :current nil)))

(defun zettel-workspace-test-commands--closed-row (name by at-ms &optional selected-ms)
  "Return a decoded FINISHED roster row for NAME, finished BY (an arm) at AT-MS.
BY nil is a finish that predates the daemon's record: no `finish'.
SELECTED-MS is its last-selected instant, 100 when not given."
  (append (list :finish (and by (list :at-ms at-ms :by (list :arm by :value nil))))
          (zettel-workspace-test-commands--row name (concat "id-" name) (or selected-ms 100) t at-ms)))

(defun zettel-workspace-test-commands--merged-row (name at-ms &optional selected-ms)
  "Return a decoded merged roster row for NAME, landed at AT-MS.
SELECTED-MS is its last-selected instant, 100 when not given."
  (let ((row (zettel-workspace-test-commands--row name (concat "id-" name) (or selected-ms 100) t at-ms)))
    (plist-put row :status '(:arm :merged :value nil))
    (plist-put row :when (list :arm :merged :value (list :at-ms at-ms)))))

(defvar zettel-workspace-test-commands--reaches-read nil
  "The reach of each merged request the switcher sent the daemon, oldest first.")

(defun zettel-workspace-test-commands--merged-answer (merged request)
  "Return the daemon\='s answer to merged REQUEST over MERGED rows.
Most recently merged first, as `ListMergedWorkspaces' orders them, ten to
a page: the rows of every page REQUEST\='s reach names from its page, a
`more' answer when rows follow them and the last otherwise."
  (let* ((sorted (sort (copy-sequence merged)
                       (lambda (a b) (> (zettel-workspace-roster-row-merged-at a)
                                        (zettel-workspace-roster-row-merged-at b)))))
         (reach (plist-get request :reach))
         (start (min (length sorted) (* 10 (plist-get request :page))))
         (end (if (eq (plist-get reach :arm) :pages)
                  (min (length sorted) (+ start (* 10 (plist-get reach :value))))
                (length sorted)))
         (omitted (- (length sorted) end)))
    (zettel-workspace-test--merged-answer 1 (seq-subseq sorted start end)
                                    (and (> omitted 0) omitted))))

(defmacro zettel-workspace-test-commands--with-merged-pages (merged &rest body)
  "Run BODY with the daemon answering MERGED, and no link to stand up.
Each request\='s reach is recorded in
`zettel-workspace-test-commands--reaches-read', emptied first, which a test
reading it binds around the run."
  (declare (indent 1))
  `(let ((merged ,merged))
     (setq zettel-workspace-test-commands--reaches-read nil)
     (cl-letf (((symbol-function 'zettel-workspace-verbs--conn) (lambda (&optional _ws) 'conn))
               ((symbol-function 'zettel-workspace-rpc-list-merged-workspaces-sync)
                (lambda (_conn request &optional _timeout)
                  (setq zettel-workspace-test-commands--reaches-read
                        (append zettel-workspace-test-commands--reaches-read
                                (list (plist-get request :reach))))
                  (zettel-workspace-test-commands--merged-answer merged request))))
       ,@body)))

(defun zettel-workspace-test-commands--history-ms (history ws)
  "Return the interaction instant HISTORY gives WS, or nil.
HISTORY names workspaces the user interacted with, most recent first, so
each takes an instant newer than every later one and than any row\='s own."
  (let ((place (cl-position ws history :test #'equal)))
    (and place (- most-positive-fixnum place))))

(defmacro zettel-workspace-test-commands--with-rows (rows history &rest body)
  "Run BODY over a roster of ROWS, with HISTORY the workspaces the user
interacted with most recently, newest first.  Each row\='s name is its
workspace, and a workspace HISTORY does not name takes its row\='s own
`:last-interacted' instant, as the roster\='s own lookup would."
  (declare (indent 2))
  `(let* ((rows ,rows)
          (zettel-workspace-roster-view (zettel-workspace-test-commands--roster rows))
          (history ,history))
     (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id)
                (lambda (id)
                  (cl-loop for row in rows
                           when (equal (plist-get (plist-get (plist-get row :workspace) :workspace) :id) id)
                           return (plist-get (plist-get row :name) :text))))
               ((symbol-function 'zettel-workspace-roster-last-interacted-ms)
                (lambda (ws)
                  (or (zettel-workspace-test-commands--history-ms history ws)
                      (cl-loop for row in rows
                               when (equal (plist-get (plist-get row :name) :text) ws)
                               return (plist-get (plist-get row :last-interacted) :at-ms))))))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-recent-names-order-by-the-durable-instant ()
  "Recency is the roster's durable interaction instant, so a fresh Emacs
still knows the order."
  (zettel-workspace-test-commands--with-rows
      (list (plist-put (zettel-workspace-test-commands--row "old" "id-old" 100) :last-interacted '(:at-ms 100))
            (plist-put (zettel-workspace-test-commands--row "new" "id-new" 900) :last-interacted '(:at-ms 900)))
      nil
    (should (equal (zettel-workspace--roster-recent-names) '("new" "old")))))

(ert-deftest zettel-workspace-test-commands-recent-names-put-session-history-first ()
  "This session's switches come before the durable instant: the same
order a close lands by."
  (zettel-workspace-test-commands--with-rows
      (list (zettel-workspace-test-commands--row "old" "id-old" 100)
            (zettel-workspace-test-commands--row "new" "id-new" 900))
      '("old")
    (should (equal (zettel-workspace--roster-recent-names) '("old" "new")))))

(ert-deftest zettel-workspace-test-commands-recent-names-skip-closed-rows ()
  "A closed workspace is not somewhere to switch to."
  (zettel-workspace-test-commands--with-rows
      (list (zettel-workspace-test-commands--row "open" "id-open" 100)
            (zettel-workspace-test-commands--row "shut" "id-shut" 900 t))
      nil
    (should (equal (zettel-workspace--roster-recent-names) '("open")))))

(ert-deftest zettel-workspace-test-commands-recent-names-sink-the-never-selected ()
  "A workspace never interacted with sorts last rather than being dropped."
  (zettel-workspace-test-commands--with-rows
      (list (zettel-workspace-test-commands--row "never" "id-never" nil)
            (plist-put (zettel-workspace-test-commands--row "seen" "id-seen" 500) :last-interacted '(:at-ms 500)))
      nil
    (should (equal (zettel-workspace--roster-recent-names) '("seen" "never")))))

(ert-deftest zettel-workspace-test-commands-open-most-recent-skips-the-current ()
  "The command lands somewhere else: switching to where you are is a no-op."
  (let ((zettel-workspace--opened-recent-cycle nil)
        (switched nil))
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "here"))
              ((symbol-function 'zettel-workspace--roster-recent-names)
               (lambda () '("here" "there")))
              ((symbol-function 'zettel-workspace-host-request-switch)
               (lambda (ws _trigger) (setq switched ws)))
              ((symbol-function 'message) (lambda (&rest _) nil)))
      (zettel-workspace-open-most-recent-workspace)
      (should (equal switched "there")))))

(ert-deftest zettel-workspace-test-commands-open-most-recent-walks-the-cycle ()
  "Each call lands on a different workspace."
  (let ((zettel-workspace--opened-recent-cycle nil)
        (visited nil))
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "here"))
              ((symbol-function 'zettel-workspace--roster-recent-names)
               (lambda () '("a" "b")))
              ((symbol-function 'zettel-workspace-host-request-switch)
               (lambda (ws _trigger) (push ws visited)))
              ((symbol-function 'message) (lambda (&rest _) nil)))
      (zettel-workspace-open-most-recent-workspace)
      (zettel-workspace-open-most-recent-workspace)
      (should (equal (reverse visited) '("a" "b"))))))

(ert-deftest zettel-workspace-test-commands-open-most-recent-resets-when-exhausted ()
  "When every candidate has been visited the cycle resets."
  (let ((zettel-workspace--opened-recent-cycle '("a"))
        (switched nil))
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "here"))
              ((symbol-function 'zettel-workspace--roster-recent-names) (lambda () '("a")))
              ((symbol-function 'zettel-workspace-host-request-switch)
               (lambda (ws _trigger) (setq switched ws)))
              ((symbol-function 'message) (lambda (&rest _) nil)))
      (zettel-workspace-open-most-recent-workspace)
      (should-not switched)
      (should-not zettel-workspace--opened-recent-cycle))))

;;;; ---- The log target every recency jump shares ----

(ert-deftest zettel-workspace-test-commands-gesture-log-ws-is-the-shown-log-name ()
  "A gesture from a workspace logs under that workspace's own log name."
  (cl-letf (((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) (concat "log-" ws))))
    (should (equal (zettel-workspace--gesture-log-ws "here" "probe") "log-here"))))

(ert-deftest zettel-workspace-test-commands-gesture-log-ws-from-a-placeholder-names-the-gesture ()
  "A gesture from a placeholder logs under a context naming the gesture."
  (cl-letf (((symbol-function 'zettel-workspace--ws-log-name) (lambda (_) nil)))
    (should (equal (zettel-workspace--gesture-log-ws nil "probe")
                   '(:zettel-workspace-context "a probe from a placeholder names no workspace")))))

(ert-deftest zettel-workspace-test-commands-navigation-gestures-share-the-gesture-log-ws ()
  "Every navigation gesture names its log target through
`zettel-workspace--gesture-log-ws'."
  ;; Arrange
  (let ((gestures nil))
    (cl-letf (((symbol-function 'zettel-workspace--gesture-log-ws)
               (lambda (_shown gesture) (push gesture gestures) "log"))
              ((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () '("a" "b")))
              ((symbol-function 'zettel-workspace-roster-tab-order) (lambda () '("a" "b")))
              ((symbol-function 'zettel-workspace-roster-selection-recency-order) (lambda (names &optional _instant-fn) names))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "a"))
              ((symbol-function 'zettel-workspace-host-pending-selection) (lambda () nil))
              ((symbol-function 'zettel-workspace-host-request-switch) (lambda (&rest _) t))
              ((symbol-function 'zettel-workspace--recency-entries) (lambda () nil))
              ((symbol-function 'zettel-workspace-roster-unmerged-entries) (lambda () nil))
              ((symbol-function 'zettel-workspace--recent-workspace-and-thread-names) (lambda (&optional _e) '("a" "b")))
              ((symbol-function 'zettel-workspace--emit-info) #'ignore)
              ((symbol-function 'message) #'ignore))
      ;; Act
      (zettel-workspace-switch-right)
      (zettel-workspace-switch-older)
      (zettel-workspace-switch-to-previous-workspace)
      (zettel-workspace--act-on-tab-slot 2 "swap" #'ignore)
      ;; Assert
      (should (equal (reverse gestures) '("cycle" "recency-walk" "jump" "swap"))))))

(ert-deftest zettel-workspace-test-commands-jump-log-ws-is-the-shown-log-name ()
  "A jump from a workspace logs under that workspace's log name."
  (cl-letf (((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) (concat "log-" ws))))
    (should (equal (zettel-workspace--jump-log-ws "here") "log-here"))))

(ert-deftest zettel-workspace-test-commands-jump-log-ws-from-a-placeholder-names-the-context ()
  "A jump from a placeholder, which has no log name, logs under its context."
  (cl-letf (((symbol-function 'zettel-workspace--ws-log-name) (lambda (_ws) nil)))
    (should (equal (zettel-workspace--jump-log-ws nil)
                   '(:zettel-workspace-context "a jump from a placeholder names no workspace")))))

(ert-deftest zettel-workspace-test-commands-recency-jumps-share-the-jump-log-ws ()
  "Both recency jumps take their log target from `zettel-workspace--jump-log-ws'."
  (dolist (cmd '(zettel-workspace-switch-to-previous-workspace
                 zettel-workspace-switch-to-last-finished-workspace))
    (let ((used nil))
      (cl-letf (((symbol-function 'zettel-workspace--jump-log-ws)
                 (lambda (_shown) (setq used t) "log"))
                ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "here"))
                ((symbol-function 'zettel-workspace--recency-entries) (lambda () nil))
                ((symbol-function 'zettel-workspace--recent-workspace-and-thread-names) (lambda (&optional _e) '("here")))
                ((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () '("here")))
                ((symbol-function 'zettel-workspace-roster-last-finished-name) #'ignore)
                ((symbol-function 'zettel-workspace--emit-info) #'ignore)
                ((symbol-function 'message) #'ignore))
        (funcall cmd)
        (should used)))))

;;;; ---- The jump back to the previously selected workspace ----

(defmacro zettel-workspace-test-commands--with-previous (shown recent &rest body)
  "Run BODY standing on SHOWN with RECENT as the selection-recency order.
Binds `switched' to the requested target and `logged' to the log lines."
  (declare (indent 2))
  `(let ((switched nil) (logged nil) (said nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,shown))
               ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
               ((symbol-function 'zettel-workspace--recency-entries) (lambda () nil))
               ((symbol-function 'zettel-workspace--recent-workspace-and-thread-names) (lambda (&optional _e) ,recent))
               ((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-into logged))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (ws trigger) (setq switched (cons ws trigger))))
               ((symbol-function 'message)
                (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-previous-requests-the-most-recent-other ()
  "The jump requests the most recently selected workspace other than the shown one."
  (zettel-workspace-test-commands--with-previous "here" '("here" "a" "b")
    (zettel-workspace-switch-to-previous-workspace)
    (should (equal switched '("a" . previous)))))

(ert-deftest zettel-workspace-test-commands-previous-skips-the-shown-workspace-anywhere-in-the-order ()
  "The shown workspace is never the target, even when the order does not lead with
it."
  (zettel-workspace-test-commands--with-previous "here" '("a" "here" "b")
    (zettel-workspace-switch-to-previous-workspace)
    (should (equal switched '("a" . previous)))))

(ert-deftest zettel-workspace-test-commands-previous-logs-the-switch ()
  "A jump records where it went from and where to."
  (zettel-workspace-test-commands--with-previous "here" '("here" "a")
    (zettel-workspace-switch-to-previous-workspace)
    (should (member "elisp.commands.previous from=here target=a" logged))))

(ert-deftest zettel-workspace-test-commands-previous-without-another-workspace-is-a-logged-no-op ()
  "No other open workspace requests nothing, tells the user, and says so in the
log."
  (zettel-workspace-test-commands--with-previous "here" '("here")
    (zettel-workspace-switch-to-previous-workspace)
    (should-not switched)
    (should (equal said "[zettel] No previous workspace or thread to switch to"))
    (should (member "elisp.commands.previous-none from=here" logged))))

(defmacro zettel-workspace-test-commands--with-roster (history rows threads &rest body)
  "Run BODY over a roster of open ROWS and open THREADS, with HISTORY the
workspaces and threads the user interacted with, newest first.
ROWS are workspace ids, each opened under its own name; THREADS are the
ids of thread rows, each opened under its own name unless it is a cons
`(ID . nil)', a thread Emacs has not opened yet.  Binds `shown' to the
workspace the frame stands on (nil) and `requests' to the switches asked
for, each landing as an activation."
  (declare (indent 3))
  `(let ((history ,history)
         (zettel-workspace--recency-walk-landing nil)
         (zettel-workspace--recency-walk-origin nil)
         (shown nil) (requests nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () shown))
               ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
               ((symbol-function 'zettel-workspace--ws-known-p) (lambda (_ws) nil))
               ((symbol-function 'zettel-workspace-verbs--all-rows) (lambda () ,rows))
               ((symbol-function 'zettel-workspace--recency-entries)
                (lambda ()
                  (mapcar (lambda (row) (list :name row :ref (list :id row) :section :repository))
                          ,rows)))
               ((symbol-function 'zettel-workspace-roster-unmerged-entries)
                (lambda () (zettel-workspace--recency-entries)))
               ((symbol-function 'zettel-workspace-roster-row-finished-p) (lambda (_row) nil))
               ((symbol-function 'zettel-workspace-roster-row-ref) (lambda (row) (list :id row)))
               ((symbol-function 'zettel-workspace-roster-last-interacted-ms)
                (lambda (ws) (zettel-workspace-test-commands--history-ms history ws)))
               ((symbol-function 'zettel-workspace-roster-threads)
                (lambda (&optional _roster)
                  (mapcar (lambda (thread)
                            (list :thread (list :id (if (consp thread) (car thread) thread))))
                          ,threads)))
               ((symbol-function 'zettel-workspace--ws-by-ref-id)
                (lambda (id)
                  (and (not (member id (mapcar #'car (cl-remove-if-not #'consp ,threads))))
                       id)))
               ((symbol-function 'zettel-workspace--emit-info) #'ignore)
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (ws _trigger)
                  (push ws requests)
                  (setq shown ws)
                  (zettel-workspace--record-workspace-history))))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-previous-toggles-with-the-recorded-history ()
  "A switch by ANY means feeds the history, so two presses come back where they
began."
  (zettel-workspace-test-commands--with-roster '("b" "a") '("a" "b") nil
    (setq shown "b")
    (zettel-workspace-switch-to-previous-workspace)
    (zettel-workspace-switch-to-previous-workspace)
    (should (equal (nreverse requests) '("a" "b")))))

(ert-deftest zettel-workspace-test-commands-previous-goes-back-to-a-thread-looked-at-last ()
  "From a workspace, `SPC TAB TAB' goes back to the chat thread selected before it."
  (zettel-workspace-test-commands--with-roster '("a" "chat/t" "b") '("a" "b") '("chat/t")
    (setq shown "a")
    (zettel-workspace-switch-to-previous-workspace)
    (should (equal requests '("chat/t")))))

(ert-deftest zettel-workspace-test-commands-previous-toggles-between-a-thread-and-a-workspace ()
  "From a thread, two presses go to the workspace selected before it and back."
  (zettel-workspace-test-commands--with-roster '("chat/t" "a" "b") '("a" "b") '("chat/t")
    (setq shown "chat/t")
    (zettel-workspace-switch-to-previous-workspace)
    (zettel-workspace-switch-to-previous-workspace)
    (should (equal (nreverse requests) '("a" "chat/t")))))

(ert-deftest zettel-workspace-test-commands-previous-goes-back-to-a-workspace-looked-at-last ()
  "A workspace selected after the thread is the one `SPC TAB TAB' goes back to."
  (zettel-workspace-test-commands--with-roster '("a" "b" "chat/t") '("a" "b") '("chat/t")
    (setq shown "a")
    (zettel-workspace-switch-to-previous-workspace)
    (should (equal requests '("b")))))

;;;; ---- SPC SPC : the other sidebar app ----

(defmacro zettel-workspace-test-commands--with-sidebar-app (app recent threads viewed &rest body)
  "Run BODY with the rail showing APP, standing on \"here\".
RECENT is the workspaces' recency order, THREADS the open threads' (both
already ordered), VIEWED an alist of thread to `:last-viewed-at'; now is
10000 seconds.  Binds `switched' to the requested switch, `prompted' to
whether the new-thread prompt ran, `logged' and `said'."
  (declare (indent 4))
  `(let ((switched nil) (prompted nil) (logged nil) (said nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "here"))
               ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
               ((symbol-function 'zettel-workspace-roster-shown-app) (lambda (&optional _) ,app))
               ((symbol-function 'zettel-workspace--roster-recent-names) (lambda () ,recent))
               ((symbol-function 'zettel-workspace--open-thread-names) (lambda () ,threads))
               ((symbol-function 'zettel-workspace-roster-selection-recency-order) (lambda (names &optional _instant-fn) names))
               ((symbol-function 'zettel-workspace--ws-get)
                (lambda (ws key) (and (eq key :last-viewed-at) (cdr (assoc ws ,viewed)))))
               ((symbol-function 'current-time) (lambda () 10000))
               ((symbol-function 'zettel-workspace-thread-new)
                (lambda () (interactive) (setq prompted t)))
               ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into logged))
               ((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into logged))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (ws trigger) (setq switched (cons ws trigger))))
               ((symbol-function 'message)
                (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-sidebar-app-from-workspaces-opens-the-last-thread ()
  "From Workspaces, a thread viewed within the hour is switched to."
  (zettel-workspace-test-commands--with-sidebar-app :workspaces '("a") '("chat/t" "chat/u")
      '(("chat/t" . 9000))
    (zettel-workspace-switch-sidebar-app)
    (should (equal switched '("chat/t" . sidebar-app)))
    (should-not prompted)
    (should (member "elisp.commands.sidebar-app from=here app=workspaces target=chat/t" logged))))

(ert-deftest zettel-workspace-test-commands-sidebar-app-from-workspaces-without-a-thread-prompts ()
  "From Workspaces with no open thread, the new-thread prompt runs."
  (zettel-workspace-test-commands--with-sidebar-app :workspaces '("a") nil nil
    (zettel-workspace-switch-sidebar-app)
    (should prompted)
    (should-not switched)
    (should (member "elisp.commands.sidebar-app-new-thread from=here last-thread=none reason=no-thread" logged))))

(ert-deftest zettel-workspace-test-commands-sidebar-app-from-workspaces-with-a-stale-thread-prompts ()
  "From Workspaces, a last thread viewed over an hour ago prompts for a new one."
  (zettel-workspace-test-commands--with-sidebar-app :workspaces '("a") '("chat/t")
      '(("chat/t" . 6399))
    (zettel-workspace-switch-sidebar-app)
    (should prompted)
    (should-not switched)
    (should (member "elisp.commands.sidebar-app-new-thread from=here last-thread=chat/t reason=stale" logged))))

(ert-deftest zettel-workspace-test-commands-sidebar-app-from-workspaces-with-a-never-viewed-thread-prompts ()
  "From Workspaces, a last thread with no view stamp prompts for a new one."
  (zettel-workspace-test-commands--with-sidebar-app :workspaces '("a") '("chat/t") nil
    (zettel-workspace-switch-sidebar-app)
    (should prompted)
    (should-not switched)))

(ert-deftest zettel-workspace-test-commands-sidebar-app-from-workspaces-only-the-last-thread-counts ()
  "A fresher thread further down the order does not stand in for a stale last one."
  (zettel-workspace-test-commands--with-sidebar-app :workspaces '("a") '("chat/t" "chat/u")
      '(("chat/t" . 100) ("chat/u" . 9999))
    (zettel-workspace-switch-sidebar-app)
    (should prompted)
    (should-not switched)))

(ert-deftest zettel-workspace-test-commands-sidebar-app-from-chat-opens-the-last-workspace ()
  "From Chat, the workspace selected last is switched to."
  (zettel-workspace-test-commands--with-sidebar-app :chat '("a" "b") '("here") nil
    (zettel-workspace-switch-sidebar-app)
    (should (equal switched '("a" . sidebar-app)))
    (should-not prompted)
    (should (member "elisp.commands.sidebar-app from=here app=chat target=a" logged))))

(ert-deftest zettel-workspace-test-commands-sidebar-app-from-chat-without-a-workspace-is-a-logged-no-op ()
  "From Chat with no workspace, nothing is requested and the user is told."
  (zettel-workspace-test-commands--with-sidebar-app :chat nil '("here") nil
    (zettel-workspace-switch-sidebar-app)
    (should-not switched)
    (should (equal said "[zettel] No workspace to switch to"))
    (should (member "elisp.commands.sidebar-app-none from=here app=chat reason=no-workspace" logged))))

(ert-deftest zettel-workspace-test-commands-sidebar-app-before-a-roster-is-a-logged-no-op ()
  "Before any roster no app is shown: nothing is requested and the user is told."
  (zettel-workspace-test-commands--with-sidebar-app nil '("a") '("chat/t") '(("chat/t" . 9000))
    (zettel-workspace-switch-sidebar-app)
    (should-not switched)
    (should-not prompted)
    (should (equal said "[zettel] The sidebar shows no app yet to switch from"))
    (should (member "elisp.commands.sidebar-app-none from=here reason=no-roster" logged))))

(ert-deftest zettel-workspace-test-commands-sidebar-app-an-unknown-app-fails-hard ()
  "An app the decoder never answers is a bug: logged at ERROR and signalled."
  (zettel-workspace-test-commands--with-sidebar-app :mail '("a") '("chat/t") nil
    (should-error (zettel-workspace-switch-sidebar-app))
    (should-not switched)
    (should-not prompted)
    (should (member "elisp.commands.sidebar-app-unknown from=here app=:mail" logged))))

(ert-deftest zettel-workspace-test-commands-sidebar-app-logs-under-the-jump-log-ws ()
  "The sidebar-app switch takes its log target from
`zettel-workspace--jump-log-ws'."
  (let ((used nil))
    (zettel-workspace-test-commands--with-sidebar-app :chat '("a") nil nil
      (cl-letf (((symbol-function 'zettel-workspace--jump-log-ws)
                 (lambda (_shown) (setq used t) "log")))
        (zettel-workspace-switch-sidebar-app)
        (should used)))))

(ert-deftest zettel-workspace-test-commands-sidebar-app-last-thread-orders-by-selection-recency ()
  "The last thread is the first open thread in the one selection-recency order."
  (cl-letf (((symbol-function 'zettel-workspace--open-thread-names) (lambda () '("chat/t" "chat/u")))
            ((symbol-function 'zettel-workspace-roster-selection-recency-order)
             (lambda (names) (reverse names))))
    (should (equal (zettel-workspace--sidebar-app-last-thread) "chat/u"))))

(ert-deftest zettel-workspace-test-commands-thread-viewed-within-counts-the-boundary ()
  "A view exactly SECONDS before now is within; a second earlier is not."
  (cl-letf (((symbol-function 'zettel-workspace--ws-get)
             (lambda (ws _key) (cdr (assoc ws '(("in" . 6400) ("out" . 6399)))))))
    (should (zettel-workspace--thread-viewed-within-p "in" 10000 3600))
    (should-not (zettel-workspace--thread-viewed-within-p "out" 10000 3600))
    (should-not (zettel-workspace--thread-viewed-within-p "never" 10000 3600))))

;;;; ---- The candidate lists the recency jumps order ----

(ert-deftest zettel-workspace-test-commands-open-thread-names-are-the-opened-threads-in-row-order ()
  "Each open thread row names its workspace, in the order the rows give."
  (zettel-workspace-test-commands--with-roster nil nil '("chat/t2" "chat/t1")
    (should (equal (zettel-workspace--open-thread-names) '("chat/t2" "chat/t1")))))

(ert-deftest zettel-workspace-test-commands-open-thread-names-leave-out-an-unopened-thread ()
  "A thread whose workspace Emacs has not opened yet names none."
  (zettel-workspace-test-commands--with-roster nil nil '("chat/t1" ("chat/t2" . nil))
    (should (equal (zettel-workspace--open-thread-names) '("chat/t1")))))

(ert-deftest zettel-workspace-test-commands-roster-recent-names-leave-out-threads ()
  "The most-recent cycle (`SPC TAB R') stays on workspaces, a thread looked at last
or not."
  (zettel-workspace-test-commands--with-roster '("chat/t" "b") '("a" "b") '("chat/t")
    (should (equal (zettel-workspace--roster-recent-names) '("b" "a")))))

(ert-deftest zettel-workspace-test-commands-workspace-and-thread-names-interleave-by-history ()
  "Workspaces and threads share the one recency order: this session's history
first."
  (zettel-workspace-test-commands--with-roster '("b" "chat/t" "a") '("a" "b" "c") '("chat/t")
    (should (equal (zettel-workspace--recent-workspace-and-thread-names
                    (zettel-workspace-test-commands--sectioned '(:repository "a" "b" "c")))
                   '("b" "chat/t" "a" "c")))))

(ert-deftest zettel-workspace-test-commands-workspace-and-thread-names-span-every-section ()
  "The jump's candidates hold a backlogged and a merged workspace beside the open
ones."
  (zettel-workspace-test-commands--with-roster '("merged" "a") '("a") nil
    (should (equal (zettel-workspace--recent-workspace-and-thread-names
                    (zettel-workspace-test-commands--sectioned '(:repository "a") '(:backlog "bk")
                                                         '(:merged "merged")))
                   '("merged" "a" "bk")))))

(ert-deftest zettel-workspace-test-commands-previous-jump-requests-a-backlogged-workspace-by-ref ()
  "A backlogged previous workspace is requested by its ref, an open one by name."
  (let ((by-ref nil) (by-name nil)
        (entries (zettel-workspace-test-commands--sectioned '(:repository "open") '(:backlog "bk"))))
    (cl-letf (((symbol-function 'zettel-workspace-host-request-switch)
               (lambda (target trigger &optional name _n)
                 (if (stringp target)
                     (push (list target trigger) by-name)
                   (push (list target trigger name) by-ref)))))
      ;; Act
      (zettel-workspace--request-switch-by-entries "bk" 'previous entries)
      (zettel-workspace--request-switch-by-entries "open" 'previous entries)
      ;; Assert
      (should (equal by-ref '(((:id "bk") previous "bk"))))
      (should (equal by-name '(("open" previous)))))))

(ert-deftest zettel-workspace-test-commands-recent-lists-share-the-open-roster-names ()
  "The open-only recency list draws from `zettel-workspace--roster-open-names', the
jump's from every entry."
  (cl-letf (((symbol-function 'zettel-workspace--roster-open-names) (lambda () '("w")))
            ((symbol-function 'zettel-workspace--open-thread-names) (lambda () '("chat/t")))
            ((symbol-function 'zettel-workspace-roster-selection-recency-order)
             (lambda (names &optional _instant-fn) names)))
    (should (equal (zettel-workspace--roster-recent-names) '("w")))
    (should (equal (zettel-workspace--recent-workspace-and-thread-names
                    (zettel-workspace-test-commands--sectioned '(:repository "w") '(:backlog "bk")))
                   '("w" "bk" "chat/t")))))

(defun zettel-workspace-test-commands--sectioned (&rest sections)
  "Return selectable entries from SECTIONS, each (SECTION . NAMES), ids named after
the name."
  (cl-loop for (section . names) in sections
           append (mapcar (lambda (name) (list :name name :ref (list :id name) :section section))
                          names)))

(ert-deftest zettel-workspace-test-commands-recency-ring-holds-every-open-workspace ()
  "`s-[' and `s-]' walk every open workspace, an undrawn one included, and no
thread."
  (let ((history '("chat/t" "folded" "b" "a"))
        (zettel-workspace--recency-walk-origin nil))
    (cl-letf (((symbol-function 'zettel-workspace-roster-unmerged-entries)
               (lambda () (zettel-workspace-test-commands--sectioned '(:repository "a" "b" "folded"))))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "a"))
              ((symbol-function 'zettel-workspace-roster-last-interacted-ms)
               (lambda (ws) (zettel-workspace-test-commands--history-ms history ws))))
      (should (equal (zettel-workspace--recency-ring "a") '("a" "folded" "b"))))))

(ert-deftest zettel-workspace-test-commands-recency-ring-holds-backlogged-workspaces ()
  "The ring spans the Open section and the Backlog, ordered by the one history."
  (let ((history '("backlogged" "open"))
        (zettel-workspace--recency-walk-origin nil))
    (cl-letf (((symbol-function 'zettel-workspace-roster-unmerged-entries)
               (lambda ()
                 (zettel-workspace-test-commands--sectioned '(:repository "open") '(:backlog "backlogged"))))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "open"))
              ((symbol-function 'zettel-workspace-roster-last-interacted-ms)
               (lambda (ws) (zettel-workspace-test-commands--history-ms history ws))))
      (should (equal (zettel-workspace--recency-ring "open") '("open" "backlogged"))))))

(ert-deftest zettel-workspace-test-commands-recency-ring-reads-the-entries-own-rows ()
  "A backlogged workspace's interaction instant is read off its own row."
  (let ((zettel-workspace--recency-walk-origin nil)
        (entries (list (list :name "o" :ref '(:id "o") :section :repository
                             :row '(:last-interacted (:at-ms 1)))
                       (list :name "b" :ref '(:id "b") :section :backlog
                             :row '(:last-interacted (:at-ms 9))))))
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil)))
      (should (equal (zettel-workspace--recency-ring nil entries) '("b" "o"))))))

(ert-deftest zettel-workspace-test-commands-recency-ring-keeps-current-when-unlisted ()
  "CURRENT joins the ring at the end when no section lists it."
  (let ((zettel-workspace--recency-walk-origin nil))
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ghost"))
              ((symbol-function 'zettel-workspace-roster-last-interacted-ms) (lambda (_ws) nil)))
      (should (equal (zettel-workspace--recency-ring
                      "ghost" (zettel-workspace-test-commands--sectioned '(:repository "a")))
                     '("ghost" "a"))))))

(ert-deftest zettel-workspace-test-commands-recency-ring-is-derived-from-the-one-recency-order ()
  "The ring is `zettel-workspace-roster-selection-recency-order' over every entry's
name, nothing else."
  (let ((seen nil))
    (cl-letf (((symbol-function 'zettel-workspace-roster-selection-recency-order)
               (lambda (names &optional _instant-fn) (setq seen names) (reverse names))))
      (should (equal (zettel-workspace--recency-ring
                      nil (zettel-workspace-test-commands--sectioned '(:repository "a") '(:backlog "b")
                                                               '(:merged "c")))
                     '("c" "b" "a")))
      (should (equal seen '("a" "b" "c"))))))

(ert-deftest zettel-workspace-test-commands-recency-entries-ask-the-selectable-listing ()
  "The jump's entries are the roster's selectable listing over the daemon
connection."
  (let ((asked nil))
    (cl-letf (((symbol-function 'zettel-workspace-verbs--conn) (lambda (&optional _ws) 'conn))
              ((symbol-function 'zettel-workspace-roster-selectable-entries)
               (lambda (conn pages) (setq asked (list conn pages)) '(entry))))
      (should (equal (zettel-workspace--recency-entries) '(entry)))
      (should (equal asked (list 'conn (zettel-workspace--switch-merged-pages nil)))))))

(defmacro zettel-workspace-test-commands--with-sections-walk (current history &rest body)
  "Run BODY walking an Open and two Backlog workspaces, CURRENT shown.
HISTORY is the interaction history, newest first.  Binds `requests' to the
Open requests (WS TRIGGER) and `ref-requests' to the by-ref ones (ID TRIGGER
NAME)."
  (declare (indent 2))
  `(let ((requests nil) (ref-requests nil)
         (history ,history)
         (zettel-workspace--recency-walk-origin
          (and ,history (not (equal ,current (car ,history))) (car ,history))))
     (cl-letf (((symbol-function 'zettel-workspace-roster-unmerged-entries)
                (lambda ()
                  (zettel-workspace-test-commands--sectioned '(:repository "open")
                                                       '(:backlog "backlogged" "shelved"))))
               ((symbol-function 'zettel-workspace-roster-drawn-tab-order) (lambda () '("open")))
               ((symbol-function 'zettel-workspace-roster-last-interacted-ms)
                (lambda (ws) (zettel-workspace-test-commands--history-ms history ws)))
               ((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,current))
               ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
               ((symbol-function 'zettel-workspace-host-pending-selection) (lambda () nil))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (target trigger &optional name _narrow)
                  (if (stringp target)
                      (push (list target trigger) requests)
                    (push (list (plist-get target :id) trigger name) ref-requests))
                  t)))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-walk-older-then-newer-returns-to-a-backlogged-workspace ()
  "From Open, `s-[' lands on the backlogged workspace and `s-]' from it comes back."
  (zettel-workspace-test-commands--with-sections-walk "open" '("open" "backlogged" "merged")
    ;; Act
    (zettel-workspace-switch-older)
    ;; Assert
    (should (equal ref-requests '(("backlogged" recency-walk "backlogged"))))
    (should-not requests)))

(ert-deftest zettel-workspace-test-commands-walk-newer-from-a-backlogged-workspace-returns-to-open ()
  "From the backlogged workspace the walk steps back newer onto the Open one."
  (zettel-workspace-test-commands--with-sections-walk "backlogged" '("open" "backlogged" "merged")
    ;; Act
    (zettel-workspace-switch-newer)
    ;; Assert
    (should (equal requests '(("open" recency-walk))))
    (should-not ref-requests)))

(ert-deftest zettel-workspace-test-commands-walk-older-wraps-past-a-merged-workspace ()
  "Older than the oldest unmerged workspace is the newest, never a merged one."
  (zettel-workspace-test-commands--with-sections-walk "shelved" '("open" "backlogged" "merged" "shelved")
    ;; Act
    (zettel-workspace-switch-older)
    ;; Assert
    (should (equal requests '(("open" recency-walk))))
    (should-not ref-requests)))

(ert-deftest zettel-workspace-test-commands-walk-older-from-a-merged-workspace-steps-off-it ()
  "A shown merged workspace still has a place to step from."
  (zettel-workspace-test-commands--with-sections-walk "merged" '("merged" "open" "backlogged")
    ;; Act
    (zettel-workspace-switch-older)
    ;; Assert
    (should (equal requests '(("open" recency-walk))))
    (should-not ref-requests)))

(ert-deftest zettel-workspace-test-commands-step-requests-by-ref-only-when-given-a-ref ()
  "`zettel-workspace--step-workspace-to' requests by ref when REF-FN answers one,
by name when not."
  (let ((by-name nil) (by-ref nil))
    (cl-letf (((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () '("a")))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "a"))
              ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
              ((symbol-function 'zettel-workspace-host-pending-selection) (lambda () nil))
              ((symbol-function 'zettel-workspace-host-request-switch)
               (lambda (target trigger &optional name _narrow)
                 (if (stringp target)
                     (push (list target trigger) by-name)
                   (push (list target trigger name) by-ref)))))
      ;; Act
      (zettel-workspace--step-workspace-to 1 (lambda (_c _d) "x") "op" 'cycle (lambda (_n) '(:id "x")))
      (zettel-workspace--step-workspace-to 1 (lambda (_c _d) "y") "op" 'cycle (lambda (_n) nil))
      ;; Assert
      (should (equal by-ref '(((:id "x") cycle "x"))))
      (should (equal by-name '(("y" cycle)))))))

;;;; ---- The jump to the workspace that most recently finished ----

(defmacro zettel-workspace-test-commands--with-last-finished (shown drawn finished &rest body)
  "Run BODY standing on SHOWN with DRAWN tabs, the ranking answering FINISHED.
Binds `switched' to the requested target and `asked' to the names ranked."
  (declare (indent 3))
  `(let ((switched nil) (asked :unset) (logged nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,shown))
               ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
               ((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () ,drawn))
               ((symbol-function 'zettel-workspace-roster-last-finished-name)
                (lambda (names) (setq asked names) ,finished))
               ((symbol-function 'zettel-workspace-roster-last-turn-ended-ms) (lambda (_ws) 42))
               ((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-into logged))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (ws trigger) (setq switched (cons ws trigger))))
               ((symbol-function 'message) (lambda (&rest _) nil)))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-last-finished-requests-the-ranked-target ()
  "The jump requests the switch to the workspace the ranking names."
  (zettel-workspace-test-commands--with-last-finished "here" '("here" "a" "b") "b"
    (zettel-workspace-switch-to-last-finished-workspace)
    (should (equal switched '("b" . last-finished)))))

(ert-deftest zettel-workspace-test-commands-last-finished-never-ranks-the-shown-workspace ()
  "The workspace the user stands in is not a candidate: switching there is no
switch."
  (zettel-workspace-test-commands--with-last-finished "here" '("a" "here" "b") "a"
    (zettel-workspace-switch-to-last-finished-workspace)
    (should (equal asked '("a" "b")))))

(ert-deftest zettel-workspace-test-commands-last-finished-logs-the-switch ()
  "A jump records where it went from, where to, and the turn-end instant."
  (zettel-workspace-test-commands--with-last-finished "here" '("here" "b") "b"
    (zettel-workspace-switch-to-last-finished-workspace)
    (should (member "elisp.commands.last-finished from=here target=b instant-ms=42" logged))))

(ert-deftest zettel-workspace-test-commands-last-finished-without-a-candidate-is-a-logged-no-op ()
  "No finished workspace requests nothing and says so in the log."
  (zettel-workspace-test-commands--with-last-finished "here" '("here" "a") nil
    (zettel-workspace-switch-to-last-finished-workspace)
    (should-not switched)
    (should (member "elisp.commands.last-finished-none from=here candidates=1" logged))))

(defmacro zettel-workspace-test-commands--with-last-started (shown drawn started &rest body)
  "Run BODY standing on SHOWN with DRAWN tabs, the start ranking answering STARTED.
Binds `switched' to the requested target and `asked' to the names ranked."
  (declare (indent 3))
  `(let ((switched nil) (asked :unset) (logged nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,shown))
               ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
               ((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () ,drawn))
               ((symbol-function 'zettel-workspace-roster-last-started-name)
                (lambda (names) (setq asked names) ,started))
               ((symbol-function 'zettel-workspace-roster-last-turn-started-ms) (lambda (_ws) 77))
               ((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-into logged))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (ws trigger) (setq switched (cons ws trigger))))
               ((symbol-function 'message) (lambda (&rest _) nil)))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-last-started-requests-the-ranked-target ()
  "The jump requests the switch to the workspace the start ranking names."
  (zettel-workspace-test-commands--with-last-started "here" '("here" "a" "b") "b"
    (zettel-workspace-switch-to-last-started-workspace)
    (should (equal switched '("b" . last-started)))))

(ert-deftest zettel-workspace-test-commands-last-started-never-ranks-the-shown-workspace ()
  "The workspace the user stands in is not a candidate."
  (zettel-workspace-test-commands--with-last-started "here" '("a" "here" "b") "a"
    (zettel-workspace-switch-to-last-started-workspace)
    (should (equal asked '("a" "b")))))

(ert-deftest zettel-workspace-test-commands-last-started-logs-the-switch ()
  "A jump records where it went from, where to, and the turn-start instant."
  (zettel-workspace-test-commands--with-last-started "here" '("here" "b") "b"
    (zettel-workspace-switch-to-last-started-workspace)
    (should (member "elisp.commands.last-started from=here target=b instant-ms=77" logged))))

(ert-deftest zettel-workspace-test-commands-last-started-without-a-candidate-is-a-logged-no-op ()
  "No other started workspace requests nothing and says so in the log."
  (zettel-workspace-test-commands--with-last-started "here" '("here" "a") nil
    (zettel-workspace-switch-to-last-started-workspace)
    (should-not switched)
    (should (member "elisp.commands.last-started-none from=here candidates=1" logged))))

;;;; ---- The repository-scoped last-started jump ----

(defmacro zettel-workspace-test-commands--with-repositories (repos &rest body)
  "Run BODY with `zettel-workspace-roster-ws-repository' answering REPOS.
REPOS is an alist of workspace name to repository id; a name absent from
it is in no section."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace-roster-ws-repository)
              (lambda (ws) (let ((id (cdr (assoc ws ,repos))))
                             (and id (list :id id :dir (concat "/r/" id)))))))
     ,@body))

(ert-deftest zettel-workspace-test-commands-same-repository-names-keeps-the-repositorys-own ()
  "Only the names sharing the workspace's repository id remain, in order."
  (zettel-workspace-test-commands--with-repositories
      '(("here" . "r1") ("a" . "r2") ("b" . "r1") ("c" . "r1"))
    (should (equal (zettel-workspace--same-repository-names "here" '("c" "a" "b"))
                   '("c" "b")))))

(ert-deftest zettel-workspace-test-commands-same-repository-names-drops-a-sectionless-name ()
  "A name no section holds shares no repository."
  (zettel-workspace-test-commands--with-repositories '(("here" . "r1"))
    (should-not (zettel-workspace--same-repository-names "here" '("ghost")))))

(ert-deftest zettel-workspace-test-commands-same-repository-names-is-nil-off-every-repository ()
  "A workspace with no repository shares one with nothing, not with the
sectionless."
  (zettel-workspace-test-commands--with-repositories '(("a" . "r1"))
    (should-not (zettel-workspace--same-repository-names "placeholder" '("a" "ghost")))))

(defmacro zettel-workspace-test-commands--with-repository-last-started (shown drawn repos &rest body)
  "Run BODY standing on SHOWN with DRAWN tabs in REPOS, the real start ranking.
`zettel-workspace-roster-last-turn-started-ms' answers each name's position in
DRAWN, so a later tab started later.  Binds `switched' and `logged'."
  (declare (indent 3))
  `(let ((switched nil) (logged nil))
     (zettel-workspace-test-commands--with-repositories ,repos
       (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,shown))
                 ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
                 ((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () ,drawn))
                 ((symbol-function 'zettel-workspace-roster-last-turn-started-ms)
                  (lambda (ws) (cl-position ws ,drawn :test #'equal)))
                 ((symbol-function 'zettel-workspace--emit-info)
                  (zettel-workspace-test--record-into logged))
                 ((symbol-function 'zettel-workspace-host-request-switch)
                  (lambda (ws trigger) (setq switched (cons ws trigger))))
                 ((symbol-function 'message) (lambda (&rest _) nil)))
         ,@body))))

(ert-deftest zettel-workspace-test-commands-repository-last-started-skips-another-repository ()
  "The newest start of ANOTHER repository loses to this repository's newest."
  (zettel-workspace-test-commands--with-repository-last-started
      "here" '("here" "mine" "theirs") '(("here" . "r1") ("mine" . "r1") ("theirs" . "r2"))
    (zettel-workspace-switch-to-last-started-repository-workspace)
    (should (equal switched '("mine" . last-started-in-repository)))))

(ert-deftest zettel-workspace-test-commands-repository-last-started-never-ranks-the-shown-workspace ()
  "The shown workspace, though newest, is no switch."
  (zettel-workspace-test-commands--with-repository-last-started
      "here" '("mine" "here") '(("here" . "r1") ("mine" . "r1"))
    (zettel-workspace-switch-to-last-started-repository-workspace)
    (should (equal switched '("mine" . last-started-in-repository)))))

(ert-deftest zettel-workspace-test-commands-repository-last-started-logs-the-switch ()
  "A jump records where it went from, where to, and the turn-start instant."
  (zettel-workspace-test-commands--with-repository-last-started
      "here" '("here" "mine") '(("here" . "r1") ("mine" . "r1"))
    (zettel-workspace-switch-to-last-started-repository-workspace)
    (should (member "elisp.commands.last-started-in-repository from=here target=mine instant-ms=1"
                    logged))))

(ert-deftest zettel-workspace-test-commands-repository-last-started-alone-is-a-logged-no-op ()
  "No other workspace of this repository requests nothing and says so in the log."
  (zettel-workspace-test-commands--with-repository-last-started
      "here" '("here" "theirs") '(("here" . "r1") ("theirs" . "r2"))
    (zettel-workspace-switch-to-last-started-repository-workspace)
    (should-not switched)
    (should (member "elisp.commands.last-started-in-repository-none from=here candidates=1"
                    logged))))

;;;; ---- The repository-lead jump ----

(defmacro zettel-workspace-test-commands--with-repository-lead (shown lead &rest body)
  "Run BODY standing on SHOWN, whose repository's lead is the ref LEAD (or nil).
Binds `switched' to the (TARGET . TRIGGER) requested and `logged'."
  (declare (indent 2))
  `(let ((switched nil) (logged nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,shown))
               ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
               ((symbol-function 'zettel-workspace--ws-get) (lambda (_ws _key) '(:id "me")))
               ((symbol-function 'zettel-workspace-roster-ws-repository-lead) (lambda (_ws) ,lead))
               ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into logged))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (ws trigger) (setq switched (cons ws trigger))))
               ((symbol-function 'message) (lambda (&rest _) nil)))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-repository-lead-requests-the-lead ()
  "From a member, the lead's ref is requested and the jump is logged."
  (zettel-workspace-test-commands--with-repository-lead "here" '(:id "lead")
    (zettel-workspace-switch-to-repository-lead)
    (should (equal switched '((:id "lead") . repository-lead)))
    (should (member "elisp.commands.repository-lead from=here target=lead" logged))))

(ert-deftest zettel-workspace-test-commands-repository-lead-on-the-lead-is-a-logged-no-op ()
  "Standing on the lead requests nothing and says so in the log."
  (zettel-workspace-test-commands--with-repository-lead "here" '(:id "me")
    (zettel-workspace-switch-to-repository-lead)
    (should-not switched)
    (should (member "elisp.commands.repository-lead-here from=here" logged))))

(ert-deftest zettel-workspace-test-commands-repository-lead-without-a-space-is-a-logged-no-op ()
  "A workspace no space holds requests nothing and says so in the log."
  (zettel-workspace-test-commands--with-repository-lead "here" nil
    (zettel-workspace-switch-to-repository-lead)
    (should-not switched)
    (should (member "elisp.commands.repository-lead-none from=here" logged))))

;;;; ---- Navigation follows the DRAWN tab order ----

;; The bar is drawn from `zettel-workspace-roster-tab-order' (roster.el), so that
;; is the list every one of these stubs, and the registry's own
;; `zettel-workspace--live-ws-names' is stubbed DIFFERENTLY on purpose wherever
;; both are in play: the two disagreeing is exactly the defect these cover.

(defmacro zettel-workspace-test-commands--with-bar (tabs current &rest body)
  "Run BODY with the tab bar drawing TABS and CURRENT the active workspace.
Binds `zettel-workspace-test-commands--switched' to the workspace REQUESTED."
  (declare (indent 2))
  `(zettel-workspace-test-commands--with-hidden-bar ,tabs nil ,current ,@body))

(defmacro zettel-workspace-test-commands--with-hidden-bar (tabs hidden current &rest body)
  "Run BODY with TABS on the roster, HIDDEN of them undrawn, CURRENT active.
HIDDEN are the tabs of a repository the daemon holds collapsed: in the
walk order, off the drawing.  Binds `zettel-workspace-test-commands--switched'
to the workspace requested of the daemon, and fails nothing by itself on a
local switch -- `zettel-workspace-test-commands--local-switched' records it."
  (declare (indent 3))
  `(zettel-workspace-test-commands--with-numbered-bar ,tabs ,hidden nil ,current ,@body))

(defun zettel-workspace-test-commands--daemon-numbers (tabs hidden)
  "TABS numbered as the daemon numbers them: 1 up, HIDDEN ones skipped."
  (let ((n 0))
    (cl-loop for name in tabs
             unless (member name hidden)
             collect (cons name (cl-incf n)))))

(defmacro zettel-workspace-test-commands--with-numbered-bar (tabs hidden held current &rest body)
  "Run BODY with TABS on the roster, HIDDEN folded, HELD opening, CURRENT active.
HIDDEN tabs have no number and are not drawn.  HELD tabs keep the number
the daemon gives them but are not drawn yet, held for their open."
  (declare (indent 4))
  `(let ((zettel-workspace-test-commands--switched nil)
         (zettel-workspace-test-commands--local-switched nil)
         (zettel-workspace-roster--tab-numbers
          (zettel-workspace-test-commands--daemon-numbers ,tabs ,hidden)))
     (cl-letf (((symbol-function 'zettel-workspace-roster-tab-order) (lambda () ,tabs))
               ((symbol-function 'zettel-workspace-roster-drawn-rows)
                (lambda (&optional _roster with-folded)
                  (mapcar (lambda (name) (list :name name))
                          (if with-folded
                              ,tabs
                            (cl-remove-if (lambda (name) (member name ,hidden)) ,tabs)))))
               ((symbol-function 'zettel-workspace-roster-drawn-tab-order)
                (lambda () (cl-remove-if (lambda (name) (or (member name ,hidden)
                                                            (member name ,held)))
                                         ,tabs)))
               ((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,current))
               ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () ,current))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (ws _trigger) (setq zettel-workspace-test-commands--switched ws) t))
               ((symbol-function 'zettel-workspace-host-pending-selection)
                (lambda () zettel-workspace-test-commands--pending))
               ((symbol-function 'zettel-workspace--ws-switch)
                (lambda (ws &rest _) (setq zettel-workspace-test-commands--local-switched ws)))
               ((symbol-function 'message) (lambda (&rest _) nil)))
       ,@body)))

(defvar zettel-workspace-test-commands--pending nil
  "The workspace the stubbed host reports as requested and unanswered.")

(defvar zettel-workspace-test-commands--local-switched nil
  "The workspace a LOCAL switch was handed; a switch command must leave it nil.")

(defvar zettel-workspace-test-commands--switched nil
  "The workspace the stubbed switch boundary was handed.")

(ert-deftest zettel-workspace-test-commands-switch-right-follows-the-drawn-order ()
  "Cycling right lands on the tab drawn to the RIGHT of the current one."
  (zettel-workspace-test-commands--with-bar '("first" "second" "third") "first"
    (zettel-workspace-switch-right)
    (should (equal zettel-workspace-test-commands--switched "second"))))

(ert-deftest zettel-workspace-test-commands-switch-left-follows-the-drawn-order ()
  "Cycling left lands on the tab drawn to the LEFT of the current one."
  (zettel-workspace-test-commands--with-bar '("first" "second" "third") "third"
    (zettel-workspace-switch-left)
    (should (equal zettel-workspace-test-commands--switched "second"))))

(ert-deftest zettel-workspace-test-commands-switch-right-wraps-at-the-last-tab ()
  "Cycling right off the last tab wraps to the first."
  (zettel-workspace-test-commands--with-bar '("first" "second" "third") "third"
    (zettel-workspace-switch-right)
    (should (equal zettel-workspace-test-commands--switched "first"))))

(ert-deftest zettel-workspace-test-commands-switch-left-wraps-at-the-first-tab ()
  "Cycling left off the first tab wraps to the last."
  (zettel-workspace-test-commands--with-bar '("first" "second" "third") "first"
    (zettel-workspace-switch-left)
    (should (equal zettel-workspace-test-commands--switched "third"))))

(ert-deftest zettel-workspace-test-commands-cycle-never-reaches-a-pseudo-perspective ()
  "persp-mode's own perspectives are in the registry and NOT on the bar.
Cycling walked the registry, so off one end it switched to Doom's `main'
or signaled trying to reach `none' -- a splash screen with no tab
highlighted. The drawn order cannot carry either name."
  (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
             (lambda () '("main" "first" "none"))))
    (zettel-workspace-test-commands--with-bar '("first") "first"
      (zettel-workspace-switch-left)
      (should (equal zettel-workspace-test-commands--switched "first")))))

(ert-deftest zettel-workspace-test-commands-cycle-on-an-empty-bar-is-a-logged-no-op ()
  "With no tabs drawn there is no slot to count from, and no error either."
  (zettel-workspace-test-commands--with-bar nil "first"
    (zettel-workspace-switch-right)
    (should-not zettel-workspace-test-commands--switched)))

(ert-deftest zettel-workspace-test-commands-cycle-does-nothing-off-the-bar ()
  "A workspace with no tab has no position to cycle from."
  (zettel-workspace-test-commands--with-bar '("first" "second") "elsewhere"
    (zettel-workspace-switch-right)
    (should-not zettel-workspace-test-commands--switched)))

;;;; ---- The one step helper every adjacent-tab gesture shares ----

(defmacro zettel-workspace-test-commands--with-step (drawn shown pending &rest body)
  "Run BODY with DRAWN tabs, SHOWN on screen and PENDING requested.
Binds `requests' to the (WS TRIGGER) pairs requested and `records' to the
formatted `info' records, newest first."
  (declare (indent 3))
  `(let ((requests nil) (records nil))
     (cl-letf (((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () ,drawn))
               ((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,shown))
               ((symbol-function 'zettel-workspace-host-pending-selection) (lambda () ,pending))
               ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (ws trigger) (push (list ws trigger) requests) t))
               ((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-into records)))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-step-hands-the-ring-the-pending-start ()
  "The ring is built from the pending request, not the tab shown."
  ;; Arrange
  (let ((seen nil))
    (zettel-workspace-test-commands--with-step '("a" "b" "c") "a" "b"
      ;; Act
      (zettel-workspace--step-workspace 1 (lambda (from) (setq seen from) '("a" "b" "c"))
                                  "probe" 'probe)
      ;; Assert
      (should (equal seen "b"))
      (should (equal requests '(("c" probe)))))))

(ert-deftest zettel-workspace-test-commands-step-records-under-its-op ()
  "A landing records `elisp.commands.OP' with the step, start and target."
  (zettel-workspace-test-commands--with-step '("a" "b") "a" nil
    ;; Act
    (zettel-workspace--step-workspace 1 (lambda (_) '("a" "b")) "probe" 'probe)
    ;; Assert
    (should (member "elisp.commands.probe n=1 from=a target=b" records))))

(ert-deftest zettel-workspace-test-commands-step-off-the-ring-is-a-logged-no-op ()
  "A start the ring does not hold requests nothing and records its op's
no-position."
  (zettel-workspace-test-commands--with-step '("a" "b") "elsewhere" nil
    ;; Act
    (zettel-workspace--step-workspace -1 (lambda (_) '("a" "b")) "probe" 'probe)
    ;; Assert
    (should-not requests)
    (should (member "elisp.commands.probe-no-position n=-1 tabs=2 from=elsewhere" records))))

(ert-deftest zettel-workspace-test-commands-step-from-a-placeholder-names-its-op-scope ()
  "A step from a placeholder records under a scope naming its gesture."
  ;; Arrange
  (let ((scopes nil))
    (cl-letf (((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () nil))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "main"))
              ((symbol-function 'zettel-workspace-host-pending-selection) (lambda () nil))
              ((symbol-function 'zettel-workspace--ws-log-name) (lambda (_) nil))
              ((symbol-function 'zettel-workspace--emit-info) (lambda (scope &rest _) (push scope scopes))))
      ;; Act
      (zettel-workspace--step-workspace 1 (lambda (_) nil) "probe" 'probe)
      ;; Assert
      (should (equal scopes '((:zettel-workspace-context "a probe from a placeholder names no workspace")))))))

(ert-deftest zettel-workspace-test-commands-step-to-hands-the-target-fn-the-start-and-drawn-tabs ()
  "The target function is given the pending start and the drawn tabs, and its pick
is requested."
  ;; Arrange
  (let ((seen nil))
    (zettel-workspace-test-commands--with-step '("a" "b" "c") "a" "b"
      ;; Act
      (zettel-workspace--step-workspace-to 1 (lambda (from names) (setq seen (list from names)) "a")
                                     "probe" 'probe)
      ;; Assert
      (should (equal seen '("b" ("a" "b" "c"))))
      (should (equal requests '(("a" probe))))
      (should (member "elisp.commands.probe n=1 from=b target=a" records)))))

(ert-deftest zettel-workspace-test-commands-step-to-with-no-target-is-a-logged-no-op ()
  "A target function answering nil requests nothing and records its op's
no-position."
  (zettel-workspace-test-commands--with-step '("a" "b") "a" nil
    ;; Act
    (zettel-workspace--step-workspace-to -1 (lambda (_ _) nil) "probe" 'probe)
    ;; Assert
    (should-not requests)
    (should (member "elisp.commands.probe-no-position n=-1 tabs=2 from=a" records))))

(ert-deftest zettel-workspace-test-commands-step-requests-through-step-to ()
  "A ring step requests through `zettel-workspace--step-workspace-to', never its
own request."
  ;; Arrange
  (let ((calls nil))
    (cl-letf (((symbol-function 'zettel-workspace--step-workspace-to)
               (lambda (n _target op trigger) (push (list n op trigger) calls))))
      ;; Act
      (zettel-workspace--step-workspace 1 (lambda (_) '("a")) "probe" 'probe)
      ;; Assert
      (should (equal calls '((1 "probe" probe)))))))

(ert-deftest zettel-workspace-test-commands-cycle-steps-through-the-shared-helper ()
  "`s-{' / `s-}' go through `zettel-workspace--step-workspace-to', never a
hand-rolled walk."
  ;; Arrange
  (let ((calls nil))
    (cl-letf (((symbol-function 'zettel-workspace--step-workspace-to)
               (lambda (n _target-fn op trigger &rest _) (push (list n op trigger) calls)))
              ((symbol-function 'zettel-workspace-roster-drawn-rows) (lambda (&rest _) nil)))
      ;; Act
      (zettel-workspace-switch-left)
      (zettel-workspace-switch-right)
      ;; Assert
      (should (equal calls '((1 "cycle" cycle) (-1 "cycle" cycle)))))))

;;;; ---- M-s-{ / M-s-} walk to the aunt, else the sibling ----

(ert-deftest zettel-workspace-test-commands-adjacent-drawn-steps-forward ()
  "A positive step answers the next name in the group."
  (should (equal (zettel-workspace--adjacent-drawn "b" '("a" "b" "c") '("a" "b" "c") 1) "c")))

(ert-deftest zettel-workspace-test-commands-adjacent-drawn-steps-backward ()
  "A negative step answers the previous name in the group."
  (should (equal (zettel-workspace--adjacent-drawn "b" '("a" "b" "c") '("a" "b" "c") -1) "a")))

(ert-deftest zettel-workspace-test-commands-adjacent-drawn-never-wraps ()
  "Past the group's end there is no neighbor."
  (should-not (zettel-workspace--adjacent-drawn "c" '("a" "b" "c") '("a" "b" "c") 1)))

(ert-deftest zettel-workspace-test-commands-adjacent-drawn-passes-undrawn-names ()
  "A name the bar does not draw is passed over."
  (should (equal (zettel-workspace--adjacent-drawn "a" '("a" "b" "c") '("a" "c") 1) "c")))

(ert-deftest zettel-workspace-test-commands-adjacent-drawn-off-the-group-is-nil ()
  "A name not in the group has no neighbor in it."
  (should-not (zettel-workspace--adjacent-drawn "z" '("a" "b") '("a" "b") 1)))

(defmacro zettel-workspace-test-commands--with-family (family &rest body)
  "Run BODY with `zettel-workspace-roster-family-of' answering FAMILY for any name."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace-roster-family-of) (lambda (_) ,family)))
     ,@body))

(ert-deftest zettel-workspace-test-commands-aunt-target-lands-on-the-parents-next-sibling ()
  "A child steps to the sibling after its parent."
  (zettel-workspace-test-commands--with-family '(:parent "p" :siblings ("c1" "c2") :aunts ("o" "p" "q"))
    (should (equal (zettel-workspace--aunt-target "c1" '("o" "p" "c1" "c2" "q") 1) "q"))))

(ert-deftest zettel-workspace-test-commands-aunt-target-lands-on-the-parents-previous-sibling ()
  "A child steps back to the sibling before its parent."
  (zettel-workspace-test-commands--with-family '(:parent "p" :siblings ("c1" "c2") :aunts ("o" "p" "q"))
    (should (equal (zettel-workspace--aunt-target "c2" '("o" "p" "c1" "c2" "q") -1) "o"))))

(ert-deftest zettel-workspace-test-commands-aunt-target-falls-back-to-the-sibling-past-the-last-aunt ()
  "With no aunt that way, the step lands on the workspace's own sibling."
  (zettel-workspace-test-commands--with-family '(:parent "p" :siblings ("c1" "c2") :aunts ("o" "p"))
    (should (equal (zettel-workspace--aunt-target "c1" '("o" "p" "c1" "c2") 1) "c2"))))

(ert-deftest zettel-workspace-test-commands-aunt-target-of-a-top-level-workspace-is-its-sibling ()
  "A workspace with no parent steps to its sibling."
  (zettel-workspace-test-commands--with-family '(:parent nil :siblings ("a" "b" "c") :aunts nil)
    (should (equal (zettel-workspace--aunt-target "b" '("a" "b" "c") -1) "a"))))

(ert-deftest zettel-workspace-test-commands-aunt-target-with-neither-is-nil ()
  "With no aunt and no sibling that way there is no target."
  (zettel-workspace-test-commands--with-family '(:parent "p" :siblings ("c1") :aunts ("p"))
    (should-not (zettel-workspace--aunt-target "c1" '("p" "c1") 1))))

(ert-deftest zettel-workspace-test-commands-aunt-target-with-no-family-is-nil ()
  "A workspace the roster gives no family has no target."
  (zettel-workspace-test-commands--with-family nil
    (should-not (zettel-workspace--aunt-target "x" '("a") 1))))

(ert-deftest zettel-workspace-test-commands-aunt-walk-requests-the-aunt ()
  "`M-s-}' requests the parent's next sibling as a cycle switch, recorded as an
aunt walk."
  (zettel-workspace-test-commands--with-step '("p" "c1" "q") "c1" nil
    (zettel-workspace-test-commands--with-family '(:parent "p" :siblings ("c1") :aunts ("p" "q"))
      ;; Act
      (zettel-workspace-switch-aunt-next)
      ;; Assert
      (should (equal requests '(("q" cycle))))
      (should (member "elisp.commands.aunt-walk n=1 from=c1 target=q" records)))))

(ert-deftest zettel-workspace-test-commands-aunt-walk-steps-through-the-shared-helper ()
  "`M-s-{' / `M-s-}' go through `zettel-workspace--step-workspace-to', never a
hand-rolled request."
  ;; Arrange
  (let ((calls nil))
    (cl-letf (((symbol-function 'zettel-workspace--step-workspace-to)
               (lambda (n _target op trigger) (push (list n op trigger) calls))))
      ;; Act
      (zettel-workspace-switch-aunt-previous)
      (zettel-workspace-switch-aunt-next)
      ;; Assert
      (should (equal calls '((1 "aunt-walk" cycle) (-1 "aunt-walk" cycle)))))))

;;;; ---- s-[ / s-] walk the selection history ----

(defmacro zettel-workspace-test-commands--with-history (tabs hidden history current &rest body)
  "Run BODY with TABS on the roster, HIDDEN undrawn, HISTORY the workspaces
the user interacted with, most recent first.  CURRENT is shown.  Binds
`requests' to the (WS TRIGGER) pairs requested."
  (declare (indent 4))
  `(let* ((requests nil)
          (history ,history)
          ;; A CURRENT other than HISTORY's newest stands mid-walk: the walk
          ;; started from the newest, which leads the order while it runs.
          (zettel-workspace--recency-walk-origin
           (and history (not (equal ,current (car history))) (car history))))
     (cl-letf (((symbol-function 'zettel-workspace-roster-drawn-tab-order)
                (lambda () (cl-remove-if (lambda (name) (member name ,hidden)) ,tabs)))
               ;; Every workspace of the Open section is open, HIDDEN (a fold
               ;; hides it, so it holds no tab) included.
               ((symbol-function 'zettel-workspace-roster-unmerged-entries)
                (lambda ()
                  (mapcar (lambda (name) (list :name name :ref (list :id name) :section :repository))
                          ,tabs)))
               ((symbol-function 'zettel-workspace-roster-last-interacted-ms)
                (lambda (ws) (zettel-workspace-test-commands--history-ms history ws)))
               ((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,current))
               ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
               ((symbol-function 'zettel-workspace-host-pending-selection)
                (lambda () zettel-workspace-test-commands--pending))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (ws trigger) (push (list ws trigger) requests) t)))
       ,@body)))

(defmacro zettel-workspace-test-commands--with-working (states current &rest body)
  "Run BODY on bar a b c d with STATES, an alist of name to status arm, CURRENT
active."
  (declare (indent 2))
  `(zettel-workspace-test-commands--with-bar '("a" "b" "c" "d") ,current
     (cl-letf (((symbol-function 'zettel-workspace-status-tab-state)
                (lambda (ws) (cdr (assoc ws ,states)))))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-switch-working-right-skips-idle-tabs ()
  "`M-s-]' lands on the next working tab, passing idle ones."
  (zettel-workspace-test-commands--with-working '(("a" . :thinking) ("b" . :done) ("c" . :done) ("d" . :compacting)) "a"
    (zettel-workspace-switch-working-right)
    (should (equal zettel-workspace-test-commands--switched "d"))))

(ert-deftest zettel-workspace-test-commands-working-states-are-the-red-arms-and-the-vendor-waits ()
  "The working ring\='s arms are exactly the arms the color table paints red
and the turn\='s waits on the vendor."
  ;; Act / Assert
  (should (equal (sort (copy-sequence zettel-workspace--working-states) #'string<)
                 (sort (append (mapcar #'car (seq-filter (lambda (row) (equal (cdr row) "red"))
                                                         zettel-workspace-status-color-table))
                               (copy-sequence zettel-workspace-status-vendor-wait-arms))
                       #'string<))))

(ert-deftest zettel-workspace-test-commands-working-states-hold-every-turn-in-flight ()
  "Every arm of a turn in flight is a working state, and no other arm is."
  ;; Act / Assert
  (should (equal (sort (copy-sequence zettel-workspace--working-states) #'string<)
                 (sort (list :submitting :awaiting-response :thinking :vendor-silent
                             :clearing :compacting)
                       #'string<))))

(ert-deftest zettel-workspace-test-commands-switch-working-lands-on-a-request-awaiting-the-vendor ()
  "A tab whose request awaits the vendor='s answer is working: the walk lands on
it."
  (zettel-workspace-test-commands--with-working '(("a" . :thinking) ("b" . :done) ("c" . :awaiting-response)) "a"
    (zettel-workspace-switch-working-right)
    (should (equal zettel-workspace-test-commands--switched "c"))))

(ert-deftest zettel-workspace-test-commands-switch-working-lands-on-a-silent-vendor ()
  "A tab whose vendor went silent is still working: the walk lands on it."
  (zettel-workspace-test-commands--with-working '(("a" . :thinking) ("b" . :done) ("c" . :vendor-silent)) "a"
    (zettel-workspace-switch-working-right)
    (should (equal zettel-workspace-test-commands--switched "c"))))

(ert-deftest zettel-workspace-test-commands-switch-working-left-wraps ()
  "`M-s-[' from the first working tab wraps to the last."
  (zettel-workspace-test-commands--with-working '(("b" . :thinking) ("d" . :submitting)) "b"
    (zettel-workspace-switch-working-left)
    (should (equal zettel-workspace-test-commands--switched "d"))))

(ert-deftest zettel-workspace-test-commands-switch-working-from-idle-current ()
  "An idle current tab still steps to the nearest working tab."
  (zettel-workspace-test-commands--with-working '(("a" . :thinking) ("c" . :thinking)) "b"
    (zettel-workspace-switch-working-right)
    (should (equal zettel-workspace-test-commands--switched "c"))))

(ert-deftest zettel-workspace-test-commands-switch-working-alone-stays-put ()
  "With no other working tab the walk wraps back to the current tab."
  (zettel-workspace-test-commands--with-working '(("a" . :done)) "a"
    (zettel-workspace-switch-working-right)
    (should (equal zettel-workspace-test-commands--switched "a"))))

(ert-deftest zettel-workspace-test-commands-switch-working-includes-recently-prompted ()
  "An idle tab the user prompted within 15 minutes is in the working ring."
  (zettel-workspace-test-commands--with-working '(("a" . :thinking) ("b" . :done) ("c" . :done)) "a"
    (cl-letf (((symbol-function 'zettel-workspace--ws-get)
               (lambda (ws key) (and (equal ws "c") (eq key :composer-prompted-at)
                                     (- (float-time) 60)))))
      (zettel-workspace-switch-working-right)
      (should (equal zettel-workspace-test-commands--switched "c")))))

(ert-deftest zettel-workspace-test-commands-switch-working-skips-stale-prompted ()
  "An idle tab last prompted over 15 minutes ago is passed over."
  (zettel-workspace-test-commands--with-working '(("a" . :thinking) ("b" . :done) ("c" . :thinking)) "a"
    (cl-letf (((symbol-function 'zettel-workspace--ws-get)
               (lambda (ws key) (and (equal ws "b") (eq key :composer-prompted-at)
                                     (- (float-time) 1000)))))
      (zettel-workspace-switch-working-right)
      (should (equal zettel-workspace-test-commands--switched "c")))))

(ert-deftest zettel-workspace-test-commands-switch-older-lands-on-the-previously-viewed ()
  "`s-[' from the most recent goes to the workspace viewed before it."
  (zettel-workspace-test-commands--with-history '("a" "b" "c") nil '("c" "a" "b") "c"
    ;; Act
    (zettel-workspace-switch-older)
    ;; Assert
    (should (equal requests '(("a" recency-walk))))))

(ert-deftest zettel-workspace-test-commands-switch-older-again-goes-further-back ()
  "From a walk's landing, `s-[' steps one older along the unchanged history."
  (zettel-workspace-test-commands--with-history '("a" "b" "c") nil '("c" "a" "b") "a"
    ;; Act
    (zettel-workspace-switch-older)
    ;; Assert
    (should (equal requests '(("b" recency-walk))))))

(ert-deftest zettel-workspace-test-commands-switch-newer-walks-back-toward-the-most-recent ()
  "`s-]' steps toward the most recently viewed."
  (zettel-workspace-test-commands--with-history '("a" "b" "c") nil '("c" "a" "b") "b"
    ;; Act
    (zettel-workspace-switch-newer)
    ;; Assert
    (should (equal requests '(("a" recency-walk))))))

(ert-deftest zettel-workspace-test-commands-switch-older-wraps-past-the-oldest ()
  "`s-[' off the oldest wraps to the most recent, as `s-{' wraps."
  (zettel-workspace-test-commands--with-history '("a" "b" "c") nil '("c" "a" "b") "b"
    ;; Act
    (zettel-workspace-switch-older)
    ;; Assert
    (should (equal requests '(("c" recency-walk))))))

(ert-deftest zettel-workspace-test-commands-switch-newer-wraps-past-the-most-recent ()
  "`s-]' off the most recent wraps to the oldest."
  (zettel-workspace-test-commands--with-history '("a" "b" "c") nil '("c" "a" "b") "c"
    ;; Act
    (zettel-workspace-switch-newer)
    ;; Assert
    (should (equal requests '(("b" recency-walk))))))

(ert-deftest zettel-workspace-test-commands-recency-walk-steps-from-the-pending-request ()
  "A second press before the roster catches up steps from the first press's target."
  (let ((zettel-workspace-test-commands--pending "a"))
    (zettel-workspace-test-commands--with-history '("a" "b" "c") nil '("c" "a" "b") "c"
      ;; Act
      (zettel-workspace-switch-older)
      ;; Assert
      (should (equal requests '(("b" recency-walk)))))))

(ert-deftest zettel-workspace-test-commands-recency-walk-lands-on-a-workspace-a-fold-hides ()
  "A workspace the bar does not draw is a walk's landing: a fold hiding it is no
reason to skip it."
  (zettel-workspace-test-commands--with-history '("a" "hidden" "c") '("hidden") '("c" "hidden" "a") "c"
    ;; Act
    (zettel-workspace-switch-older)
    ;; Assert
    (should (equal requests '(("hidden" recency-walk))))))

(ert-deftest zettel-workspace-test-commands-recency-walk-from-a-hidden-current-keeps-its-place ()
  "A current workspace whose tab is hidden still steps from its place in the
history."
  (zettel-workspace-test-commands--with-history '("a" "hidden" "c") '("hidden") '("c" "hidden" "a") "hidden"
    ;; Act
    (zettel-workspace-switch-older)
    ;; Assert
    (should (equal requests '(("a" recency-walk))))))

(ert-deftest zettel-workspace-test-commands-recency-walk-orders-tabs-by-the-daemon ()
  "Tabs after the one shown follow by the daemon's interaction instant."
  (zettel-workspace-test-commands--with-history '("a" "b" "c") nil nil "c"
    (cl-letf (((symbol-function 'zettel-workspace-roster-last-interacted-ms)
               (lambda (ws) (pcase ws ("a" 100) ("b" 200)))))
      ;; Act
      (zettel-workspace-switch-older)
      ;; Assert
      (should (equal requests '(("b" recency-walk)))))))

(ert-deftest zettel-workspace-test-commands-recency-walk-on-an-empty-bar-is-a-no-op ()
  "With no tabs drawn there is nowhere to walk."
  (zettel-workspace-test-commands--with-history nil nil nil "c"
    ;; Act
    (zettel-workspace-switch-older)
    ;; Assert
    (should-not requests)))

(ert-deftest zettel-workspace-test-commands-recency-walk-steps-through-the-shared-helper ()
  "`s-[' / `s-]' go through `zettel-workspace--step-workspace-to', the one step
every chord takes."
  ;; Arrange
  (let ((calls nil))
    (cl-letf (((symbol-function 'zettel-workspace--step-workspace-to)
               (lambda (n _target op trigger &optional _ref-fn) (push (list n op trigger) calls)))
              ((symbol-function 'zettel-workspace-roster-unmerged-entries) (lambda () nil)))
      ;; Act
      (zettel-workspace-switch-older)
      (zettel-workspace-switch-newer)
      ;; Assert
      (should (equal calls '((-1 "recency-walk" recency-walk)
                             (1 "recency-walk" recency-walk)))))))

;;;; ---- A switch is a REQUEST; the roster moves the frame ----

(ert-deftest zettel-workspace-test-commands-cycle-steps-from-the-pending-request ()
  "A second press before the roster catches up steps from the FIRST press's
target, not from the tab still shown, so rapid presses walk the bar."
  ;; Arrange
  (let ((zettel-workspace-test-commands--pending "second"))
    (zettel-workspace-test-commands--with-bar '("first" "second" "third") "first"
      ;; Act
      (zettel-workspace-switch-right)
      ;; Assert
      (should (equal zettel-workspace-test-commands--switched "third")))))

(ert-deftest zettel-workspace-test-commands-cycle-steps-from-the-shown-tab-when-nothing-is-pending ()
  "With no request outstanding the step starts at the tab shown."
  ;; Arrange
  (let ((zettel-workspace-test-commands--pending nil))
    (zettel-workspace-test-commands--with-bar '("first" "second" "third") "second"
      ;; Act
      (zettel-workspace-switch-left)
      ;; Assert
      (should (equal zettel-workspace-test-commands--switched "first")))))

(ert-deftest zettel-workspace-test-commands-cycle-moves-no-frame-itself ()
  "Cycling requests the switch and never switches the frame locally."
  ;; Arrange
  (zettel-workspace-test-commands--with-bar '("first" "second") "first"
    ;; Act
    (zettel-workspace-switch-right)
    ;; Assert
    (should-not zettel-workspace-test-commands--local-switched)))

(ert-deftest zettel-workspace-test-commands-slot-chord-moves-no-frame-itself ()
  "A numeral requests the switch and never switches the frame locally."
  ;; Arrange
  (zettel-workspace-test-commands--with-bar '("first" "second") "first"
    ;; Act
    (zettel-workspace-switch-to-workspace 2)
    ;; Assert
    (should-not zettel-workspace-test-commands--local-switched)))

(ert-deftest zettel-workspace-test-commands-slot-chord-ignores-the-pending-request ()
  "A slot names an absolute tab, so a pending request does not shift it."
  ;; Arrange
  (let ((zettel-workspace-test-commands--pending "third"))
    (zettel-workspace-test-commands--with-bar '("first" "second" "third") "first"
      ;; Act
      (zettel-workspace-switch-to-workspace 2)
      ;; Assert
      (should (equal zettel-workspace-test-commands--switched "second")))))

;;;; ---- A switch is DURABLE in the log ----

;; The switch records were emitted on the `zettel-workspace--log' (debug) rung, and
;; the durable threshold is `info' by default, so every switch the user made
;; left NOTHING on disk: realtest 4 drove four real chords, every one of them
;; switched correctly, and not one of them could be read back afterwards.  A
;; switch is a user action and a lifecycle edge, so it records at `info'.

(defvar zettel-workspace-test-commands--info nil
  "Records the stubbed `zettel-workspace--info' rung received, as (WS . MESSAGE).")

(defmacro zettel-workspace-test-commands--capturing-info (&rest body)
  "Run BODY with the `info' and `debug' logging rungs captured separately."
  (declare (indent 0))
  `(let ((zettel-workspace-test-commands--info nil)
         (zettel-workspace-test-commands--debug nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                (lambda (ws fmt &rest args)
                  (push (cons ws (zettel-workspace-log-site-render fmt args))
                        zettel-workspace-test-commands--info)))
               ((symbol-function 'zettel-workspace--emit-log)
                (lambda (ws fmt &rest args)
                  (push (cons ws (zettel-workspace-log-site-render fmt args))
                        zettel-workspace-test-commands--debug))))
       ,@body)))

(defvar zettel-workspace-test-commands--debug nil
  "Records the stubbed `zettel-workspace--log' (debug) rung received.")

(defun zettel-workspace-test-commands--info-messages ()
  "The messages the `info' rung received, oldest first."
  (mapcar #'cdr (reverse zettel-workspace-test-commands--info)))

(defun zettel-workspace-test-commands--debug-messages ()
  "The messages the debug rung received, oldest first."
  (mapcar #'cdr (reverse zettel-workspace-test-commands--debug)))

(ert-deftest zettel-workspace-test-commands-cycle-right-records-its-target ()
  "Cycling right writes `elisp.commands.cycle n=1 target=<ws>'."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--with-bar '("first" "second" "third") "first"
      (zettel-workspace-switch-right))
    ;; Assert
    (should (member "elisp.commands.cycle n=1 from=first target=second"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-cycle-left-records-its-target ()
  "Cycling left writes `elisp.commands.cycle n=-1 target=<ws>'."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--with-bar '("first" "second" "third") "third"
      (zettel-workspace-switch-left))
    ;; Assert
    (should (member "elisp.commands.cycle n=-1 from=third target=second"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-cycle-is-never-recorded-on-the-debug-rung ()
  "The cycle record must not sit below the default durable threshold.
This is the defect itself: on `zettel-workspace--log' the record never reached
disk, so a switch the user made could not be read back."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--with-bar '("first" "second") "first"
      (zettel-workspace-switch-right))
    ;; Assert
    (should-not (cl-find-if (lambda (m) (string-prefix-p "elisp.commands.cycle " m))
                            (zettel-workspace-test-commands--debug-messages)))))

(ert-deftest zettel-workspace-test-commands-cycle-with-no-position-records-the-miss ()
  "A current workspace that is not on the bar records its no-op durably."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--with-bar '("first" "second") "elsewhere"
      (zettel-workspace-switch-right))
    ;; Assert
    (should (member "elisp.commands.cycle-no-position n=1 tabs=2 from=elsewhere"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-cycle-attributes-the-screened-log-name ()
  "The cycle record is attributed through `zettel-workspace--ws-log-name'.
The current workspace reaches the ladder from persp-mode, so a placeholder
that owns no sink is screened -- and then named by an explicit context
scope, never nil: a nil scope is refused by the ladder as a routing error
\(2026-10-03, a cycle pressed during startup)."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (cl-letf (((symbol-function 'zettel-workspace--ws-log-name) (lambda (_ws) nil)))
      (zettel-workspace-test-commands--with-bar '("first" "second") "first"
        (zettel-workspace-switch-right)))
    ;; Assert
    (should (equal '((:zettel-workspace-context "a cycle from a placeholder names no workspace"))
                   (delete-dups (mapcar #'car zettel-workspace-test-commands--info))))))

(ert-deftest zettel-workspace-test-commands-open-most-recent-records-its-target ()
  "The recent-workspace route records its target durably too."
  ;; Arrange
  (let ((zettel-workspace--opened-recent-cycle nil))
    ;; Act
    (zettel-workspace-test-commands--capturing-info
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "here"))
                ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
                ((symbol-function 'zettel-workspace--roster-recent-names)
                 (lambda () '("a")))
                ((symbol-function 'zettel-workspace-host-request-switch) (lambda (&rest _) nil)))
        (zettel-workspace-open-most-recent-workspace))
      ;; Assert
      (should (member "elisp.commands.open-most-recent target=a"
                      (zettel-workspace-test-commands--info-messages))))))

;;;; ---- SPC TAB p: swap with a drawn tab ----
;;
;; The slot checks live in `zettel-workspace--act-on-tab-slot', which the swap and
;; the move (SPC TAB P) share; the swap's tests exercise it through the swap.

(defvar zettel-workspace-test-commands--swapped nil
  "The (WS TARGET) pair a swap command requested, bound by `--placing'.")

(defmacro zettel-workspace-test-commands--swapping (tabs hidden current &rest body)
  "Run BODY on a bar of TABS, HIDDEN of them undrawn, with CURRENT active.
Binds `zettel-workspace-test-commands--swapped' to the (WS TARGET) pair
requested
of the daemon, nil when none was."
  (declare (indent 3))
  `(zettel-workspace-test-commands--swapping-past ,tabs ,hidden nil ,current ,@body))

(defmacro zettel-workspace-test-commands--swapping-past (tabs hidden held current &rest body)
  "As `zettel-workspace-test-commands--swapping', HELD tabs numbered but still
opening."
  (declare (indent 4))
  `(let ((zettel-workspace-test-commands--swapped nil))
     (cl-letf (((symbol-function 'zettel-workspace-verb-swap)
                (lambda (ws target) (setq zettel-workspace-test-commands--swapped (list ws target))))
               ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
               ((symbol-function 'message) (lambda (&rest _) nil)))
       (zettel-workspace-test-commands--with-numbered-bar ,tabs ,hidden ,held ,current ,@body))))

(ert-deftest zettel-workspace-test-commands-tab-slot-maps-digits ()
  "Digits 1-9 name slots 1-9 and 0 names slot 10."
  (should (equal (mapcar #'zettel-workspace--tab-slot '(?1 ?5 ?9 ?0))
                 '(1 5 9 10))))

(ert-deftest zettel-workspace-test-commands-read-tab-slot-reads-one-digit-key ()
  "The slot is read as ONE keystroke among the ten digits, needing no RET."
  ;; Arrange.
  (let (offered asked)
    (cl-letf (((symbol-function 'read-char-choice)
               (lambda (prompt chars &rest _) (setq offered chars asked prompt) ?0)))
      ;; Act / Assert.
      (should (= (zettel-workspace--read-tab-slot "Swap with tab") 10))
      (should (equal offered (number-sequence ?0 ?9)))
      (should (equal asked "Swap with tab (1-9, 0 = 10): ")))))

(ert-deftest zettel-workspace-test-commands-swap-reads-its-slot-interactively ()
  "The command's interactive spec is the one-digit reader."
  (should (equal (cadr (interactive-form 'zettel-workspace-workspace-swap))
                 '(list (zettel-workspace--read-tab-slot "Swap with tab")))))

(ert-deftest zettel-workspace-test-commands-swap-targets-the-nth-drawn-tab ()
  "Slot N counts the DRAWN tabs, and the current workspace swaps with it."
  (zettel-workspace-test-commands--swapping '("first" "second" "third") nil "first"
    (zettel-workspace-workspace-swap 3)
    (should (equal zettel-workspace-test-commands--swapped '("first" "third")))))

(ert-deftest zettel-workspace-test-commands-swap-counts-only-drawn-tabs ()
  "A hidden tab takes no slot, exactly as for the numeral chords."
  (zettel-workspace-test-commands--swapping '("first" "hidden" "third") '("hidden") "first"
    (zettel-workspace-workspace-swap 2)
    (should (equal zettel-workspace-test-commands--swapped '("first" "third")))))

(ert-deftest zettel-workspace-test-commands-swap-past-the-end-is-a-recorded-no-op ()
  "A slot the bar does not draw requests nothing and records the miss."
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--swapping '("first" "second") nil "first"
      (zettel-workspace-workspace-swap 10)
      (should-not zettel-workspace-test-commands--swapped))
    (should (member "elisp.commands.swap-out-of-range slot=10 last=2"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-swap-keeps-the-daemons-number-past-a-held-tab ()
  "A tab held for its open keeps its number, so slot 3 is still the daemon's 3."
  (zettel-workspace-test-commands--swapping-past '("first" "opening" "third") nil '("opening") "first"
    (zettel-workspace-workspace-swap 3)
    (should (equal zettel-workspace-test-commands--swapped '("first" "third")))))

(ert-deftest zettel-workspace-test-commands-swap-onto-a-held-tab-is-requested ()
  "A swap moves the daemon's arrangement, so a tab still opening is a target."
  (zettel-workspace-test-commands--swapping-past '("first" "opening") nil '("opening") "first"
    (zettel-workspace-workspace-swap 2)
    (should (equal zettel-workspace-test-commands--swapped '("first" "opening")))))

(ert-deftest zettel-workspace-test-commands-swap-on-its-own-slot-is-a-recorded-no-op ()
  "The current workspace's own slot requests nothing."
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--swapping '("first" "second") nil "second"
      (zettel-workspace-workspace-swap 2)
      (should-not zettel-workspace-test-commands--swapped))
    (should (member "elisp.commands.swap-own-slot slot=2 ws=second"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-swap-without-a-current-tab-is-a-recorded-no-op ()
  "A current workspace with no tab has no place to swap."
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--swapping '("first" "second") nil "main"
      (zettel-workspace-workspace-swap 1)
      (should-not zettel-workspace-test-commands--swapped))
    (should (member "elisp.commands.swap-no-tab current=main slot=1"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-swap-records-its-target ()
  "A swap request records `elisp.commands.swap slot=N ws=<ws> target=<ws>'."
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--swapping '("first" "second") nil "first"
      (zettel-workspace-workspace-swap 2))
    (should (member "elisp.commands.swap slot=2 ws=first target=second"
                    (zettel-workspace-test-commands--info-messages)))))

;;;; ---- The numerals index the drawn bar ----

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-lands-on-the-nth-tab ()
  "N counts from 1 along the DRAWN order, so 2 is the second tab."
  (zettel-workspace-test-commands--with-bar '("first" "second" "third") "first"
    (zettel-workspace-switch-to-workspace 2)
    (should (equal zettel-workspace-test-commands--switched "second"))))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-past-the-end-is-a-no-op ()
  "A slot the bar does not draw is reported, not switched to."
  (zettel-workspace-test-commands--with-bar '("first" "second") "first"
    (zettel-workspace-switch-to-workspace 3)
    (should-not zettel-workspace-test-commands--switched)))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-offers-only-drawn-names ()
  "The picker cannot offer a target a chord could not reach."
  (let ((offered nil))
    (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
               (lambda () '("main" "first" "second" "none")))
              ((symbol-function 'completing-read)
               (lambda (_prompt candidates &rest _) (setq offered candidates) "first")))
      (zettel-workspace-test-commands--with-bar '("first" "second") "first"
        (zettel-workspace-switch-to-workspace nil)
        (should (equal offered '("first" "second")))))))

(ert-deftest zettel-workspace-test-commands-last-numeral-lands-on-the-last-tab ()
  "`M-9' on a three-tab bar means the tab at the end of the bar."
  (zettel-workspace-test-commands--with-bar '("first" "second" "third") "first"
    (zettel-workspace-switch-to-workspace-9)
    (should (equal zettel-workspace-test-commands--switched "third"))))

(ert-deftest zettel-workspace-test-commands-last-numeral-on-a-long-bar-is-slot-nine ()
  "`M-9' on an eleven-tab bar is the ninth tab, not the last."
  (zettel-workspace-test-commands--with-bar
      '("t1" "t2" "t3" "t4" "t5" "t6" "t7" "t8" "t9" "t10" "t11") "t1"
    (zettel-workspace-switch-to-workspace-9)
    (should (equal zettel-workspace-test-commands--switched "t9"))))

(ert-deftest zettel-workspace-test-commands-switch-to-last-lands-on-the-last-tab ()
  "`M-0' on a three-tab bar lands on the tab at the end of the bar."
  (zettel-workspace-test-commands--with-bar '("first" "second" "third") "first"
    (zettel-workspace-switch-to-last-workspace)
    (should (equal zettel-workspace-test-commands--switched "third"))))

(ert-deftest zettel-workspace-test-commands-switch-to-last-reaches-past-slot-nine ()
  "`M-0' on an eleven-tab bar lands on the eleventh tab, past every slot chord."
  (zettel-workspace-test-commands--with-bar
      '("t1" "t2" "t3" "t4" "t5" "t6" "t7" "t8" "t9" "t10" "t11") "t1"
    (zettel-workspace-switch-to-last-workspace)
    (should (equal zettel-workspace-test-commands--switched "t11"))))

(ert-deftest zettel-workspace-test-commands-switch-to-last-skips-undrawn-tabs ()
  "`M-0' counts the DRAWN bar, so a hidden trailing tab is not the target."
  (zettel-workspace-test-commands--with-hidden-bar '("first" "second" "third") '("third") "first"
    (zettel-workspace-switch-to-last-workspace)
    (should (equal zettel-workspace-test-commands--switched "second"))))

(ert-deftest zettel-workspace-test-commands-switch-to-last-on-an-empty-bar-is-a-logged-no-op ()
  "`M-0' with no tabs drawn requests nothing and records the no-tabs miss."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--with-bar nil "first"
      (zettel-workspace-switch-to-last-workspace)
      ;; Assert
      (should-not zettel-workspace-test-commands--switched))
    (should (member "elisp.commands.switch-to-workspace-no-tabs n=1"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-last-tab-slot-is-the-bar-length ()
  "The last-tab slot is the count of DRAWN tabs."
  (zettel-workspace-test-commands--with-bar '("first" "second" "third") "first"
    (should (= (zettel-workspace--last-tab-slot) 3))))

(ert-deftest zettel-workspace-test-commands-last-tab-slot-on-an-empty-bar-is-one ()
  "An empty bar still answers slot 1, never 0."
  (zettel-workspace-test-commands--with-bar nil "first"
    (should (= (zettel-workspace--last-tab-slot) 1))))

;;;; ---- The numerals select the shown section's rows (B25) ----

(defvar zettel-workspace-test-commands--section-calls nil
  "The switch, show and reopen calls a section key made, oldest first.")

(defun zettel-workspace-test-commands--section-roster (section)
  "Return a roster showing SECTION, its Backlog and Recently Merged numbered.
The backlog's row 1 is clicked by `show', its row 2 by `select'; Recently
Merged names two targets."
  (list :section-menu (list :shown section :options nil)
        :backlog (list :backlog-rows
                       (list :rows
                             (list (list :row '(:workspace (:workspace (:id "b1" :dir "/w/b1"))
                                                :click (:arm :show :value nil))
                                         :key-number 1)
                                   (list :row '(:workspace (:workspace (:id "b2" :dir "/w/b2"))
                                                :click (:arm :select :value nil))
                                         :key-number 2))))
        :recently-merged (list :key-targets
                               '((:number 1 :workspace (:id "m1" :dir "/m/1"))
                                 (:number 2 :workspace (:id "m2" :dir "/m/2"))))))

(defun zettel-workspace-test-commands--note-section-call (call)
  "Append CALL to `zettel-workspace-test-commands--section-calls', keeping the
order made."
  (setq zettel-workspace-test-commands--section-calls
        (append zettel-workspace-test-commands--section-calls (list call))))

(defmacro zettel-workspace-test-commands--with-section (section &rest body)
  "Run BODY on a three-tab bar with SECTION shown, recording every selection.
The bar's tabs are numbered only while SECTION is `:open' (B25); the
switch, show and reopen boundaries record onto
`zettel-workspace-test-commands--section-calls'."
  (declare (indent 1))
  `(let ((zettel-workspace-roster-view (zettel-workspace-test-commands--section-roster ,section))
         (zettel-workspace-test-commands--section-calls nil))
     (zettel-workspace-test-commands--with-bar '("first" "second" "third") "first"
       (let ((zettel-workspace-roster--tab-numbers
              (and (eq ,section :open) zettel-workspace-roster--tab-numbers)))
         (cl-letf (((symbol-function 'zettel-workspace-host-request-switch)
                    (lambda (target trigger &rest _)
                      (if (stringp target)
                          (setq zettel-workspace-test-commands--switched target)
                        (zettel-workspace-test-commands--note-section-call
                         (list :switch-ref (plist-get target :id) trigger)))
                      t))
                   ((symbol-function 'zettel-workspace-verb-show-ref)
                    (lambda (ref) (zettel-workspace-test-commands--note-section-call (list :show (plist-get ref :id)))))
                   ((symbol-function 'zettel-workspace-host-editor-switch-count) (lambda () 4))
                   ((symbol-function 'zettel-workspace-verb-open)
                    (lambda (ref) (zettel-workspace-test-commands--note-section-call (list :open (plist-get ref :id)))))
                   ((symbol-function 'zettel-workspace-verbs-select-minted)
                    (lambda (ref dispatched-at &rest _)
                      (zettel-workspace-test-commands--note-section-call (list :land (plist-get ref :id) dispatched-at)))))
           ,@body)))))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-with-backlog-shown-runs-the-rows-show ()
  "With the Backlog shown, `M-1' shows the backlog row numbered 1, as its click
does."
  (zettel-workspace-test-commands--with-section :backlog
    (zettel-workspace-switch-to-workspace 1)
    (should (equal zettel-workspace-test-commands--section-calls '((:show "b1"))))
    (should-not zettel-workspace-test-commands--switched)))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-with-backlog-shown-selects-a-select-row ()
  "With the Backlog shown, `M-2' selects the row numbered 2 by its ref."
  (zettel-workspace-test-commands--with-section :backlog
    (zettel-workspace-switch-to-workspace 2)
    (should (equal zettel-workspace-test-commands--section-calls '((:switch-ref "b2" slot))))))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-with-merged-shown-reopens-the-target ()
  "With Recently Merged shown, `M-2' reopens the target numbered 2 and lands on it."
  (zettel-workspace-test-commands--with-section :recently-merged
    (zettel-workspace-switch-to-workspace 2)
    (should (equal zettel-workspace-test-commands--section-calls '((:open "m2") (:land "m2" 4))))))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-with-open-shown-is-unchanged ()
  "With Open shown, `M-2' lands on the bar's second tab as it always has."
  (zettel-workspace-test-commands--with-section :open
    (zettel-workspace-switch-to-workspace 2)
    (should (equal zettel-workspace-test-commands--switched "second"))
    (should-not zettel-workspace-test-commands--section-calls)))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-with-backlog-shown-past-its-rows-is-a-no-op ()
  "A number no backlog row carries selects nothing, as a press past the bar does."
  (zettel-workspace-test-commands--with-section :backlog
    (zettel-workspace-switch-to-workspace 3)
    (should-not zettel-workspace-test-commands--section-calls)
    (should-not zettel-workspace-test-commands--switched)))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-with-merged-shown-past-its-targets-records-out-of-range ()
  "A number no merged target carries records the out-of-range miss with the
section's last."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--with-section :recently-merged
      (zettel-workspace-switch-to-workspace 5))
    ;; Assert
    (should (member "elisp.commands.switch-to-workspace-out-of-range n=5 last=2 section=:recently-merged"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-with-an-unknown-click-is-an-error ()
  "A target whose click arm is unknown is refused loudly, logged at ERROR."
  (let ((errors nil))
    (zettel-workspace-test-commands--with-section :backlog
      (cl-letf (((symbol-function 'zettel-workspace-roster-section-key-target)
                 (lambda (&rest _) '(:number 1 :ref (:id "b1") :click :teleport)))
                ((symbol-function 'zettel-workspace--emit-error)
                 (lambda (_ws fmt &rest args) (push (zettel-workspace-log-site-render fmt args) errors))))
        (should-error (zettel-workspace-switch-to-workspace 1))
        (should-not zettel-workspace-test-commands--section-calls)))
    (should (equal errors
                   '("elisp.commands.switch-to-workspace-unknown-click n=1 section=:backlog id=b1 click=:teleport")))))

(ert-deftest zettel-workspace-test-commands-last-numeral-with-backlog-shown-is-its-last-row ()
  "`M-9' with the Backlog shown lands on its last numbered row, not the bar's."
  (zettel-workspace-test-commands--with-section :backlog
    (zettel-workspace-switch-to-workspace-9)
    (should (equal zettel-workspace-test-commands--section-calls '((:switch-ref "b2" slot))))))

(ert-deftest zettel-workspace-test-commands-last-tab-slot-with-an-empty-section-shown-is-one ()
  "A shown section with no numbered row still answers slot 1, never 0."
  (zettel-workspace-test-commands--with-section :recently-merged
    (setf (plist-get (plist-get zettel-workspace-roster-view :recently-merged) :key-targets) nil)
    (should (= (zettel-workspace--last-tab-slot) 1))))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-records-its-target ()
  "A numeral chord writes `elisp.commands.switch-to-workspace n=N target=<ws>'."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--with-bar '("first" "second" "third") "first"
      (zettel-workspace-switch-to-workspace 2))
    ;; Assert
    (should (member "elisp.commands.switch-to-workspace n=2 target=second"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-records-out-of-range ()
  "A press past the end of the bar records its miss durably."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--with-bar '("first" "second") "first"
      (zettel-workspace-switch-to-workspace 3))
    ;; Assert
    (should (member "elisp.commands.switch-to-workspace-out-of-range n=3 last=2"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-records-an-empty-bar ()
  "An empty bar records its no-op durably."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--with-bar nil "first"
      (zettel-workspace-switch-to-workspace 1))
    ;; Assert
    (should (member "elisp.commands.switch-to-workspace-no-tabs n=1"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-keeps-the-daemons-number-past-a-held-tab ()
  "A tab held for its open keeps its number, so the next tab is still the daemon's
3."
  (zettel-workspace-test-commands--with-numbered-bar '("first" "opening" "third") nil '("opening") "first"
    (zettel-workspace-switch-to-workspace 3)
    (should (equal zettel-workspace-test-commands--switched "third"))))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-on-a-held-tab-is-a-no-op ()
  "A tab still opening is not drawn on the bar, so its number key does nothing."
  (zettel-workspace-test-commands--with-numbered-bar '("first" "opening" "third") nil '("opening") "first"
    (zettel-workspace-switch-to-workspace 2)
    (should-not zettel-workspace-test-commands--switched)))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-records-a-held-tab ()
  "A press on a tab still opening records the tab it named."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (zettel-workspace-test-commands--with-numbered-bar '("first" "opening") nil '("opening") "first"
      (zettel-workspace-switch-to-workspace 2))
    ;; Assert
    (should (member "elisp.commands.switch-to-workspace-opening n=2 target=opening"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-switch-to-last-skips-a-held-trailing-tab ()
  "`M-0' lands on the last DRAWN tab when the daemon's last is still opening."
  (zettel-workspace-test-commands--with-numbered-bar '("first" "second" "opening") nil '("opening") "first"
    (zettel-workspace-switch-to-last-workspace)
    (should (equal zettel-workspace-test-commands--switched "second"))))

(ert-deftest zettel-workspace-test-commands-last-tab-slot-is-the-last-drawn-tabs-number ()
  "The last-tab slot is the daemon's number of the last drawn tab, past a held one."
  (zettel-workspace-test-commands--with-numbered-bar '("first" "opening" "third") nil '("opening") "first"
    (should (= (zettel-workspace--last-tab-slot) 3))))

(ert-deftest zettel-workspace-test-commands-numbered-tab-answers-a-drawn-tab ()
  "The tab at a daemon number is answered with its drawn mark."
  (let ((zettel-workspace-roster--tab-numbers '(("a" . 1) ("b" . 2))))
    (should (equal (zettel-workspace--numbered-tab 2 '("a" "b")) '("b" . t)))))

(ert-deftest zettel-workspace-test-commands-numbered-tab-answers-a-held-tab-undrawn ()
  "A numbered tab missing from the drawn order is answered undrawn."
  (let ((zettel-workspace-roster--tab-numbers '(("a" . 1) ("b" . 2))))
    (should (equal (zettel-workspace--numbered-tab 2 '("a")) '("b")))))

(ert-deftest zettel-workspace-test-commands-numbered-tab-is-nil-for-a-number-no-tab-has ()
  "A number the daemon gave no tab answers nil."
  (let ((zettel-workspace-roster--tab-numbers '(("a" . 1))))
    (should-not (zettel-workspace--numbered-tab 2 '("a")))))

(ert-deftest zettel-workspace-test-commands-last-drawn-tab-number-of-an-empty-bar-is-nil ()
  "An empty bar has no last number."
  (let ((zettel-workspace-roster--tab-numbers '(("a" . 1))))
    (should-not (zettel-workspace--last-drawn-tab-number nil))))

(defmacro zettel-workspace-test-commands--with-narrowed-bar (&rest body)
  "Run BODY on a bar drawing one, two and three, the keys narrowed to two and
three.
One is UNNUMBERED: drawn, with no number; two is 1 and three is 2."
  (declare (indent 0))
  `(zettel-workspace-test-commands--with-numbered-bar '("one" "two" "three") nil nil "one"
     (let ((zettel-workspace-roster--tab-numbers '(("two" . 1) ("three" . 2))))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-narrowed-m-1-reaches-the-member-numbered-1 ()
  "`M-1' on a narrowed bar lands on the tab the daemon numbers 1, past an
unnumbered one."
  (zettel-workspace-test-commands--with-narrowed-bar
    (zettel-workspace-switch-to-workspace 1)
    (should (equal zettel-workspace-test-commands--switched "two"))))

(ert-deftest zettel-workspace-test-commands-narrowed-m-3-reaches-no-unnumbered-tab ()
  "A slot past the narrowed members is a miss, though an unnumbered tab is drawn."
  (zettel-workspace-test-commands--with-narrowed-bar
    (zettel-workspace-switch-to-workspace 3)
    (should-not zettel-workspace-test-commands--switched)))

(ert-deftest zettel-workspace-test-commands-last-tab-slot-skips-an-unnumbered-trailing-tab ()
  "The last slot is the last NUMBERED drawn tab's, an unnumbered tab after it
skipped."
  (zettel-workspace-test-commands--with-numbered-bar '("one" "two" "three") nil nil "one"
    (let ((zettel-workspace-roster--tab-numbers '(("one" . 1) ("two" . 2))))
      (should (= (zettel-workspace--last-tab-slot) 2)))))

(ert-deftest zettel-workspace-test-commands-last-drawn-tab-number-of-an-all-unnumbered-bar-is-nil ()
  "A bar whose drawn tabs all carry no number has no last number."
  (let ((zettel-workspace-roster--tab-numbers '(("elsewhere" . 1))))
    (should-not (zettel-workspace--last-drawn-tab-number '("a" "b")))))

(ert-deftest zettel-workspace-test-commands-every-slot-gesture-resolves-through-numbered-tab ()
  "The chords and the swap both read a slot through
`zettel-workspace--numbered-tab'."
  (let ((asked nil))
    (cl-letf (((symbol-function 'zettel-workspace--numbered-tab)
               (lambda (n _drawn) (push n asked) nil))
              ((symbol-function 'zettel-workspace-verb-swap) #'ignore)
              ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws)))
      (zettel-workspace-test-commands--with-bar '("first" "second") "first"
        (zettel-workspace-switch-to-workspace 2)
        (zettel-workspace-workspace-swap 1))
      (should (equal asked '(1 2))))))

(ert-deftest zettel-workspace-test-commands-switch-to-workspace-records-the-picker-choice ()
  "The completing-read route records the workspace the user chose."
  ;; Arrange / Act
  (zettel-workspace-test-commands--capturing-info
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "second")))
      (zettel-workspace-test-commands--with-bar '("first" "second") "first"
        (zettel-workspace-switch-to-workspace nil)))
    ;; Assert
    (should (member "elisp.commands.switch-to-workspace-chosen ws=second"
                    (zettel-workspace-test-commands--info-messages)))))

(ert-deftest zettel-workspace-test-commands-switch-to-project-offers-no-pseudo-perspectives ()
  "The `SPC p p' switcher never offers \"main\" or \"none\" as a workspace.
Its local-workspace source is `zettel-workspace--live-ws-names', which excludes
persp-mode's own perspectives at the source, so the candidates are real
workspaces only."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((persp-nil-name "none")
          (+workspaces-main "main")
          (offered nil))
      (zettel-workspace--ws-put "none" :repl-state :inactive)
      (zettel-workspace--ws-put "main" :agent-state :idle)
      (zettel-workspace--ws-put "real-ws" :project-dir "/tmp/real")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt candidates &rest _)
                   (setq offered (all-completions "" candidates))
                   "real-ws"))
                ((symbol-function 'zettel-workspace-host-request-switch) (lambda (_ws _trigger) nil))
                ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil)))
        ;; Act
        (zettel-workspace-test-commands--with-merged-pages nil
          (zettel-workspace-switch-to-project)))
      ;; Assert
      (should (equal offered '("real-ws"))))))

(ert-deftest zettel-workspace-test-commands-switch-to-project-refuses-with-no-workspaces ()
  "With nothing known -- no roster row and nothing live -- there is
nothing to switch to."
  (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () nil))
            ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil)))
    (zettel-workspace-test-commands--with-merged-pages nil
      (should-error (zettel-workspace-switch-to-project) :type 'user-error))))

;;;; ---- The `SPC p p' switcher offers EVERY KNOWN workspace ----

;; The switcher used to complete over `zettel-workspace--live-ws-names': the
;; workspaces with a perspective standing in THIS Emacs.  A closed
;; workspace, one the daemon knows that no roster push has been reconciled
;; for yet, and one with no local perspective are all real and were all
;; unreachable.  The daemon's roster is the source of what exists, so it is
;; the source of the candidate list (owner ruling, 2026-09-20).

(defvar zettel-workspace-test-commands--offered nil
  "Candidate strings the stubbed picker was handed.")

(defvar zettel-workspace-test-commands--opened nil
  "The `WorkspaceRef' the stubbed `OpenWorkspace' verb was handed.")

(defvar zettel-workspace-test-commands--landed nil
  "The (REF . LANDER) the stubbed pending landing was registered with.")

(defvar zettel-workspace-test-commands--switched-ref nil
  "The `WorkspaceRef' whose switch was requested by its ref.")

(defvar zettel-workspace-test-commands--shown-ref nil
  "The `WorkspaceRef' the stubbed show-by-ref verb was handed.")

(defun zettel-workspace-test-commands--pick (answer)
  "Return a `completing-read' stub recording its candidates and answering ANSWER.
The switcher hands a function table (it states its columns as metadata),
so the recorded candidates are every name the table completes."
  (lambda (_prompt candidates &rest _)
    (setq zettel-workspace-test-commands--offered (all-completions "" candidates))
    answer))

(defmacro zettel-workspace-test-commands--switcher (rows live &rest body)
  "Run BODY with the roster carrying ROWS and LIVE the local live names.
Binds `zettel-workspace-test-commands--offered' to the candidate strings the
picker was handed, `--opened' to the ref `OpenWorkspace' was given,
`--landed' to the (REF . LANDER) the pending landing was registered with
and `--switched' to the workspace whose switch was requested of the daemon."
  (declare (indent 2))
  `(let ((zettel-workspace-roster-view (zettel-workspace-test-commands--roster ,rows))
         (zettel-workspace-test-commands--offered nil)
         (zettel-workspace-test-commands--opened nil)
         (zettel-workspace-test-commands--landed nil)
         (zettel-workspace-test-commands--switched nil)
         (zettel-workspace-test-commands--switched-ref nil)
         (zettel-workspace-test-commands--shown-ref nil))
     (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () ,live))
               ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
               ((symbol-function 'zettel-workspace--emit-log) (lambda (&rest _) nil))
               ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil))
               ((symbol-function 'zettel-workspace--emit-warn) (lambda (&rest _) nil))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (target _trigger &rest _)
                  (if (stringp target)
                      (setq zettel-workspace-test-commands--switched target)
                    (setq zettel-workspace-test-commands--switched-ref target))))
               ((symbol-function 'zettel-workspace-verb-show-ref)
                (lambda (ref) (setq zettel-workspace-test-commands--shown-ref ref)))
               ((symbol-function 'zettel-workspace-verb-open)
                (lambda (ref) (setq zettel-workspace-test-commands--opened ref)))
               ((symbol-function 'zettel-workspace-verbs-select-minted)
                (lambda (ref _dispatched-at &optional lander)
                  (setq zettel-workspace-test-commands--landed (cons ref lander)))))
       (zettel-workspace-test-commands--with-merged-pages nil
         ,@body))))

(ert-deftest zettel-workspace-test-commands-switcher-offers-a-closed-workspace ()
  "A workspace the user closed is a workspace you can switch to, so it is offered."
  ;; Arrange
  (zettel-workspace-test-commands--switcher
      (list (zettel-workspace-test-commands--closed-row "shut" :user 100)) nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "shut")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should (equal zettel-workspace-test-commands--offered '("shut" "repo"))))))

(ert-deftest zettel-workspace-test-commands-switcher-offers-a-workspace-with-no-tab-here ()
  "The daemon knows it and this Emacs has not reconciled it: still offered."
  ;; Arrange
  (zettel-workspace-test-commands--switcher
      (list (zettel-workspace-test-commands--row "fresh" "id-fresh" 100)) nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "fresh")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should (equal zettel-workspace-test-commands--offered '("fresh" "repo"))))))

(ert-deftest zettel-workspace-test-commands-switcher-selects-an-open-workspace-with-no-tab-here ()
  "Picking an open workspace this editor does not hold selects it by its ref, never
reopens it."
  ;; Arrange
  (zettel-workspace-test-commands--switcher
      (list (zettel-workspace-test-commands--row "folded" "id-folded" 100)) nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "folded")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should (equal (plist-get zettel-workspace-test-commands--switched-ref :id) "id-folded"))
      (should-not zettel-workspace-test-commands--opened))))

(ert-deftest zettel-workspace-test-commands-switcher-shows-a-backlogged-workspace-with-no-tab-here ()
  "Picking a backlogged workspace this editor does not hold shows it by its ref."
  ;; Arrange
  (zettel-workspace-test-commands--switcher nil nil
    (let ((zettel-workspace-roster-view
           (zettel-workspace-test-commands--roster nil (list (zettel-workspace-test-commands--row "hid" "id-hid" 100)))))
      (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
                ((symbol-function 'completing-read)
                 (zettel-workspace-test-commands--pick "hid")))
        ;; Act
        (zettel-workspace-switch-to-project)
        ;; Assert
        (should (equal (plist-get zettel-workspace-test-commands--shown-ref :id) "id-hid"))
        (should-not zettel-workspace-test-commands--switched-ref)
        (should-not zettel-workspace-test-commands--opened)))))

(ert-deftest zettel-workspace-test-commands-switcher-leaves-out-a-chat-thread-workspace ()
  "A live `chat/ID' thread workspace is no project, so `SPC p p' never offers it."
  ;; Arrange
  (zettel-workspace-test-commands--switcher nil '("local" "chat/abc123")
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
              ((symbol-function 'zettel-workspace--ws-get)
               (lambda (ws key) (and (eq key :thread) (equal ws "chat/abc123"))))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "local")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should (equal zettel-workspace-test-commands--offered '("local" "repo"))))))

(ert-deftest zettel-workspace-test-commands-switcher-offers-a-local-workspace-off-the-roster ()
  "A live local workspace no roster push carries yet is never dropped."
  ;; Arrange
  (zettel-workspace-test-commands--switcher nil '("local")
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
              ((symbol-function 'zettel-workspace--ws-get) (lambda (_ws _key) nil))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "local")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should (equal zettel-workspace-test-commands--offered '("local" "repo"))))))

(ert-deftest zettel-workspace-test-commands-switcher-lists-an-open-workspace-once ()
  "A roster row whose tab is standing here is ONE candidate, not two."
  ;; Arrange
  (zettel-workspace-test-commands--switcher
      (list (zettel-workspace-test-commands--row "here" "id-here" 100)) '("here")
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) "here"))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "here")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should (equal zettel-workspace-test-commands--offered '("here" "repo"))))))

(ert-deftest zettel-workspace-test-commands-switcher-leaves-an-open-workspace-unaffixed ()
  "An open workspace carries no affix: it is the ordinary case."
  ;; Arrange / Act
  (let ((alist (zettel-workspace--switch-display-alist
                '((:name "here" :dir "/tmp/here" :ref nil :ws "here" :state :open)))))
    ;; Assert
    (should (equal (mapcar #'car alist) '("here")))))

(ert-deftest zettel-workspace-test-commands-switcher-qualifies-a-colliding-name ()
  "Names collide across repos, and `completing-read' answers with the string."
  ;; Arrange / Act
  (let ((alist (zettel-workspace--switch-display-alist
                '((:name "api" :dir "/a/api" :ref nil :ws "api" :state :open)
                  (:name "api" :dir "/b/api" :ref nil :ws nil :state :finished)))))
    ;; Assert
    (should (equal (mapcar #'car alist) '("api [/a/api]" "api [/b/api]")))))

(ert-deftest zettel-workspace-test-commands-switcher-switches-to-an-open-workspace ()
  "An open workspace is a switch REQUEST and nothing more."
  ;; Arrange
  (zettel-workspace-test-commands--switcher
      (list (zettel-workspace-test-commands--row "here" "id-here" 100)) nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) "here"))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "here")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should (equal zettel-workspace-test-commands--switched "here")))))

(ert-deftest zettel-workspace-test-commands-switcher-never-opens-a-workspace-already-here ()
  "Switching to a standing tab must cost no daemon round trip at all."
  ;; Arrange
  (zettel-workspace-test-commands--switcher
      (list (zettel-workspace-test-commands--row "here" "id-here" 100)) nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) "here"))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "here")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should-not zettel-workspace-test-commands--opened))))

(ert-deftest zettel-workspace-test-commands-switcher-opens-a-workspace-with-no-tab ()
  "A workspace that is not here is reopened through `OpenWorkspace' itself."
  ;; Arrange
  (zettel-workspace-test-commands--switcher
      (list (zettel-workspace-test-commands--closed-row "shut" :user 100)) nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "shut")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should (equal (plist-get zettel-workspace-test-commands--opened :id) "id-shut")))))

(ert-deftest zettel-workspace-test-commands-switcher-lands-on-the-reopened-tab-by-identity ()
  "The tab arrives on the roster push, so the landing waits for it BY REF."
  ;; Arrange
  (zettel-workspace-test-commands--switcher
      (list (zettel-workspace-test-commands--closed-row "shut" :user 100)) nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "shut")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should (equal (plist-get (car zettel-workspace-test-commands--landed) :id) "id-shut"))
      (should (eq (cdr zettel-workspace-test-commands--landed)
                  #'zettel-workspace-verbs--land-on-tab)))))

(ert-deftest zettel-workspace-test-commands-switcher-opening-snapshots-the-switch-count ()
  "Opening an absent workspace lands only while the user stays put in Emacs."
  ;; Arrange
  (zettel-workspace-test-commands--switcher
      (list (zettel-workspace-test-commands--closed-row "shut" :user 100)) nil
    (let ((zettel-workspace-host--editor-switches 7)
          (dispatched nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
                ((symbol-function 'completing-read)
                 (zettel-workspace-test-commands--pick "shut"))
                ((symbol-function 'zettel-workspace-verbs-select-minted)
                 (lambda (_ref dispatched-at &optional _lander)
                   (setq dispatched dispatched-at))))
        ;; Act
        (zettel-workspace-switch-to-project)
        ;; Assert
        (should (eql dispatched 7))))))

(ert-deftest zettel-workspace-test-commands-switcher-refuses-a-candidate-with-no-ref ()
  "The ref is daemon-minted: a candidate without one cannot be opened."
  ;; Arrange
  (zettel-workspace-test-commands--switcher nil nil
    (cl-letf (((symbol-function 'zettel-workspace--switch-candidates)
               (lambda (&optional _all) '((:name "orphan" :dir nil :ref nil :ws nil :state :finished))))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "orphan")))
      ;; Act / Assert
      (should-error (zettel-workspace-switch-to-project) :type 'user-error))))

;;;; ---- `SPC p p' offers the current and recent workspaces ----

(defun zettel-workspace-test-commands--offered-by (command rows &optional backlogged merged)
  "Run COMMAND over a roster of ROWS, BACKLOGGED and MERGED; answer what it
offered.
MERGED are paged by the daemon
(`zettel-workspace-test-commands--with-merged-pages')."
  (let ((zettel-workspace-test-commands--offered nil)
        (zettel-workspace-roster-view (zettel-workspace-test-commands--roster rows backlogged merged)))
    (zettel-workspace-test-commands--with-merged-pages merged
     (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () nil))
              ((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
              ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace-verb-open) #'ignore)
              ((symbol-function 'zettel-workspace-verbs-select-minted) #'ignore)
              ((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (setq zettel-workspace-test-commands--offered (all-completions "" table))
                 (car zettel-workspace-test-commands--offered))))
      (funcall command)
      zettel-workspace-test-commands--offered))))

(ert-deftest zettel-workspace-test-commands-switcher-unbacklogs-a-chosen-backlogged-workspace ()
  "Choosing a backlogged workspace in `SPC p p' shows it rather than only
switching."
  ;; Arrange
  (let ((shown nil) (switched nil)
        (zettel-workspace-roster-view
         (zettel-workspace-test-commands--roster
          nil (list (zettel-workspace-test-commands--row "tucked" "id-tucked" 100)))))
    (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () nil))
              ((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) "tucked"))
              ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil))
              ((symbol-function 'completing-read) (lambda (_p table &rest _)
                                                    (car (all-completions "" table))))
              ((symbol-function 'zettel-workspace-verb-set-backlogged)
               (lambda (ws backlogged) (push (list ws backlogged) shown)))
              ((symbol-function 'zettel-workspace-host-request-switch)
               (lambda (ws _t) (setq switched ws))))
      ;; Act
      (zettel-workspace-test-commands--with-merged-pages nil
        (zettel-workspace-switch-to-project))
      ;; Assert
      (should (equal shown '(("tucked" nil))))
      (should-not switched))))

(ert-deftest zettel-workspace-test-commands-switcher-offers-open-backlogged-merged-and-user-closed ()
  "`SPC p p' offers the open, backlogged, merged and user-closed workspaces."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--row "open" "id-open" 100)
                    (zettel-workspace-test-commands--closed-row "mine" :user 500)))
        (backlogged (list (zettel-workspace-test-commands--row "tucked" "id-tucked" 100)))
        (merged (list (zettel-workspace-test-commands--merged-row "landed" 700))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-by
                    #'zettel-workspace-switch-to-project rows backlogged merged)))
      ;; Assert
      (should (equal (sort (copy-sequence offered) #'string<)
                     '("landed" "mine" "open" "repo" "tucked"))))))

(ert-deftest zettel-workspace-test-commands-switcher-offers-the-most-recently-selected-first ()
  "`SPC p p' offers every section's workspaces most recently selected first."
  ;; Arrange: update recency (last arg) deliberately disagrees with selection.
  (let ((rows (list (zettel-workspace-test-commands--row "stale" "id-stale" 100 nil 900)
                    (zettel-workspace-test-commands--row "fresh" "id-fresh" 900 nil 100)
                    (zettel-workspace-test-commands--closed-row "mine" :user 500 400)))
        (backlogged (list (zettel-workspace-test-commands--row "tucked" "id-tucked" 800 nil 100)))
        (merged (list (zettel-workspace-test-commands--merged-row "landed" 700 600))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-by
                    #'zettel-workspace-switch-to-project rows backlogged merged)))
      ;; Assert
      (should (equal offered '("fresh" "tucked" "landed" "mine" "stale" "repo"))))))

(ert-deftest zettel-workspace-test-commands-switcher-ranks-a-never-selected-workspace-last ()
  "A workspace with no last-selected instant sits below every selected one."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--row "never" "id-never" nil nil 900)
                    (zettel-workspace-test-commands--row "once" "id-once" 5 nil 1))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-by
                    #'zettel-workspace-switch-to-project rows)))
      ;; Assert
      ;; The never-selected lead walks before the never-selected member.
      (should (equal offered '("once" "repo" "never"))))))

(ert-deftest zettel-workspace-test-commands-switcher-keeps-roster-order-between-ties ()
  "Workspaces selected at the same instant keep the roster's own order."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--row "first" "id-first" 100 nil 300)
                    (zettel-workspace-test-commands--row "second" "id-second" 100 nil 900))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-by
                    #'zettel-workspace-switch-to-project rows)))
      ;; Assert
      (should (equal offered '("first" "second" "repo"))))))

(ert-deftest zettel-workspace-test-commands-switch-to-any-offers-the-most-recently-selected-first ()
  "`SPC p P' orders every known workspace most recently selected first too."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--closed-row "by-daemon" :daemon 200 300)
                    (zettel-workspace-test-commands--row "open" "id-open" 900 nil 100)))
        (merged (list (zettel-workspace-test-commands--merged-row "landed" 500 500))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-by
                    #'zettel-workspace-switch-to-any-workspace rows nil merged)))
      ;; Assert
      (should (equal offered '("open" "landed" "by-daemon" "repo"))))))

(ert-deftest zettel-workspace-test-commands-switch-by-recency-ranks-a-rowless-workspace-first ()
  "A live local workspace no roster push carries yet is the newest there is."
  ;; Arrange
  (let ((entries (list (list :name "known" :row (zettel-workspace-test-commands--row "known" "id-k" 900))
                       (list :name "registering" :row nil))))
    ;; Act
    (let ((ranked (zettel-workspace--switch-by-recency entries)))
      ;; Assert
      (should (equal (mapcar (lambda (e) (plist-get e :name)) ranked)
                     '("registering" "known"))))))

(ert-deftest zettel-workspace-test-commands-switcher-leaves-out-what-the-user-did-not-close ()
  "A workspace the daemon, an agent or a merge closed is left to `SPC p P'."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--closed-row "by-daemon" :daemon 500)
                    (zettel-workspace-test-commands--closed-row "by-agent" :agent 500)
                    (zettel-workspace-test-commands--closed-row "by-merge" :merge 500)
                    (zettel-workspace-test-commands--closed-row "mine" :user 500))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-by
                    #'zettel-workspace-switch-to-project rows)))
      ;; Assert
      (should (equal offered '("mine" "repo"))))))

(ert-deftest zettel-workspace-test-commands-switcher-leaves-out-a-close-with-no-record ()
  "A close that predates the daemon's record says nothing of who closed it."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--row "open" "id-open" 100)
                    (zettel-workspace-test-commands--closed-row "old" nil nil))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-by
                    #'zettel-workspace-switch-to-project rows)))
      ;; Assert
      (should (equal offered '("open" "repo"))))))

(ert-deftest zettel-workspace-test-commands-switcher-offers-the-25-most-recently-merged ()
  "Only the most recently merged are offered, newest first."
  ;; Arrange
  (let ((merged (cl-loop for i from 1 to 30
                         collect (zettel-workspace-test-commands--merged-row
                                  (format "m%02d" i) (* 1000 i)))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-by
                    #'zettel-workspace-switch-to-project nil nil merged)))
      ;; Assert
      ;; The limit, and the repository's never-selected lead after them.
      (should (= (length offered) (1+ zettel-workspace--switch-recent-limit)))
      (should (equal (car offered) "m30"))
      (should (equal (last offered 2) '("m06" "repo"))))))

(ert-deftest zettel-workspace-test-commands-switcher-reads-the-three-pages-of-the-recent-merges ()
  "`SPC p p' asks, in one request, for just the pages holding the 25 most recently
merged."
  ;; Arrange
  (let ((merged (cl-loop for i from 1 to 45
                         collect (zettel-workspace-test-commands--merged-row
                                  (format "m%02d" i) (* 1000 i)))))
    (let ((zettel-workspace-test-commands--reaches-read nil))
      ;; Act
      (zettel-workspace-test-commands--offered-by #'zettel-workspace-switch-to-project nil nil merged)
      ;; Assert
      (should (equal zettel-workspace-test-commands--reaches-read '((:arm :pages :value 3)))))))

(ert-deftest zettel-workspace-test-commands-switch-to-any-reads-every-merged-page ()
  "`SPC p P' asks, in one request, for every merged page to the last."
  ;; Arrange
  (let ((merged (cl-loop for i from 1 to 45
                         collect (zettel-workspace-test-commands--merged-row
                                  (format "m%02d" i) (* 1000 i)))))
    (let* ((zettel-workspace-test-commands--reaches-read nil)
           ;; Act
           (offered (zettel-workspace-test-commands--offered-by
                     #'zettel-workspace-switch-to-any-workspace nil nil merged)))
      ;; Assert
      (should (equal (list zettel-workspace-test-commands--reaches-read (length offered))
                     '(((:arm :to-last :value nil)) 46))))))

(ert-deftest zettel-workspace-test-commands-switcher-marks-a-paged-workspace-merged ()
  "A paged merged workspace keeps the merged section, so its line says merged."
  ;; Arrange
  (let ((zettel-workspace-roster-view (zettel-workspace-test-commands--roster nil)))
    (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () nil))
              ((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
      (zettel-workspace-test-commands--with-merged-pages
          (list (zettel-workspace-test-commands--merged-row "landed" 700))
        ;; Act
        (let ((entry (seq-find (lambda (entry) (equal (plist-get entry :name) "landed"))
                               (zettel-workspace--switch-candidates))))
          ;; Assert
          (should (equal (list (plist-get entry :name) (plist-get entry :section)
                               (zettel-workspace--switch-state-label entry))
                         '("landed" :merged "merged"))))))))

(ert-deftest zettel-workspace-test-commands-switcher-surfaces-a-merged-page-it-could-not-read ()
  "A merged page the daemon refuses fails the switcher loudly, offering nothing."
  ;; Arrange
  (let ((zettel-workspace-roster-view (zettel-workspace-test-commands--roster
                                 (list (zettel-workspace-test-commands--row "open" "id-open" 100))))
        (offered :never)
        (errors nil))
    (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () nil))
              ((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
              ((symbol-function 'zettel-workspace-verbs--conn) (lambda (&optional _ws) 'conn))
              ((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors))
              ((symbol-function 'zettel-workspace-rpc-list-merged-workspaces-sync)
               (lambda (&rest _) '(:arm :error :value (:cause (:arm :not-ready :value nil)))))
              ((symbol-function 'completing-read)
               (lambda (&rest _) (setq offered :asked) "open")))
      ;; Act
      (let ((err (should-error (zettel-workspace-switch-to-project)
                               :type 'zettel-workspace-roster-merged-error)))
        ;; Assert
        (should (equal (list (cdr err) offered errors)
                       '((0 "error-arm :not-ready") :never
                         ("elisp.roster.merged-page-failed: page=0 cause=error-arm :not-ready"))))))))

(ert-deftest zettel-workspace-test-commands-switcher-offers-the-25-most-recently-user-closed ()
  "Only the ones the user most recently closed are offered, newest first."
  ;; Arrange
  (let ((rows (cl-loop for i from 1 to 30
                       collect (zettel-workspace-test-commands--closed-row
                                (format "c%02d" i) :user (* 1000 i)))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-by
                    #'zettel-workspace-switch-to-project rows)))
      ;; Assert
      ;; The limit, and the repository's never-selected lead after them.
      (should (= (length offered) (1+ zettel-workspace--switch-recent-limit)))
      (should (equal (car offered) "c30"))
      (should (equal (last offered 2) '("c06" "repo"))))))

;;;; ---- `SPC p p' offers a recently closed workspace for a while ----

(defconst zettel-workspace-test-commands--now-ms (* 10 24 60 60 1000)
  "The instant the switcher's window tests read the roster at.")

(defconst zettel-workspace-test-commands--hour-ms (* 60 60 1000)
  "One hour, in ms.")

(defun zettel-workspace-test-commands--offered-at (rows &optional merged)
  "Answer what `SPC p p' offers over ROWS and MERGED, read at the tests' now."
  (cl-letf (((symbol-function 'zettel-workspace--now-unix-ms)
             (lambda () zettel-workspace-test-commands--now-ms)))
    (zettel-workspace-test-commands--offered-by #'zettel-workspace-switch-to-project rows nil merged)))

(defun zettel-workspace-test-commands--ago (ms)
  "Answer the epoch-ms instant MS before the tests' now."
  (- zettel-workspace-test-commands--now-ms ms))

(ert-deftest zettel-workspace-test-commands-switcher-offers-what-an-agent-closed-within-three-days ()
  "A workspace an agent closed under three days ago is offered."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--closed-row
                     "by-agent" :agent (zettel-workspace-test-commands--ago (* 71 zettel-workspace-test-commands--hour-ms))))))
    ;; Act / Assert
    (should (equal (zettel-workspace-test-commands--offered-at rows) '("by-agent" "repo")))))

(ert-deftest zettel-workspace-test-commands-switcher-offers-what-the-daemon-closed-within-three-days ()
  "A workspace the daemon closed under three days ago is offered."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--closed-row
                     "by-daemon" :daemon (zettel-workspace-test-commands--ago zettel-workspace-test-commands--hour-ms)))))
    ;; Act / Assert
    (should (equal (zettel-workspace-test-commands--offered-at rows) '("by-daemon" "repo")))))

(ert-deftest zettel-workspace-test-commands-switcher-leaves-out-what-an-agent-closed-three-days-ago ()
  "A workspace an agent closed three days ago or more is left to `SPC p P'."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--row "open" "id-open" 100)
                    (zettel-workspace-test-commands--closed-row
                     "by-agent" :agent (zettel-workspace-test-commands--ago zettel-workspace--switch-finished-window-ms)))))
    ;; Act / Assert
    (should (equal (zettel-workspace-test-commands--offered-at rows) '("open" "repo")))))

(ert-deftest zettel-workspace-test-commands-switcher-offers-what-a-merge-closed-within-a-day ()
  "A workspace a merge closed under a day ago is offered."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--closed-row
                     "by-merge" :merge (zettel-workspace-test-commands--ago (* 23 zettel-workspace-test-commands--hour-ms))))))
    ;; Act / Assert
    (should (equal (zettel-workspace-test-commands--offered-at rows) '("by-merge" "repo")))))

(ert-deftest zettel-workspace-test-commands-switcher-leaves-out-what-a-merge-closed-a-day-ago ()
  "A workspace a merge closed a day ago or more is left to `SPC p P'."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--row "open" "id-open" 100)
                    (zettel-workspace-test-commands--closed-row
                     "by-merge" :merge (zettel-workspace-test-commands--ago zettel-workspace--switch-merged-window-ms)))))
    ;; Act / Assert
    (should (equal (zettel-workspace-test-commands--offered-at rows) '("open" "repo")))))

(ert-deftest zettel-workspace-test-commands-switcher-offers-every-merge-within-a-day-past-the-limit ()
  "Every workspace merged under a day ago is offered, however many there are."
  ;; Arrange
  (let ((merged (cl-loop for i from 1 to 30
                         collect (zettel-workspace-test-commands--merged-row
                                  (format "m%02d" i) (zettel-workspace-test-commands--ago (* i 60 1000))))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-at nil merged)))
      ;; Assert
      ;; Every merge, and the repository's lead.
      (should (= (length offered) 31)))))

(ert-deftest zettel-workspace-test-commands-switcher-still-offers-the-limit-of-older-merges ()
  "Past a day, the most recently merged are still offered up to the limit."
  ;; Arrange
  (let ((merged (cl-loop for i from 1 to 30
                         collect (zettel-workspace-test-commands--merged-row
                                  (format "m%02d" i)
                                  (zettel-workspace-test-commands--ago (+ zettel-workspace--switch-merged-window-ms i))))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-at nil merged)))
      ;; Assert
      (should (= (length offered) (1+ zettel-workspace--switch-recent-limit)))
      (should (member "m01" offered))
      (should-not (member "m26" offered)))))

(ert-deftest zettel-workspace-test-commands-switcher-still-offers-an-older-user-close ()
  "Past three days, a workspace the user closed is still offered within the limit."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--closed-row
                     "mine" :user (zettel-workspace-test-commands--ago (* 2 zettel-workspace--switch-finished-window-ms))))))
    ;; Act / Assert
    (should (equal (zettel-workspace-test-commands--offered-at rows) '("mine" "repo")))))

(ert-deftest zettel-workspace-test-commands-switch-to-any-offers-every-known-workspace ()
  "`SPC p P' offers every known workspace, however it was closed."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--row "open" "id-open" 100)
                    (zettel-workspace-test-commands--closed-row "by-daemon" :daemon 500)
                    (zettel-workspace-test-commands--closed-row "old" nil nil)))
        (merged (cl-loop for i from 1 to 30
                         collect (zettel-workspace-test-commands--merged-row
                                  (format "m%02d" i) (* 1000 i)))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-by
                    #'zettel-workspace-switch-to-any-workspace rows nil merged)))
      ;; Assert
      (should (= (length offered) 34))
      (should (member "by-daemon" offered))
      (should (member "old" offered)))))

(ert-deftest zettel-workspace-test-commands-switch-entry-invariant-failed-logs-then-signals ()
  "The shared failure records the operation, the entry and what it lacks, then
signals."
  ;; Arrange
  (let ((logged nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (lambda (ws fmt &rest args) (push (list ws (zettel-workspace-log-site-render fmt args)) logged))))
      ;; Act
      (let ((err (should-error (zettel-workspace--switch-entry-invariant-failed
                                "some-op" '(:name "e1") "thing"))))
        ;; Assert
        (should (equal (cadr err) "zettel: switcher entry e1 has no thing"))
        (should (equal (cadr (car logged)) "elisp.commands.some-op: name=e1 has no thing"))
        (should (eq (car (car (car logged))) :zettel-workspace-central))))))

(ert-deftest zettel-workspace-test-commands-switch-rankings-share-the-invariant-failure ()
  "The switcher's most-recent ranking reports a broken entry through the shared
failure."
  ;; Arrange
  (let ((calls nil))
    (cl-letf (((symbol-function 'zettel-workspace--switch-entry-invariant-failed)
               (lambda (op _entry _missing) (push op calls) (error "stop"))))
      ;; Act
      (ignore-errors (zettel-workspace--switch-most-recent '((:name "x")) #'ignore))
      ;; Assert
      (should (equal (reverse calls) '("switch-most-recent"))))))

(ert-deftest zettel-workspace-test-commands-switcher-ranking-without-an-instant-fails-hard ()
  "An entry handed to the ranking with no instant is a violated invariant."
  ;; Arrange
  (let ((errors nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-into errors)))
      ;; Act / Assert
      (should-error (zettel-workspace--switch-most-recent
                     '((:name "no-instant")) (lambda (_entry) nil)))
      (should (string-match-p "name=no-instant has no instant" (car errors))))))

;;;; ---- The switcher's columns ----

(ert-deftest zettel-workspace-test-commands-switch-mark-of-a-closed-row-is-the-grey-dot ()
  "A closed workspace opens its line with the sidebar's grey dot."
  ;; Arrange
  (let ((entry (list :row (zettel-workspace-test-commands--closed-row "c" :user 1)
                     :section :repository)))
    ;; Act
    (let ((mark (zettel-workspace--switch-mark entry)))
      ;; Assert
      (should (equal mark "●"))
      (should (eq (get-text-property 0 'face mark) 'shadow)))))

(ert-deftest zettel-workspace-test-commands-switch-mark-of-a-merged-row-is-the-grey-dot ()
  "A merged workspace opens its line with the grey dot, not its green."
  ;; Arrange
  (let ((entry (list :row (zettel-workspace-test-commands--merged-row "m" 1) :section :merged)))
    ;; Act
    (let ((mark (zettel-workspace--switch-mark entry)))
      ;; Assert
      (should (equal mark "●"))
      (should (eq (get-text-property 0 'face mark) 'shadow)))))

(ert-deftest zettel-workspace-test-commands-switch-mark-of-a-backlogged-row-is-the-backlogged-ring ()
  "A backlogged workspace draws the backlogged ring in its status color."
  ;; Arrange
  (let ((entry (list :row (zettel-workspace-test-commands--row "h" "id-h" 1) :section :backlog)))
    ;; Act
    (let ((mark (zettel-workspace--switch-mark entry)))
      ;; Assert
      (should (equal mark zettel-workspace--switch-backlogged-glyph))
      (should (equal (get-text-property 0 'face mark)
                     (list :foreground (zettel-workspace-status-roster-mark-color :ready)))))))

(ert-deftest zettel-workspace-test-commands-switch-mark-of-an-open-row-is-its-sidebar-mark ()
  "An open workspace draws the sidebar's own mark for its status arm."
  ;; Arrange
  (let ((entry (list :row (zettel-workspace-test-commands--row "o" "id-o" 1) :section :repository)))
    ;; Act / Assert
    (should (equal-including-properties (zettel-workspace--switch-mark entry)
                                        (zettel-workspace-status-roster-mark :ready)))))

(ert-deftest zettel-workspace-test-commands-switch-mark-without-a-row-is-the-default-glyph ()
  "A live local workspace no push carries yet has no status to show."
  ;; Arrange / Act
  (let ((mark (zettel-workspace--switch-mark '(:row nil :section nil))))
    ;; Assert
    (should (equal mark zettel-workspace-ws-state-icon-default))
    (should (eq (get-text-property 0 'face mark) 'shadow))))

(ert-deftest zettel-workspace-test-commands-switch-state-label-names-the-section-first ()
  "Where a workspace sits outranks how it would open."
  (should (equal (zettel-workspace--switch-state-label '(:section :backlog :state :open)) "backlogged"))
  (should (equal (zettel-workspace--switch-state-label '(:section :merged :state :finished)) "merged"))
  (should (equal (zettel-workspace--switch-state-label '(:section :repository :state :finished)) "finished"))
  (should (equal (zettel-workspace--switch-state-label '(:section :repository :state :not-here)) "not open here"))
  (should (equal (zettel-workspace--switch-state-label '(:section nil :state :open)) "")))

(ert-deftest zettel-workspace-test-commands-switch-state-label-merged-is-the-merge-purple ()
  "The merged label is drawn in the merge purple every surface shares."
  ;; Arrange / Act
  (let ((label (zettel-workspace--switch-state-label '(:section :merged :state :finished))))
    ;; Assert
    (should (equal (get-text-property 0 'face label)
                   (list :foreground zettel-workspace--color-merging-purple)))))

(ert-deftest zettel-workspace-test-commands-switch-state-label-others-take-no-face ()
  "Every label but merged is plain text."
  (dolist (entry '((:section :backlog :state :open)
                   (:section :repository :state :finished)
                   (:section :repository :state :not-here)))
    (should-not (text-properties-at 0 (zettel-workspace--switch-state-label entry)))))

(ert-deftest zettel-workspace-test-commands-switch-turn-age-reads-the-durable-instant ()
  "The age column is how long ago the last turn ended, in the shared format."
  ;; Arrange
  (let ((row (append (list :last-turn-ended '(:at-ms 0))
                     (zettel-workspace-test-commands--row "a" "id-a" 1))))
    ;; Act / Assert
    (should (equal (zettel-workspace--switch-turn-age (list :row row) (* 1000 600))
                   (zettel-workspace-format-age 0 (* 1000 600))))))

(ert-deftest zettel-workspace-test-commands-switch-turn-age-without-a-turn-says-so ()
  "A workspace none of whose turns ended shows no age."
  ;; Arrange
  (let ((row (zettel-workspace-test-commands--row "a" "id-a" 1)))
    ;; Act / Assert
    (should (equal (zettel-workspace--switch-turn-age (list :row row) 1000) "no turn yet"))))

(ert-deftest zettel-workspace-test-commands-switch-commits-column ()
  "The commit column states the daemon's count, and nothing without one."
  (cl-flet ((with-count (count)
              (let ((row (zettel-workspace-test-commands--row "a" "id-a" 1)))
                (plist-put row :detail (list :commits (and count (list :count count))))
                (zettel-workspace--switch-commits (list :row row)))))
    (should (equal (with-count nil) ""))
    (should (equal (with-count 0) "0 commits"))
    (should (equal (with-count 1) "1 commit"))
    (should (equal (with-count 7) "7 commits"))))

;;;; ---- The switcher's summary column ----

(defun zettel-workspace-test-commands--summarized-row (name id summary)
  "Return a roster row for NAME, ID whose detail states SUMMARY."
  (let ((row (zettel-workspace-test-commands--row name id 1)))
    (plist-put row :detail (list :branch nil :parent-branch nil
                                 :summary (list :text summary)))))

(ert-deftest zettel-workspace-test-commands-switch-candidate-carries-the-summary-invisibly ()
  "A summarized workspace's candidate is its name, then its summary, invisible."
  ;; Arrange
  (let ((entry (list :row (zettel-workspace-test-commands--summarized-row "ws" "id-ws" "Fix the footer"))))
    ;; Act
    (let ((candidate (zettel-workspace--switch-candidate "ws" entry)))
      ;; Assert
      (should (equal (substring-no-properties candidate) "ws Fix the footer"))
      (should-not (get-text-property 0 'invisible candidate))
      (should (eq (get-text-property 2 'invisible candidate) t))
      (should (eq (get-text-property (1- (length candidate)) 'invisible candidate) t)))))

(ert-deftest zettel-workspace-test-commands-switch-candidate-without-a-summary-is-the-name ()
  "A workspace with no summary, or no row at all, is its name alone."
  ;; Arrange
  (let ((summaryless (list :row (zettel-workspace-test-commands--row "ws" "id-ws" 1)))
        (rowless (list :row nil)))
    ;; Act / Assert
    (should (equal-including-properties (zettel-workspace--switch-candidate "ws" summaryless) "ws"))
    (should (equal-including-properties (zettel-workspace--switch-candidate "ws" rowless) "ws"))))

(ert-deftest zettel-workspace-test-commands-switch-visible-name-drops-the-summary ()
  "The visible name is the candidate up to its invisible summary."
  ;; Arrange
  (let ((entry (list :row (zettel-workspace-test-commands--summarized-row "ws" "id-ws" "Fix it"))))
    ;; Act / Assert
    (should (equal (zettel-workspace--switch-visible-name
                    (zettel-workspace--switch-candidate "ws" entry))
                   "ws"))
    (should (equal (zettel-workspace--switch-visible-name "plain") "plain"))))

(ert-deftest zettel-workspace-test-commands-switch-display-alist-makes-the-summary-searchable ()
  "The display alist's string carries the summary, so input on it narrows."
  ;; Arrange
  (let* ((row (zettel-workspace-test-commands--summarized-row "ws" "id-ws" "Fix the footer"))
         (alist (zettel-workspace--switch-display-alist
                 (list (list :name "ws" :dir "/tmp/ws" :row row :state :open)
                       (list :name "other" :dir "/tmp/other" :state :open))))
         (table (zettel-workspace--switch-table alist 0)))
    ;; Act
    (let ((completion-styles '(substring)))
      (let ((matches (completion-all-completions "footer" table nil 6)))
        ;; Assert
        (when (consp matches) (setcdr (last matches) nil))
        (should (equal (mapcar #'substring-no-properties matches)
                       '("ws Fix the footer")))))))

(defun zettel-workspace-test-commands--repository-row (name id repository &optional summary)
  "Return a roster row for NAME, ID of REPOSITORY, stating SUMMARY when given."
  (let ((row (if summary
                 (zettel-workspace-test-commands--summarized-row name id summary)
               (zettel-workspace-test-commands--row name id 1))))
    (plist-put row :repository (list :name repository))))

(ert-deftest zettel-workspace-test-commands-switch-candidate-carries-the-repository-before-the-summary ()
  "A workspace's candidate is its name, then its repository and summary, invisible."
  ;; Arrange
  (let ((entry (list :row (zettel-workspace-test-commands--repository-row
                           "ws" "id-ws" "explanation-engine" "Fix it"))))
    ;; Act
    (let ((candidate (zettel-workspace--switch-candidate "ws" entry)))
      ;; Assert
      (should (equal (substring-no-properties candidate) "ws explanation-engine Fix it"))
      (should-not (get-text-property 1 'invisible candidate))
      (should (eq (get-text-property 2 'invisible candidate) t))
      (should (eq (get-text-property (1- (length candidate)) 'invisible candidate) t)))))

(ert-deftest zettel-workspace-test-commands-switch-candidate-carries-the-repository-without-a-summary ()
  "A workspace with a repository and no summary carries the repository alone."
  ;; Arrange
  (let ((entry (list :row (zettel-workspace-test-commands--repository-row "ws" "id-ws" "doom"))))
    ;; Act
    (let ((candidate (zettel-workspace--switch-candidate "ws" entry)))
      ;; Assert
      (should (equal (substring-no-properties candidate) "ws doom"))
      (should (equal (zettel-workspace--switch-visible-name candidate) "ws")))))

(ert-deftest zettel-workspace-test-commands-switch-display-alist-makes-the-repository-searchable ()
  "Typing a repository keeps its workspaces and any other naming it, nothing else."
  ;; Arrange
  (let* ((alist (zettel-workspace--switch-display-alist
                 (list (list :name "in-repo" :dir "/tmp/in-repo" :state :open
                             :row (zettel-workspace-test-commands--repository-row
                                   "in-repo" "id-in" "explanation-engine"))
                       (list :name "explanation-engine-port" :dir "/tmp/port" :state :open
                             :row (zettel-workspace-test-commands--repository-row
                                   "explanation-engine-port" "id-port" "doom"))
                       (list :name "elsewhere" :dir "/tmp/elsewhere" :state :open
                             :row (zettel-workspace-test-commands--repository-row
                                   "elsewhere" "id-else" "doom")))))
         (table (zettel-workspace--switch-table alist 0)))
    ;; Act
    (let ((completion-styles '(substring)))
      (let ((matches (completion-all-completions "explanation-engine" table nil 18)))
        ;; Assert
        (when (consp matches) (setcdr (last matches) nil))
        (should (equal (sort (mapcar #'substring-no-properties matches) #'string<)
                       '("explanation-engine-port doom" "in-repo explanation-engine")))))))

(ert-deftest zettel-workspace-test-commands-switch-repository-column-is-the-repository-name ()
  "The repository column is the row's repository name."
  (should (equal (zettel-workspace--switch-repository
                  (list :row (zettel-workspace-test-commands--repository-row "ws" "id-ws" "doom")))
                 "doom")))

(ert-deftest zettel-workspace-test-commands-switch-repository-column-without-a-repository-is-empty ()
  "A row stating no repository, or a workspace with no row, draws an empty column."
  (should (equal (zettel-workspace--switch-repository
                  (list :row (zettel-workspace-test-commands--row "ws" "id-ws" 1)))
                 ""))
  (should (equal (zettel-workspace--switch-repository (list :row nil)) "")))

(ert-deftest zettel-workspace-test-commands-switch-affixation-draws-the-repository-first-padded ()
  "The repository is the first column, padded to the widest repository offered."
  ;; Arrange
  (let* ((alist (zettel-workspace--switch-display-alist
                 (list (list :name "a" :dir "/tmp/a" :section :repository :state :open
                             :row (zettel-workspace-test-commands--repository-row
                                   "a" "id-a" "doom"))
                       (list :name "b" :dir "/tmp/b" :section :repository :state :open
                             :row (zettel-workspace-test-commands--repository-row
                                   "b" "id-b" "explanation-engine")))))
         (affix (zettel-workspace--switch-affixation alist 0)))
    ;; Act
    (let ((short (nth 2 (car (funcall affix (list (car (nth 0 alist)))))))
          (long (nth 2 (car (funcall affix (list (car (nth 1 alist))))))))
      ;; Assert
      (should (string-prefix-p (concat "doom" (make-string 15 ?\s))
                               (substring-no-properties short 1)))
      (should (string-prefix-p "explanation-engine "
                               (substring-no-properties long 1)))
      (should (= (length short) (length long))))))

(ert-deftest zettel-workspace-test-commands-switch-summary-column-is-the-canonical-purple ()
  "The summary column draws the summary in the purple the topbar draws it in."
  ;; Arrange
  (let ((entry (list :row (zettel-workspace-test-commands--summarized-row "ws" "id-ws" "Fix it"))))
    ;; Act
    (let ((column (zettel-workspace--switch-summary entry)))
      ;; Assert
      (should (equal (substring-no-properties column) "Fix it"))
      (should (equal (get-text-property 0 'face column)
                     (list :foreground zettel-workspace--color-merging-purple))))))

(ert-deftest zettel-workspace-test-commands-switch-summary-column-without-a-summary-is-empty ()
  "A workspace with no summary draws an empty summary column."
  (should (equal (zettel-workspace--switch-summary
                  (list :row (zettel-workspace-test-commands--row "ws" "id-ws" 1)))
                 ""))
  (should (equal (zettel-workspace--switch-summary (list :row nil)) "")))

(ert-deftest zettel-workspace-test-commands-switch-affixation-draws-the-summary-last ()
  "The summary is the line's last column, purple over the annotation face."
  ;; Arrange
  (let* ((row (zettel-workspace-test-commands--summarized-row "ws" "id-ws" "Fix it"))
         (alist (zettel-workspace--switch-display-alist
                 (list (list :name "ws" :dir "/tmp/ws" :row row :section :repository
                             :state :open))))
         (affix (zettel-workspace--switch-affixation alist 0)))
    ;; Act
    (let* ((columns (nth 2 (car (funcall affix (list (caar alist))))))
           (at (string-match "Fix it\\'" columns)))
      ;; Assert
      (should at)
      (should (equal (get-text-property at 'face columns)
                     (list (list :foreground zettel-workspace--color-merging-purple)
                           'completions-annotations))))))

(ert-deftest zettel-workspace-test-commands-switch-affixation-aligns-past-the-visible-name ()
  "The columns align past the longest visible name, never past a summary."
  ;; Arrange
  (let* ((row (zettel-workspace-test-commands--summarized-row "ws" "id-ws" "A very long summary"))
         (alist (zettel-workspace--switch-display-alist
                 (list (list :name "ws" :dir "/tmp/ws" :row row :section :repository
                             :state :open))))
         (affix (zettel-workspace--switch-affixation alist 0)))
    ;; Act
    (let ((columns (nth 2 (car (funcall affix (list (caar alist)))))))
      ;; Assert
      (should (equal (get-text-property 0 'display columns)
                     `(space :align-to ,(+ 4 (string-width "ws"))))))))

(ert-deftest zettel-workspace-test-commands-switcher-chooses-a-summarized-workspace ()
  "Choosing a summarized workspace's line switches to that workspace."
  ;; Arrange
  (zettel-workspace-test-commands--switcher
      (list (zettel-workspace-test-commands--summarized-row "here" "id-here" "Fix it")) nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) "here"))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "here Fix it")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should (equal zettel-workspace-test-commands--offered '("here Fix it" "repo")))
      (should (equal zettel-workspace-test-commands--switched "here")))))

(ert-deftest zettel-workspace-test-commands-switch-affixation-draws-mark-and-columns ()
  "Each line is its mark, its name, and its columns past the longest name."
  ;; Arrange
  (let* ((row (append (list :last-turn-ended '(:at-ms 0))
                      (zettel-workspace-test-commands--row "short" "id-s" 1)))
         (alist (list (cons "short" (list :row row :section :repository :state :open))
                      (cons "a-longer-name" (list :row nil :section nil :state :open))))
         (affix (zettel-workspace--switch-affixation alist (* 1000 120))))
    ;; Act
    (let ((line (car (funcall affix '("short")))))
      ;; Assert
      (should (equal (nth 0 line) "short"))
      (should (equal (nth 1 line) (concat (zettel-workspace-status-roster-mark :ready) " ")))
      (should (equal (get-text-property 0 'display (nth 2 line))
                     `(space :align-to ,(+ 4 (string-width "a-longer-name")))))
      (should (string-match-p "2m ago" (nth 2 line))))))

(defun zettel-workspace-test-commands--prioritized-row (name id level)
  "Return a decoded roster row for NAME whose name wears priority LEVEL."
  (let ((row (zettel-workspace-test-commands--row name id 1)))
    (plist-put row :name (list :text name :prefix (list :priority level)))))

(ert-deftest zettel-workspace-test-commands-switch-affixation-draws-the-prefix-after-the-mark ()
  "A prioritized name's icon is drawn after the mark, before the name."
  ;; Arrange
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
    (let* ((row (zettel-workspace-test-commands--prioritized-row "ws" "id-ws" "p1"))
           (alist (list (cons "ws" (list :row row :section :repository :state :open))))
           (affix (zettel-workspace--switch-affixation alist 0)))
      ;; Act
      (let ((line (car (funcall affix '("ws")))))
        ;; Assert: the candidate stays the name alone.
        (should (equal (nth 0 line) "ws"))
        (should (equal (substring-no-properties (nth 1 line))
                       (concat (zettel-workspace-status-roster-mark :ready) " P1 ")))))))

(ert-deftest zettel-workspace-test-commands-switch-name-prefix-is-the-shared-drawing ()
  "The switcher draws the prefix through `zettel-workspace-name-prefix-string'."
  ;; Arrange
  (let ((row (zettel-workspace-test-commands--prioritized-row "ws" "id-ws" "p2"))
        drawn)
    (cl-letf (((symbol-function 'zettel-workspace-name-prefix-string)
               (lambda (prefix &rest _) (setq drawn prefix) "ICON")))
      ;; Act / Assert
      (should (equal (zettel-workspace--switch-name-prefix (list :row row)) "ICON "))
      (should (equal drawn '(:priority "p2"))))))

(ert-deftest zettel-workspace-test-commands-switch-name-prefix-of-a-plain-or-rowless-entry-is-empty ()
  "A name wearing no prefix, or an entry with no row yet, draws none."
  (should (equal (zettel-workspace--switch-name-prefix
                  (list :row (zettel-workspace-test-commands--row "ws" "id-ws" 1)))
                 ""))
  (should (equal (zettel-workspace--switch-name-prefix (list :row nil)) "")))

(ert-deftest zettel-workspace-test-commands-switch-affixation-aligns-past-the-prefixed-name ()
  "The columns align past the widest prefix and name together."
  ;; Arrange
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
    (let* ((row (zettel-workspace-test-commands--prioritized-row "ws" "id-ws" "p05"))
           (alist (list (cons "ws" (list :row row :section :repository :state :open))))
           (affix (zettel-workspace--switch-affixation alist 0)))
      ;; Act
      (let ((columns (nth 2 (car (funcall affix '("ws"))))))
        ;; Assert
        (should (equal (get-text-property 0 'display columns)
                       `(space :align-to ,(+ 4 (string-width "P0.5 ws")))))))))

(defun zettel-workspace-test-commands--acked-row (name id)
  "Return a decoded roster row for NAME whose name wears the emoji-ack glyph."
  (let ((row (zettel-workspace-test-commands--row name id 1)))
    (plist-put row :name (list :text name :prefix (list :emoji-ack "👍")))))

(ert-deftest zettel-workspace-test-commands-switch-affixation-draws-the-glyph-before-the-name ()
  "An emoji-ack workspace's line draws its glyph after the mark, the
candidate staying the name alone."
  ;; Arrange
  (let* ((row (zettel-workspace-test-commands--acked-row "acked" "id-a"))
         (alist (list (cons "acked" (list :row row :section :repository :state :open))))
         (affix (zettel-workspace--switch-affixation alist 0)))
    ;; Act
    (let ((line (car (funcall affix '("acked")))))
      ;; Assert
      (should (equal (nth 0 line) "acked"))
      (should (equal (nth 1 line) (concat (zettel-workspace-status-roster-mark :ready) " "
                                          (zettel-workspace-name-prefix-string '(:emoji-ack "👍")) " "))))))

(ert-deftest zettel-workspace-test-commands-switch-affixation-draws-no-glyph-for-a-plain-name ()
  "A workspace whose name wears no prefix draws its mark alone before it."
  ;; Arrange
  (let* ((alist (list (cons "plain" (list :row (zettel-workspace-test-commands--row "plain" "id-p" 1)
                                          :section :repository :state :open))))
         (affix (zettel-workspace--switch-affixation alist 0)))
    ;; Act
    (let ((line (car (funcall affix '("plain")))))
      ;; Assert
      (should (equal (nth 1 line) (concat (zettel-workspace-status-roster-mark :ready) " "))))))

(ert-deftest zettel-workspace-test-commands-switch-affixation-draws-both-marks-in-order ()
  "A prioritized emoji-ack name draws the priority icon, then the glyph."
  ;; Arrange
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil))
            ((symbol-function 'zettel-workspace-name-glyph-height) (lambda (&rest _) nil)))
    (let* ((row (zettel-workspace-test-commands--row "both" "id-b" 1))
           (row (plist-put row :name (list :text "both" :prefix (list :priority "p1" :emoji-ack "👍"))))
           (alist (list (cons "both" (list :row row :section :repository :state :open))))
           (affix (zettel-workspace--switch-affixation alist 0)))
      ;; Act
      (let ((line (car (funcall affix '("both")))))
        ;; Assert
        (should (equal (substring-no-properties (nth 1 line))
                       (concat (zettel-workspace-status-roster-mark :ready) " P1 👍 ")))))))

(ert-deftest zettel-workspace-test-commands-switch-affixation-keeps-the-merged-purple ()
  "A merged row's state column keeps its purple over the annotation face."
  ;; Arrange
  (let* ((alist (list (cons "m" (list :row nil :section :merged :state :finished))))
         (affix (zettel-workspace--switch-affixation alist 0)))
    ;; Act
    (let* ((columns (nth 2 (car (funcall affix '("m")))))
           (at (string-match "merged" columns)))
      ;; Assert
      (should (equal (get-text-property at 'face columns)
                     (list (list :foreground zettel-workspace--color-merging-purple)
                           'completions-annotations)))
      (should (eq (get-text-property (string-match "no turn yet" columns) 'face columns)
                  'completions-annotations)))))

(ert-deftest zettel-workspace-test-commands-switch-table-states-its-columns ()
  "The completion table states the affixation function and completes names."
  ;; Arrange
  (let ((table (zettel-workspace--switch-table
                (list (cons "one" '(:row nil :section nil :state :open))) 0)))
    ;; Act / Assert
    (should (functionp (alist-get 'affixation-function (cdr (funcall table "" nil 'metadata)))))
    (should (equal (all-completions "" table) '("one")))))

(ert-deftest zettel-workspace-test-commands-switch-table-keeps-its-own-order ()
  "The table states its own sort functions, so no UI re-sorts the recency order.
With every name matching, the display sort answers the recency order even
when a main workspace is named."
  ;; Arrange
  (let* ((metadata (cdr (funcall (zettel-workspace--switch-table
                                  (zettel-workspace-test-commands--alist '("one" "main (r)"))
                                  0 "main (r)")
                                 "" nil 'metadata)))
         (sort (alist-get 'display-sort-function metadata)))
    ;; Act / Assert
    (should (equal (funcall sort (list "one" "main (r)")) '("one" "main (r)")))
    (should (eq (alist-get 'cycle-sort-function metadata) 'identity))))

;;;; ---- The current repository's main workspace tops the matches ----

(defun zettel-workspace-test-commands--alist (names)
  "Return a switcher display alist offering NAMES, each open and rowless."
  (mapcar (lambda (name) (cons name (list :row nil :section nil :state :open)))
          names))

(defun zettel-workspace-test-commands--main-row (id updated-ms)
  "Return the decoded row of the fixture repository's MAIN workspace.
Its directory is the repository's own (`zettel-workspace-test-commands--roster'
keys its space by \"/tmp\"), which is what makes it the main one, and so
the space's lead."
  (let ((row (zettel-workspace-test-commands--row "main (repo)" id updated-ms)))
    (plist-put (plist-get row :workspace) :workspace (list :id id :dir "/tmp"))
    row))

(ert-deftest zettel-workspace-test-commands-switch-hoist-main-puts-main-first ()
  "The main workspace moves to the front and every other keeps its order."
  ;; Arrange
  (let ((candidates (list "main-workspace-guard" "main (other)" "main (repo)" "x")))
    ;; Act / Assert
    (should (equal (zettel-workspace--switch-hoist-main candidates "main (repo)")
                   '("main (repo)" "main-workspace-guard" "main (other)" "x")))))

(ert-deftest zettel-workspace-test-commands-switch-hoist-main-leaves-unmatched-main-out ()
  "A main workspace the input does not match is not added to the matches."
  ;; Arrange / Act / Assert
  (should (equal (zettel-workspace--switch-hoist-main (list "a" "b") "main (repo)")
                 '("a" "b"))))

(ert-deftest zettel-workspace-test-commands-switch-hoist-main-without-a-main ()
  "With no current repository's main workspace the matches keep their order."
  ;; Arrange / Act / Assert
  (should (equal (zettel-workspace--switch-hoist-main (list "b" "a") nil) '("b" "a"))))

(defun zettel-workspace-test-commands--repo-space (&optional kind)
  "Return the fixture repository's space decoration, of KIND (`:repository' by
default)."
  (list :name (list :text "repo")
        :kind (pcase (or kind :repository)
                (:repository (list :arm :repository
                                   :value (list :key (list :repository (list :id "r" :dir "/tmp"))
                                                :divergence (list :state (list :arm :pending :value nil)))))
                (:subsection (list :arm :subsection
                                   :value (list :key (list :subsection-id "s")))))))

(ert-deftest zettel-workspace-test-commands-switch-repository-main-finds-the-spaces-main ()
  "The main workspace is the offered entry leading the repository's space."
  ;; Arrange
  (let* ((rows (list (zettel-workspace-test-commands--row "feature" "id-feature" 200)
                     (zettel-workspace-test-commands--main-row "id-main" 100)))
         (zettel-workspace-roster-view (zettel-workspace-test-commands--roster rows))
         (alist (list (cons "feature" (list :dir "/tmp/feature"))
                      (cons "repo" (list :dir "/tmp" :space (zettel-workspace-test-commands--repo-space))))))
    (cl-letf (((symbol-function 'zettel-workspace--ws-get)
               (lambda (ws key) (and (equal ws "feature") (eq key :ref)
                                     (list :id "id-feature" :dir "/tmp/feature")))))
      ;; Act / Assert
      (should (equal (zettel-workspace--switch-repository-main alist "feature") "repo")))))

(ert-deftest zettel-workspace-test-commands-switch-repository-main-ignores-an-entry-at-the-repository-directory ()
  "An entry on the repository's directory that leads no space is no main: the space
decides."
  ;; Arrange
  (let* ((rows (list (zettel-workspace-test-commands--row "feature" "id-feature" 200)))
         (zettel-workspace-roster-view (zettel-workspace-test-commands--roster rows))
         (alist (list (cons "feature" (list :dir "/tmp/feature"))
                      (cons "impostor" (list :dir "/tmp")))))
    (cl-letf (((symbol-function 'zettel-workspace--ws-get)
               (lambda (ws key) (and (equal ws "feature") (eq key :ref)
                                     (list :id "id-feature" :dir "/tmp/feature")))))
      ;; Act / Assert
      (should-not (zettel-workspace--switch-repository-main alist "feature")))))

(ert-deftest zettel-workspace-test-commands-switcher-offers-a-repository-lead-under-its-repository-name ()
  "A repository's lead is offered under its space's name, never its own workspace
name."
  ;; Arrange
  (let ((rows (list (zettel-workspace-test-commands--main-row "id-main" 100))))
    ;; Act
    (let ((offered (zettel-workspace-test-commands--offered-by #'zettel-workspace-switch-to-project rows)))
      ;; Assert
      (should (equal offered '("repo"))))))

(ert-deftest zettel-workspace-test-commands-switcher-candidate-carries-the-space-it-leads ()
  "A lead's switcher entry carries its space, the one the label and mark are read
from."
  ;; Arrange
  (let ((zettel-workspace-roster-view (zettel-workspace-test-commands--roster nil)))
    (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () nil))
              ((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
      (zettel-workspace-test-commands--with-merged-pages nil
        ;; Act
        (let ((entry (car (zettel-workspace--switch-candidates))))
          ;; Assert
          (should (equal (list (plist-get entry :name)
                               (zettel-workspace--switch-space-kind entry)
                               (zettel-workspace-roster-row-name (plist-get entry :row)))
                         '("repo" :repository "main (repo)"))))))))

(ert-deftest zettel-workspace-test-commands-switcher-selecting-a-repository-selects-its-lead ()
  "Choosing a repository's line selects its lead workspace by ref, as any open
workspace."
  ;; Arrange
  (zettel-workspace-test-commands--switcher nil nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
              ((symbol-function 'completing-read)
               (zettel-workspace-test-commands--pick "repo")))
      ;; Act
      (zettel-workspace-switch-to-project)
      ;; Assert
      (should (equal (plist-get zettel-workspace-test-commands--switched-ref :id) "id-repo-main")))))

(ert-deftest zettel-workspace-test-commands-switch-entry-name-of-a-subsection-lead-is-its-space-name ()
  "A subsection's lead is listed under its subsection's name too."
  ;; Arrange
  (let ((row (zettel-workspace-test-commands--row "sub-lead" "id-sub" 100))
        (space (list :name (list :text "Reviews")
                     :kind (list :arm :subsection :value (list :key (list :subsection-id "id-sub"))))))
    ;; Act / Assert
    (should (equal (zettel-workspace--switch-entry-name row space nil "id-sub") "Reviews"))))

(ert-deftest zettel-workspace-test-commands-switch-entry-name-of-an-ordinary-row-is-its-own ()
  "A row that leads no space keeps its own name."
  ;; Arrange
  (let ((row (zettel-workspace-test-commands--row "feature" "id-feature" 100)))
    ;; Act / Assert
    (should (equal (zettel-workspace--switch-entry-name row nil nil "id-feature") "feature"))))

(ert-deftest zettel-workspace-test-commands-switch-mark-of-a-repository-lead-is-the-repository-glyph ()
  "A repository's lead draws the repository mark in its status color."
  ;; Arrange
  (let ((entry (list :row (zettel-workspace-test-commands--main-row "id-main" 100)
                     :section :repository
                     :space (zettel-workspace-test-commands--repo-space))))
    ;; Act / Assert
    (should (equal (substring-no-properties (zettel-workspace--switch-mark entry))
                   zettel-workspace--switch-repository-glyph))))

(ert-deftest zettel-workspace-test-commands-switch-mark-of-a-subsection-lead-is-its-status-mark ()
  "Only a repository's lead takes the repository mark; a subsection's draws its
status."
  ;; Arrange
  (let ((entry (list :row (zettel-workspace-test-commands--row "sub-lead" "id-sub" 100)
                     :section :repository
                     :space (zettel-workspace-test-commands--repo-space :subsection))))
    ;; Act / Assert
    (should-not (equal (substring-no-properties (zettel-workspace--switch-mark entry))
                       zettel-workspace--switch-repository-glyph))))

(ert-deftest zettel-workspace-test-commands-switch-repository-main-nil-off-the-roster ()
  "A workspace no roster section holds names no repository, so no main."
  ;; Arrange
  (let ((zettel-workspace-roster-view (zettel-workspace-test-commands--roster nil))
        (alist (list (cons "main (repo)" (list :dir "/tmp")))))
    (cl-letf (((symbol-function 'zettel-workspace--ws-get)
               (lambda (_ws _key) (list :id "id-unknown"))))
      ;; Act / Assert
      (should-not (zettel-workspace--switch-repository-main alist "unknown")))))

(ert-deftest zettel-workspace-test-commands-switch-repository-main-nil-for-no-workspace ()
  "A persp-mode placeholder or no perspective at all has no repository."
  ;; Arrange
  (cl-letf (((symbol-function 'zettel-workspace--ws-get) (lambda (_ws _key) nil)))
    ;; Act / Assert
    (should-not (zettel-workspace--switch-repository-main
                 (list (cons "main (repo)" (list :dir "/tmp"))) "main"))
    (should-not (zettel-workspace--switch-repository-main
                 (list (cons "main (repo)" (list :dir "/tmp"))) nil))))

(ert-deftest zettel-workspace-test-commands-switch-repository-main-nil-when-not-offered ()
  "The repository's main workspace missing from the offer names no candidate."
  ;; Arrange
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-commands--roster
          (list (zettel-workspace-test-commands--row "feature" "id-feature" 200)))))
    (cl-letf (((symbol-function 'zettel-workspace--ws-get)
               (lambda (_ws _key) (list :id "id-feature"))))
      ;; Act / Assert
      (should-not (zettel-workspace--switch-repository-main
                   (list (cons "feature" (list :dir "/tmp/feature"))) "feature")))))

(ert-deftest zettel-workspace-test-commands-switch-table-hoists-main-in-narrowed-matches ()
  "Once the input narrows the names, the display sort puts the main first."
  ;; Arrange
  (let ((sort (alist-get 'display-sort-function
                         (cdr (funcall (zettel-workspace--switch-table
                                        (zettel-workspace-test-commands--alist
                                         '("main-guard" "main (o)" "main (r)" "x"))
                                        0 "main (r)")
                                       "main" nil 'metadata)))))
    ;; Act / Assert
    (should (equal (funcall sort (list "main-guard" "main (o)" "main (r)"))
                   '("main (r)" "main-guard" "main (o)")))))

(ert-deftest zettel-workspace-test-commands-switch-ivy-sort-keeps-order-on-empty-input ()
  "Ivy's sorter leaves the recency order alone before anything is typed."
  ;; Arrange / Act / Assert
  (should (equal (funcall (zettel-workspace--switch-ivy-sort "main (r)") "" (list "a" "main (r)"))
                 '("a" "main (r)"))))

(ert-deftest zettel-workspace-test-commands-switch-ivy-sort-hoists-main-on-input ()
  "Ivy's sorter puts the main first once the input matches it."
  ;; Arrange / Act / Assert
  (should (equal (funcall (zettel-workspace--switch-ivy-sort "main (r)") "main"
                          (list "main-guard" "main (r)"))
                 '("main (r)" "main-guard"))))

(defvar ivy-last)

(unless (featurep 'ivy)
  (cl-defstruct ivy-state current))

(ert-deftest zettel-workspace-test-commands-switch-ivy-sort-clears-highlight-on-input ()
  "With input typed, the previously highlighted candidate is forgotten."
  ;; Arrange
  (let ((ivy-last (make-ivy-state :current "deploy-mediator")))
    ;; Act
    (funcall (zettel-workspace--switch-ivy-sort "main (doom)") "doom"
             (list "deploy-mediator" "main (doom)"))
    ;; Assert
    (should (null (ivy-state-current ivy-last)))))

(ert-deftest zettel-workspace-test-commands-switch-ivy-sort-keeps-highlight-on-empty-input ()
  "With empty input, ivy's preselect behavior is untouched."
  ;; Arrange
  (let ((ivy-last (make-ivy-state :current "deploy-mediator")))
    ;; Act
    (funcall (zettel-workspace--switch-ivy-sort "main (doom)") ""
             (list "deploy-mediator" "main (doom)"))
    ;; Assert
    (should (equal (ivy-state-current ivy-last) "deploy-mediator"))))

(ert-deftest zettel-workspace-test-commands-switch-sorts-share-the-rank ()
  "The table's display sort and ivy's sorter both rank through one helper.
Each hands `zettel-workspace--switch-rank' the matches, the input, the main
and its own UI's name matcher, so the two UIs cannot drift."
  ;; Arrange
  (let* ((calls nil)
         (table-sort (alist-get 'display-sort-function
                                (cdr (funcall (zettel-workspace--switch-table
                                               (zettel-workspace-test-commands--alist
                                                '("main (r)" "x"))
                                               0 "main (r)")
                                              "ma" nil 'metadata)))))
    (cl-letf (((symbol-function 'zettel-workspace--switch-rank)
               (lambda (candidates input main name-matches-p)
                 (push (list candidates input main name-matches-p) calls)
                 'ranked)))
      ;; Act
      (let ((table-result (funcall table-sort (list "main (r)")))
            (ivy-result (funcall (zettel-workspace--switch-ivy-sort "main (r)") "ma"
                                 (list "main (r)"))))
        ;; Assert
        (should (eq table-result 'ranked))
        (should (eq ivy-result 'ranked))
        (should (equal (nreverse calls)
                       '((("main (r)") "ma" "main (r)"
                          zettel-workspace--switch-name-holds-substring-p)
                         (("main (r)") "ma" "main (r)"
                          zettel-workspace--switch-name-holds-words-p))))))))

;;;; ---- A visible name match ranks above a hidden-text match ----

(defun zettel-workspace-test-commands--hidden (name hidden)
  "Return candidate NAME carrying HIDDEN as its invisible searchable text."
  (concat name (propertize (concat " " hidden) 'invisible t)))

(ert-deftest zettel-workspace-test-commands-switch-rank-name-beats-repository ()
  "A name match ranks above a more recent repository-only match."
  ;; Arrange
  (let ((feature (zettel-workspace-test-commands--hidden "feature" "doom"))
        (main (zettel-workspace-test-commands--hidden "main (doom)" "doom")))
    ;; Act / Assert
    (should (equal (zettel-workspace--switch-rank
                    (list feature main) "doom" nil
                    #'zettel-workspace--switch-name-holds-substring-p)
                   (list main feature)))))

(ert-deftest zettel-workspace-test-commands-switch-rank-summary-only-below-name ()
  "A match only through the summary ranks below a name match."
  ;; Arrange
  (let ((summarized (zettel-workspace-test-commands--hidden "feature" "doom fix the footer"))
        (named "footer-fix"))
    ;; Act / Assert
    (should (equal (zettel-workspace--switch-rank
                    (list summarized named) "footer" nil
                    #'zettel-workspace--switch-name-holds-substring-p)
                   (list named summarized)))))

(ert-deftest zettel-workspace-test-commands-switch-rank-hoists-main-within-name-matches ()
  "The main tops the name matches, and both groups keep their recency order."
  ;; Arrange
  (let ((repo-only (zettel-workspace-test-commands--hidden "feature" "doom"))
        (older "doom-older")
        (newer "doom-newer")
        (main (zettel-workspace-test-commands--hidden "main (doom)" "doom")))
    ;; Act / Assert
    (should (equal (zettel-workspace--switch-rank
                    (list repo-only newer older main) "doom" main
                    #'zettel-workspace--switch-name-holds-substring-p)
                   (list main newer older repo-only)))))

(ert-deftest zettel-workspace-test-commands-switch-rank-keeps-order-on-empty-input ()
  "Before anything is typed the matches keep their recency order."
  ;; Arrange
  (let ((repo-only (zettel-workspace-test-commands--hidden "feature" "doom")))
    ;; Act / Assert
    (should (equal (zettel-workspace--switch-rank
                    (list repo-only "main (doom)") "" "main (doom)"
                    #'zettel-workspace--switch-name-holds-substring-p)
                   (list repo-only "main (doom)")))))

(ert-deftest zettel-workspace-test-commands-switch-rank-logs-the-narrowed-top ()
  "Each ranking logs the input, the counts and the top visible names."
  ;; Arrange
  (let ((logged nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log)
               (lambda (_ws site &rest values)
                 (push (zettel-workspace-log-site-render site values) logged))))
      ;; Act
      (zettel-workspace--switch-rank
       (list (zettel-workspace-test-commands--hidden "feature" "doom") "main (doom)")
       "doom" nil #'zettel-workspace--switch-name-holds-substring-p)
      ;; Assert
      (should (equal (length logged) 1))
      (should (string-match-p (regexp-quote "elisp.commands.switch-ranked input=doom matches=2 name_matches=1")
                              (car logged)))
      (should (string-match-p (regexp-quote "top=main (doom), feature") (car logged))))))

(ert-deftest zettel-workspace-test-commands-switch-substring-matcher ()
  "The default UI's matcher finds the input anywhere in the name, literally."
  ;; Arrange
  (let ((completion-ignore-case t))
    ;; Act / Assert
    (should (zettel-workspace--switch-name-holds-substring-p "DOOM" "main (doom)"))
    (should (zettel-workspace--switch-name-holds-substring-p "(do" "main (doom)"))
    (should-not (zettel-workspace--switch-name-holds-substring-p "main doom" "main (doom)"))))

(ert-deftest zettel-workspace-test-commands-switch-words-matcher-needs-every-word ()
  "Ivy's matcher needs every space-separated word, each read as a regexp."
  ;; Arrange / Act / Assert
  (should (zettel-workspace--switch-name-holds-words-p "main doom" "main (doom)"))
  (should (zettel-workspace--switch-name-holds-words-p "^main" "main (doom)"))
  (should-not (zettel-workspace--switch-name-holds-words-p "main cee" "main (doom)")))

(ert-deftest zettel-workspace-test-commands-switch-words-matcher-ignores-negations ()
  "Words after ivy's \"!\" exclude rather than match, so they decide nothing."
  ;; Arrange / Act / Assert
  (should (zettel-workspace--switch-name-holds-words-p "doom !guard" "main (doom)")))

(ert-deftest zettel-workspace-test-commands-switch-words-matcher-folds-case-for-lower-input ()
  "Lower-case input folds case and input with an upper-case letter does not."
  ;; Arrange / Act / Assert
  (should (zettel-workspace--switch-name-holds-words-p "doom" "Main (DOOM)"))
  (should-not (zettel-workspace--switch-name-holds-words-p "Doom" "main (doom)")))

(defvar ivy-sort-matches-functions-alist nil
  "Stands in for ivy's own definition, which these batch tests never load.")

(ert-deftest zettel-workspace-test-commands-switch-read-binds-ivys-sorter ()
  "Under ivy the read binds the hoisting sorter ahead of ivy's own entries."
  ;; Arrange
  (let ((ivy-sort-matches-functions-alist '((t . nil)))
        (seen nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _)
                 (setq seen (funcall (cdr (assq t ivy-sort-matches-functions-alist))
                                     "m" (list "main-guard" "main (r)")))
                 "main (r)")))
      ;; Act
      (should (equal (zettel-workspace--switch-read "p: " '("main (r)") "main (r)") "main (r)"))
      ;; Assert
      (should (equal seen '("main (r)" "main-guard")))
      (should (equal ivy-sort-matches-functions-alist '((t . nil)))))))

(ert-deftest zettel-workspace-test-commands-switch-read-without-ivy ()
  "Without ivy the read is a plain `completing-read' over the table."
  ;; Arrange
  (let ((ivy-sort-matches-functions-alist nil)
        (args nil))
    (makunbound 'ivy-sort-matches-functions-alist)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest a) (setq args a) "one")))
      ;; Act
      (should (equal (zettel-workspace--switch-read "p: " 'table nil) "one"))
      ;; Assert
      (should (equal args '("p: " table nil t)))
      (should-not (boundp 'ivy-sort-matches-functions-alist)))))

(ert-deftest zettel-workspace-test-commands-switcher-hands-the-main-to-the-table ()
  "`SPC p p' finds the current repository's main and tops narrowed matches with it.
The main is the repository's lead, offered under the repository's name."
  ;; Arrange
  (let ((sorted nil))
    (zettel-workspace-test-commands--switcher
        (list (zettel-workspace-test-commands--row "main-guard" "id-guard" 300)
              (zettel-workspace-test-commands--row "feature" "id-feature" 200)
              (zettel-workspace-test-commands--main-row "id-main" 100))
        nil
      (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
                ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "feature"))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws key) (and (equal ws "feature") (eq key :ref)
                                       (list :id "id-feature"))))
                ((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (setq sorted (funcall (alist-get 'display-sort-function
                                                    (cdr (funcall table "r" nil 'metadata)))
                                         (list "main-guard" "repo")))
                   "feature")))
        ;; Act
        (zettel-workspace-switch-to-project)
        ;; Assert
        (should (equal sorted '("repo" "main-guard")))))))

;;;; ---- A project switch lands on the workspace's own panel ----

(ert-deftest zettel-workspace-test-commands-switch-to-project-arms-the-targets-panels ()
  "A switch to a workspace's directory arms that workspace to SHOW ITSELF.
The gui pre-creates a page without displaying it, so the view arrives
only through the `:pending-show-panels' drain -- and `SPC TAB n', which
stands on the workspace it just made by switching to the minted
worktree, otherwise landed the user on an empty frame."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_dir) "made"))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "elsewhere"))
              ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () "elsewhere"))
              ((symbol-function 'zettel-workspace--ws-switch-project) (lambda (_p) nil)))
      ;; Act
      (zettel-workspace--switch-project-arm-panels "/tmp/made/")
      ;; Assert
      (should (zettel-workspace--ws-get "made" :pending-show-panels)))))

(ert-deftest zettel-workspace-test-commands-switch-to-project-arms-before-it-switches ()
  "The arming happens BEFORE the switch, or the persp activation hook
schedules its drain and finds nothing set."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let (armed-at-switch)
      (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_dir) "made"))
                ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "elsewhere"))
                ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () "elsewhere"))
                ((symbol-function 'run-at-time) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--ws-switch-project)
                 (lambda (_p)
                   (setq armed-at-switch
                         (zettel-workspace--ws-get "made" :pending-show-panels)))))
        ;; Act
        (zettel-workspace-switch-to-project "/tmp/made/")
        ;; Assert
        (should armed-at-switch)))))

(ert-deftest zettel-workspace-test-commands-switch-to-project-logs-the-target-workspace ()
  "The explicit project target wins over the currently selected workspace."
  ;; Arrange
  (let (scopes)
    (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_dir) "target"))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "buffer-owner"))
              ((symbol-function 'zettel-workspace--emit-log)
               (lambda (ws _fmt &rest _args) (push ws scopes)))
              ((symbol-function 'zettel-workspace--switch-project-arm-panels) #'ignore)
              ((symbol-function 'zettel-workspace--ws-switch-project) #'ignore)
              ((symbol-function 'run-at-time) (lambda (&rest _) nil)))
      ;; Act
      (zettel-workspace-switch-to-project "/tmp/target/")
      ;; Assert
      (should (equal scopes '("target"))))))

(ert-deftest zettel-workspace-test-commands-switch-to-project-arms-nothing-off-a-workspace ()
  "A plain project directory has no panel to show, so nothing is armed."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_dir) nil))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "elsewhere"))
              ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () "elsewhere")))
      ;; Act
      (zettel-workspace--switch-project-arm-panels "/tmp/plain/")
      ;; Assert
      (should-not (zettel-workspace--ws-get "elsewhere" :pending-show-panels)))))

(ert-deftest zettel-workspace-test-commands-switch-to-project-arms-nothing-when-already-there ()
  "Switching to the workspace you are ALREADY standing in activates no
perspective, so no drain is coming: a flag left standing would re-show
panels the user had dismissed the next time they arrived."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_dir) "mine"))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "mine"))
              ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () "mine")))
      ;; Act
      (zettel-workspace--switch-project-arm-panels "/tmp/mine/")
      ;; Assert
      (should-not (zettel-workspace--ws-get "mine" :pending-show-panels)))))

;;;; ---- The most-recent-file cache ----

(ert-deftest zettel-workspace-test-commands-most-recent-file-prefers-the-cache ()
  "The warm path answers from the plist without scanning recentf."
  (zettel-workspace-test--with-clean-state
    (let ((file (make-temp-file "zettel-workspace-recent")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_d) "ws1")))
            (zettel-workspace--ws-put "ws1" :last-file file)
            (should (equal (zettel-workspace--most-recent-project-file "/tmp") file)))
        (delete-file file)))))

(ert-deftest zettel-workspace-test-commands-most-recent-file-ignores-a-deleted-cache ()
  "Both sources lag deletions, so the cached path is verified before use."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--ws-name-for-dir) (lambda (_d) "ws1")))
      (zettel-workspace--ws-put "ws1" :last-file "/tmp/gone-12345.el")
      (let ((recentf-list nil))
        (should-not (zettel-workspace--most-recent-project-file "/tmp"))))))

(ert-deftest zettel-workspace-test-commands-most-recent-file-nil-without-a-root ()
  "No project root, no answer."
  (should-not (zettel-workspace--most-recent-project-file nil)))

;;;; ---- What is deliberately gone ----

(ert-deftest zettel-workspace-test-commands-defines-no-snapshot-machinery ()
  "The durable Emacs workspace-roster snapshot is gone, whole.
Asserted rather than merely deleted: THE DAEMON is the source of which
workspaces exist, and a re-introduced Emacs-side roster on disk could
only ever disagree with the pushed one."
  (dolist (sym '(zettel-workspace-save-workspace-snapshot
                 zettel-workspace-load-workspace-snapshot
                 zettel-workspace-update-workspace-snapshot
                 zettel-workspace--establish-workspace
                 zettel-workspace--read-workspace-via-picker
                 zettel-workspace--hydrate-and-reorder-on-open))
    (should-not (fboundp sym))))

(ert-deftest zettel-workspace-test-commands-defines-no-tab-ordering ()
  "Client-authored tab ordering and hiding are gone: tabs follow the roster.
Only the daemon orders tabs (`SPC TAB p', `SPC TAB P', the sidebar's drag),
so no close pushes a tab to the back any more."
  (dolist (sym '(zettel-workspace-workspace-pull-to-front
                 zettel-workspace-workspace-push-to-back
                 zettel-workspace-workspace-switch-to-0
                 zettel-workspace-workspace-switch-to-final))
    (should-not (fboundp sym))))

(ert-deftest zettel-workspace-test-commands-defines-no-interrupt ()
  "No interrupt verb exists in the contract; the footer owns that gesture."
  (dolist (sym '(zettel-workspace-interrupt
                 zettel-workspace--interrupt-turn
                 zettel-workspace--interrupt-detached-agents
                 zettel-workspace-paste-clipboard))
    (should-not (fboundp sym))))



(ert-deftest zettel-workspace-test-commands-a-cycle-from-a-placeholder-names-a-scope ()
  "A cycle with no position, from a placeholder, records under an explicit scope."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((scopes nil))
      (cl-letf (((symbol-function 'zettel-workspace--drawn-tab-names) (lambda () nil))
                ((symbol-function 'zettel-workspace-roster-tab-order) (lambda () nil))
                ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "main"))
                ((symbol-function 'zettel-workspace-host-pending-selection) (lambda () nil))
                ((symbol-function 'zettel-workspace--ws-log-name) (lambda (_) nil))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (scope &rest _) (push scope scopes))))
        ;; Act
        (zettel-workspace--workspace-cycle 1)
        ;; Assert
        (should (equal scopes '((:zettel-workspace-context "a cycle from a placeholder names no workspace"))))))))
;;;; ---- The cycle walks the sidebar's drawn rows ----

(defvar zettel-workspace-test-commands--ring-reads 0
  "Reads of the tab order a cycle made; the cycle's ring never reads it.")

(defmacro zettel-workspace-test-commands--with-drawn-rows (rows current &rest body)
  "Run BODY with the sidebar drawing ROWS (names), CURRENT shown, requests
recorded.
`held' collects the names `zettel-workspace-host-request-switch' got and
`by-ref' the refs it got.  The tab
order holds just the first and last rows, so every other row is drawn with
no tab."
  (declare (indent 2))
  `(let ((held nil) (by-ref nil) (logged nil))
     (cl-letf (((symbol-function 'zettel-workspace-roster-drawn-rows)
                (lambda (&rest _)
                  (mapcar (lambda (name) (list :name name :ref (list :id (concat "id-" name))))
                          ,rows)))
               ((symbol-function 'zettel-workspace-roster-tab-order)
                (lambda () (list (car ,rows) (car (last ,rows)))))
               ((symbol-function 'zettel-workspace--drawn-tab-names)
                (lambda () (list (car ,rows) (car (last ,rows)))))
               ((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,current))
               ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
               ((symbol-function 'zettel-workspace-host-pending-selection) (lambda () nil))
               ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into logged))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (target trigger &optional name &rest _)
                  (if (stringp target)
                      (push (cons target trigger) held)
                    (push (list target trigger name) by-ref)))))
       ,@body)))

(ert-deftest zettel-workspace-test-commands-cycle-steps-onto-a-drawn-row-with-no-tab ()
  "M-} from a parent lands on its drawn child, selected by ref through the daemon."
  (zettel-workspace-test-commands--with-drawn-rows '("a" "parent" "child" "z") "parent"
    (zettel-workspace-switch-right)
    (should (equal by-ref '(((:id "id-child") cycle "child"))))
    (should-not held)))

(ert-deftest zettel-workspace-test-commands-cycle-steps-off-a-drawn-row-with-no-tab ()
  "M-{ and M-} from a tabless row walk to its drawn neighbours."
  (zettel-workspace-test-commands--with-drawn-rows '("a" "parent" "child" "z") "child"
    (zettel-workspace-switch-left)
    (zettel-workspace-switch-right)
    (should (equal (mapcar #'car by-ref) '((:id "id-z") (:id "id-parent"))))))

(ert-deftest zettel-workspace-test-commands-cycle-ring-is-the-shared-drawn-row-list ()
  "The cycle's ring is `zettel-workspace-roster-drawn-rows', never the tab order."
  (zettel-workspace-test-commands--with-drawn-rows '("a" "mid" "b") "a"
    (let ((zettel-workspace-test-commands--ring-reads 0))
      (cl-letf (((symbol-function 'zettel-workspace-roster-tab-order)
                 (lambda () (cl-incf zettel-workspace-test-commands--ring-reads) '("a" "b"))))
        (zettel-workspace-switch-right)))
    (should (equal (caar by-ref) '(:id "id-mid")))
    (should (zerop zettel-workspace-test-commands--ring-reads))))

(provide 'test-commands)

;;; test-commands.el ends here

;;;; ---- A collapsed repository's tabs are off the bar ----

(ert-deftest zettel-workspace-test-commands-numerals-skip-a-hidden-tab ()
  "The numerals count only DRAWN tabs, so they stay contiguous."
  (zettel-workspace-test-commands--with-hidden-bar '("a" "hidden" "b") '("hidden") "a"
    (zettel-workspace-switch-to-workspace 2)
    (should (equal zettel-workspace-test-commands--switched "b"))))

;;;; ---- A backlogged or folded tab is no stop of a walk ----

(ert-deftest zettel-workspace-test-commands-switch-right-passes-over-a-user-backlogged-tab ()
  "Cycling right never lands on a tab the user hid."
  (zettel-workspace-test-commands--with-hidden-bar '("a" "hidden" "b") '("hidden") "a"
    (zettel-workspace-switch-right)
    (should (equal zettel-workspace-test-commands--switched "b"))))

(ert-deftest zettel-workspace-test-commands-switch-left-passes-over-a-user-backlogged-tab ()
  "Cycling left never lands on a tab the user hid, wrapping included."
  (zettel-workspace-test-commands--with-hidden-bar '("a" "b" "hidden") '("hidden") "a"
    (zettel-workspace-switch-left)
    (should (equal zettel-workspace-test-commands--switched "b"))))

(ert-deftest zettel-workspace-test-commands-switch-right-passes-over-a-folded-tab ()
  "Cycling right never lands on a tab a collapsed section folds."
  (zettel-workspace-test-commands--with-hidden-bar '("a" "folded" "b") '("folded") "a"
    (zettel-workspace-switch-right)
    (should (equal zettel-workspace-test-commands--switched "b"))))

(ert-deftest zettel-workspace-test-commands-switch-left-passes-over-a-folded-tab-wrapping ()
  "Cycling left off the first tab wraps past a folded last tab."
  (zettel-workspace-test-commands--with-hidden-bar '("a" "b" "folded") '("folded") "a"
    (zettel-workspace-switch-left)
    (should (equal zettel-workspace-test-commands--switched "b"))))

(ert-deftest zettel-workspace-test-commands-picker-offers-only-the-drawn-tabs ()
  "The tab picker offers the drawn tabs: a folded workspace has no tab here."
  (let ((offered nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt candidates &rest _) (setq offered candidates) "b")))
      (zettel-workspace-test-commands--with-hidden-bar '("a" "folded" "b") '("folded") "a"
        (zettel-workspace-switch-to-workspace nil)
        (should (equal offered '("a" "b")))
        (should (equal zettel-workspace-test-commands--switched "b"))))))

(ert-deftest zettel-workspace-test-commands-cycling-from-a-folded-current-steps-to-its-neighbour ()
  "A current workspace whose tab is folded steps from its own place."
  (zettel-workspace-test-commands--with-hidden-bar '("a" "folded" "b") '("folded") "folded"
    (zettel-workspace-switch-right)
    (should (equal zettel-workspace-test-commands--switched "b"))))

(ert-deftest zettel-workspace-test-commands-cycle-target-is-nil-when-nothing-is-drawn ()
  "Every tab hidden leaves no landing."
  (should-not (zettel-workspace--cycle-target '("a" "b") nil "a" 1)))

;;;; ---- The ring walk ----

(ert-deftest zettel-workspace-test-commands-ring-walk-meets-the-drawn-tabs-in-step-order ()
  "One revolution forward meets every drawn tab after CURRENT, then CURRENT."
  (should (equal (zettel-workspace--ring-walk '("a" "b" "c" "d") '("a" "b" "c" "d") "b" 1)
                 '("c" "d" "a" "b"))))

(ert-deftest zettel-workspace-test-commands-ring-walk-backward-wraps-the-other-way ()
  "A step of -1 meets the tabs before CURRENT first, wrapping from the start."
  (should (equal (zettel-workspace--ring-walk '("a" "b" "c" "d") '("a" "b" "c" "d") "b" -1)
                 '("a" "d" "c" "b"))))

(ert-deftest zettel-workspace-test-commands-ring-walk-passes-over-an-undrawn-tab ()
  "A tab DRAWN leaves out is never met."
  (should (equal (zettel-workspace--ring-walk '("a" "folded" "b") '("a" "b") "a" 1)
                 '("b" "a"))))

(ert-deftest zettel-workspace-test-commands-ring-walk-from-an-undrawn-current-omits-it ()
  "A current workspace that is not drawn steps from its place but is never met."
  (should (equal (zettel-workspace--ring-walk '("a" "folded" "b") '("a" "b") "folded" 1)
                 '("b" "a"))))

(ert-deftest zettel-workspace-test-commands-ring-walk-is-nil-off-the-ring ()
  "A current workspace with no place in ALL meets nothing."
  (should-not (zettel-workspace--ring-walk '("a" "b") '("a" "b") "elsewhere" 1)))

(ert-deftest zettel-workspace-test-commands-cycle-target-reads-the-ring-walk ()
  "The chords' landing is the ring walk's, so the gutter's presses cannot drift
from it."
  (should (string-match-p "zettel-workspace--ring-walk"
                          (format "%S" (symbol-function 'zettel-workspace--cycle-target)))))

(ert-deftest zettel-workspace-test-commands-cycle-target-wraps-past-a-revolution ()
  "More steps than drawn tabs wrap around the ring."
  (should (equal (zettel-workspace--cycle-target '("a" "b" "c") '("a" "b" "c") "a" 4) "b")))

(ert-deftest zettel-workspace-test-commands-tab-slot-gestures-share-one-helper ()
  "Every tab-slot gesture command goes through `zettel-workspace--act-on-tab-slot'.
A command that re-implemented the slot checks would drift from the others."
  ;; Arrange.
  (let ((body (lambda (fn) (format "%S" (symbol-function fn)))))
    ;; Act / Assert.
    (dolist (command '(zettel-workspace-workspace-swap zettel-workspace-workspace-move))
      (should (string-match-p "zettel-workspace--act-on-tab-slot" (funcall body command))))))

;;;; ---- SPC TAB P: move onto a drawn tab ----

(ert-deftest zettel-workspace-test-commands-move-reads-its-slot-interactively ()
  "The move's interactive spec is the one-digit reader, worded for a move."
  (should (equal (cadr (interactive-form 'zettel-workspace-workspace-move))
                 '(list (zettel-workspace--read-tab-slot "Move onto tab")))))

(ert-deftest zettel-workspace-test-commands-move-targets-the-nth-drawn-tab ()
  "Slot N counts the DRAWN tabs, and the current workspace moves onto it."
  ;; Arrange.
  (let (moved)
    (cl-letf (((symbol-function 'zettel-workspace-verb-move)
               (lambda (ws target) (setq moved (list ws target))))
              ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
              ((symbol-function 'message) (lambda (&rest _) nil)))
      (zettel-workspace-test-commands--with-hidden-bar '("first" "hidden" "third") '("hidden") "first"
        ;; Act.
        (zettel-workspace-workspace-move 2)))
    ;; Assert.
    (should (equal moved '("first" "third")))))

(ert-deftest zettel-workspace-test-commands-move-records-under-its-own-word ()
  "A move request records `elisp.commands.move slot=N ws=<ws> target=<ws>'."
  (zettel-workspace-test-commands--capturing-info
    (cl-letf (((symbol-function 'zettel-workspace-verb-move) (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
              ((symbol-function 'message) (lambda (&rest _) nil)))
      (zettel-workspace-test-commands--with-hidden-bar '("first" "second") nil "first"
        (zettel-workspace-workspace-move 2)))
    (should (member "elisp.commands.move slot=2 ws=first target=second"
                    (zettel-workspace-test-commands--info-messages)))))

;;;; ---- The recency ring's allocation ----

(defun zettel-workspace-test-commands--objects-allocated (thunk)
  "Return how many Lisp objects calling THUNK allocates, every kind summed.
The counters `memory-use-counts' keeps only grow, so a collection under
THUNK does not hide what it allocated."
  (let ((before (memory-use-counts)))
    (funcall thunk)
    (apply #'+ (cl-mapcar #'- (memory-use-counts) before))))

(defconst zettel-workspace-test-commands--ring-object-bound 46000
  "The most objects one recency ring of 100 open workspaces may allocate.
Two and a half times the healthy figure: measured 2026-11-30 under
`zettel test run', 18,595 objects for the ring below, the push\='s
index build included.  Before the order read each instant once and the
open entries were indexed by name, the live Emacs measured 4.0M objects
for a ring of 103 open workspaces, 56 of them unheld.")

(ert-deftest zettel-workspace-test-commands-recency-ring-allocation-is-bounded ()
  "The ring over 100 open workspaces, half held and half not, allocates within its
bound.
The index build of a fresh push is counted, as the first ring after a switch
pays it."
  ;; Arrange
  (let* ((names (mapcar (lambda (i) (format "w%03d" i)) (number-sequence 1 100)))
         (rows (seq-map-indexed
                (lambda (name i)
                  (plist-put (zettel-workspace-test-commands--row name (concat "id-" name) 100)
                             :last-interacted (list :at-ms (* 1000 (% (* (1+ i) 37) 101)))))
                names))
         (held (make-hash-table :test 'equal))
         (zettel-workspace-roster-view (zettel-workspace-test-commands--roster rows))
         (zettel-workspace-roster--open-index nil)
         (zettel-workspace--recency-walk-origin nil))
    (seq-do-indexed (lambda (row i)
                      (when (cl-evenp i)
                        (puthash (plist-get (plist-get row :name) :text) row held)))
                    rows)
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "w001"))
              ((symbol-function 'zettel-workspace-roster-row-for-ws) (lambda (ws) (gethash ws held))))
      ;; Act
      (let ((objects (zettel-workspace-test-commands--objects-allocated
                      (lambda () (zettel-workspace--recency-ring "w001")))))
        ;; Assert
        (should (<= objects zettel-workspace-test-commands--ring-object-bound))))))
