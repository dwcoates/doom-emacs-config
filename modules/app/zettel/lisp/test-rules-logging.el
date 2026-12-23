;;; test-rules-logging.el --- Rule tests: the logging boundary -*- lexical-binding: t; -*-

;;; Commentary:

;; Logging-boundary rules over every elisp source: the one record builder and
;; writer, every rung through the canonical emitter, every log site's
;; attribution, every `message' a user-facing one, the one excerpt cut, and the
;; log-site scan (every call's literal template and its key).
;;
;; A rule test reads the module's elisp sources as data and holds them to a
;; structural rule.  Rule tests are no one module's tests, so they live by
;; rule area in `test-rules-*.el', the `ert-rules' suite the merge gate
;; runs first (lisp/AGENTS.md, "Rule tests").

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'log-site)

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- core.el ----

(defun zettel-workspace-test--walk-executable-form (form file owner visit)
  "Call VISIT for executable list forms within FORM from FILE and OWNER.
Quoted data, function argument lists, and variable binding names are not
executable forms and are deliberately excluded."
  (cond
   ((atom form))
   ((memq (car form) '(quote function declare-function)))
   ((memq (car form) '(defun defmacro cl-defun cl-defmacro))
    (dolist (body-form (cdddr form))
      (zettel-workspace-test--walk-executable-form
       body-form file (cadr form) visit)))
   ((eq (car form) 'lambda)
    (dolist (body-form (cddr form))
      (zettel-workspace-test--walk-executable-form body-form file owner visit)))
   ((memq (car form) '(let let*))
    (dolist (binding (cadr form))
      (when (consp binding)
        (dolist (initializer (cdr binding))
          (zettel-workspace-test--walk-executable-form initializer file owner visit))))
    (dolist (body-form (cddr form))
      (zettel-workspace-test--walk-executable-form body-form file owner visit)))
   (t
    (funcall visit file owner form)
    (let ((tail form))
      (while (consp tail)
        (zettel-workspace-test--walk-executable-form (car tail) file owner visit)
        (setq tail (cdr tail)))
      (when tail
        (zettel-workspace-test--walk-executable-form tail file owner visit))))))

(defun zettel-workspace-test--production-source-calls (callees)
  "Return production calls whose head is one of CALLEES.
Each result is `(RELATIVE-FILE OWNER FORM)'."
  (let (calls)
    (dolist (file (zettel-workspace-test--production-lisp-files))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (condition-case nil
            (while t
              (zettel-workspace-test--walk-executable-form
               (read (current-buffer)) file nil
               (lambda (source owner form)
                 (when (memq (car form) callees)
                   (push (list (file-relative-name source zettel-workspace-test--module-dir)
                               owner form)
                         calls)))))
          (end-of-file nil))))
    (nreverse calls)))

(ert-deftest zettel-workspace-test-logging-has-one-record-builder-and-writer ()
  "Only the canonical emitter may build a record or call the file writer."
  ;; Arrange / Act
  (let ((calls (zettel-workspace-test--production-source-calls
                '(zettel-workspace--log-record zettel-workspace--do-log-to-file
                  write-region))))
    ;; Assert
    (should
     (equal
      (mapcar (lambda (call) (list (car call) (cadr call) (car (nth 2 call))))
              calls)
      ;; The first pair is the once-per-workspace central-fallback record: a
      ;; workspace that cannot host a durable sink is announced from inside
      ;; the emitter precisely so the one builder and the one writer stay one.
      '(("core.el" zettel-workspace--do-log-to-file write-region)
        ("core.el" zettel-workspace--emit-log-record zettel-workspace--do-log-to-file)
        ("core.el" zettel-workspace--emit-log-record zettel-workspace--log-record)
        ("core.el" zettel-workspace--emit-log-record zettel-workspace--log-record)
        ("core.el" zettel-workspace--emit-log-record zettel-workspace--log-record)
        ("core.el" zettel-workspace--emit-log-record zettel-workspace--do-log-to-file)
        ("core.el" zettel-workspace--emit-log-record zettel-workspace--do-log-to-file)
        ("core.el" zettel-workspace--emit-log-record zettel-workspace--log-record)
        ("core.el" zettel-workspace--emit-log-record zettel-workspace--do-log-to-file)
        ;; The last pair is the same record rerouted centrally when the
        ;; workspace's directory went between routing and writing.
        ("core.el" zettel-workspace--emit-log-record zettel-workspace--log-record)
        ("core.el" zettel-workspace--emit-log-record zettel-workspace--do-log-to-file))))))

(ert-deftest zettel-workspace-test-every-logging-rung-calls-the-canonical-emitter ()
  "Every public severity rung's emitter is a thin call into one emitter."
  ;; Arrange / Act
  (let* ((rungs '(zettel-workspace--emit-log zettel-workspace--emit-log-verbose zettel-workspace--emit-info
                  zettel-workspace--emit-warn zettel-workspace--emit-warn-once zettel-workspace--emit-error
                  zettel-workspace--emit-fatal zettel-workspace--emit-backend-phase
                  zettel-workspace--emit-phase-echo))
         (calls (zettel-workspace-test--production-source-calls
                 '(zettel-workspace--emit-log-record)))
         (owners (delete-dups (mapcar #'cadr calls))))
    ;; Assert
    (dolist (rung rungs)
      (should (memq rung owners)))))

(defun zettel-workspace-test--reasoned-log-scope (form tag)
  "Return FORM's reason when FORM is a quoted `(TAG REASON)' scope marker."
  (when (and (consp form)
             (eq (car form) 'quote)
             (consp (cadr form))
             (eq (car (cadr form)) tag)
             (consp (cdr (cadr form)))
             (null (cddr (cadr form)))
             (stringp (cadr (cadr form)))
             (not (string-empty-p (cadr (cadr form)))))
    (cadr (cadr form))))

(ert-deftest zettel-workspace-test-log-sites-have-explicit-attribution ()
  "Every log site names a workspace expression or a reasoned scope marker."
  ;; Arrange
  (let ((print-length nil)
        (print-level nil)
        (rungs '(zettel-workspace--log zettel-workspace--log-verbose zettel-workspace--info
                 zettel-workspace--warn zettel-workspace--warn-once zettel-workspace--error
                 zettel-workspace--fatal zettel-workspace--backend-phase))
        bare-nil
        malformed-markers
        central-sites)
    ;; Act
    (dolist (call (zettel-workspace-test--production-source-calls rungs))
      (let* ((form (nth 2 call))
             (scope (nth 1 form))
             (quoted (and (consp scope) (eq (car scope) 'quote)
                          (cadr scope)))
             (tag (and (consp quoted) (car quoted))))
        (when (null scope)
          (push (list (car call) (cadr call) form) bare-nil))
        (when (memq tag '(:zettel-workspace-central :zettel-workspace-context))
          (let ((reason (zettel-workspace-test--reasoned-log-scope scope tag)))
            (if reason
                (when (eq tag :zettel-workspace-central)
                  (push (list (car call) (cadr call) reason) central-sites))
              (push (list (car call) (cadr call) scope) malformed-markers))))))
    ;; Assert
    (should (null (nreverse bare-nil)))
    (should (null (nreverse malformed-markers)))
    ;; Keep the complete reasoned inventory in the assertion value so any
    ;; malformed central marker reports every reviewed central site beside it.
    (should (cl-every (lambda (site) (stringp (nth 2 site)))
                      (nreverse central-sites)))))

(defconst zettel-workspace-test--user-facing-message-sites
  '(("commands.el" zettel-workspace--push-release-callback "zettel: %s"
     "tells the user the release push they asked for landed, in the script's own words")
    ("commands.el" zettel-workspace--push-release-callback "zettel: release push failed: %s"
     "tells the user the release push they asked for failed, in the script's own words")
    ("commands.el" zettel-workspace-push-release "zettel: pushing master to origin as a release..."
     "acknowledges the interactive release push while it runs")
    ("commands.el" zettel-workspace-copy-reference "Copied: %s"
     "confirms an interactive clipboard write")
    ("commands.el" zettel-workspace-copy-workspace-name "Copied workspace name: %s"
     "confirms an interactive clipboard write")
    ("commands.el" zettel-workspace-open-most-recent-workspace
     "All workspaces visited -- cycle reset"
     "reports the interactive workspace-cycle boundary")
    ("commands.el" zettel-workspace-switch-to-previous-workspace
     "[zettel] No previous workspace or thread to switch to"
     "tells the user SPC TAB TAB found no other workspace or thread to go back to")
    ("commands.el" zettel-workspace-switch-sidebar-app
     "[zettel] The sidebar shows no app yet to switch from"
     "tells the user SPC SPC pressed before the first roster had nothing to switch from")
    ("commands.el" zettel-workspace-switch-sidebar-app
     "[zettel] No workspace to switch to"
     "tells the user SPC SPC from Chat found no workspace to go back to")
    ("commands.el" zettel-workspace--jump-to-ranked-workspace "[zettel] %s"
     "tells the user SPC TAB g or M-0 or M-s-0 or M-) found no other workspace to jump to, in the gesture's own words")
    ("commands.el" zettel-workspace-switch-to-repository-lead
     "[zettel] No repository lead to switch to"
     "tells the user SPC TAB l found no repository space holding the shown workspace")
    ("commands.el" zettel-workspace-switch-to-repository-lead
     "[zettel] Already on the repository's lead"
     "tells the user SPC TAB l was pressed on the repository's lead itself")
    ("commands.el" zettel-workspace--select-section-key
     "[zettel] No workspace %d in %s -- its last is %S"
     "explains why the number key pressed over a shown section did nothing")
    ("commands.el" zettel-workspace-switch-to-workspace
     "[zettel] No workspace tabs on the bar"
     "explains why the requested interactive switch did nothing")
    ("commands.el" zettel-workspace-switch-to-workspace
     "[zettel] No workspace tab %d -- the bar's last is %S"
     "explains why the requested interactive switch did nothing")
    ("commands.el" zettel-workspace-switch-to-workspace
     "[zettel] Tab %d (%s) is still opening"
     "explains why the requested interactive switch did nothing")
    ("commands.el" zettel-workspace--act-on-tab-slot
     "[zettel] The current workspace has no tab to %s"
     "explains why the requested interactive swap or move did nothing")
    ("commands.el" zettel-workspace--act-on-tab-slot
     "[zettel] No workspace tab %d -- the bar's last is %S"
     "explains why the requested interactive swap or move did nothing")
    ("commands.el" zettel-workspace--act-on-tab-slot
     "[zettel] %s is already tab %d"
     "explains why the requested interactive swap or move did nothing")
    ("core.el" zettel-workspace--migrate-legacy-state
     "[zettel] migrated state %s -> %s"
     "announces an on-disk state migration")
    ("core.el" zettel-workspace--migrate-legacy-state
     "[zettel] WARNING: state migration %s -> %s failed: %S"
     "warns that on-disk state still needs user attention")
    ("core.el" zettel-workspace--do-log-to-file
     "[zettel] LOG SINK FAILURE path=%s error=%S"
     "the failed sink cannot persist its own emergency")
    ("core.el" zettel-workspace--emit-message "%s"
     "the canonical presentation boundary intentionally owns all log echoes")
    ("core.el" zettel-workspace-toggle-debug "[zettel] debug logging: %s"
     "confirms the interactive visibility toggle")
    ("core.el" zettel-workspace-set-log-file-level
     "[zettel] durable log level: %s"
     "confirms the interactive durability threshold")
    ("core.el" zettel-workspace-toggle-verbose-to-disk
     "[zettel] verbose logging to disk: %s%s"
     "confirms the interactive verbose-record toggle")
    ("core.el" zettel-workspace-print-git-branch
     "Zettel loaded on branch: %s"
     "answers the interactive branch-report command")
    ("daemon-link.el" zettel-workspace-link--faults-standing "zettel: %s"
     "surfaces a failed deploy (the daemon's loud faults) however it was started")
    ("daemon.el" zettel-workspace-frontend-daemon-ensure "zettel: %s"
     "surfaces a daemon readiness failure to the requesting user")
    ("daemon.el" zettel-workspace-frontend-daemon-stop
     "zettel: no daemon link to stop"
     "explains why the interactive stop did nothing")
    ("daemon.el" zettel-workspace-frontend-daemon-stop
     "zettel: daemon shutting down"
     "confirms acceptance of the interactive stop")
    ("daemon.el" zettel-workspace-frontend-daemon-stop
     "zettel: daemon refused the shutdown"
     "reports refusal of the interactive stop")
    ("daemon.el" zettel-workspace-frontend-daemon-stop
     "zettel: could not reach the daemon to stop it"
     "reports failure of the interactive stop")
    ("daemon.el" zettel-workspace-frontend-daemon-restart
     "zettel: not restarted: %s"
     "reports the daemon-provided reason why interactive restart aborted")
    ("daemon.el" zettel-workspace-frontend-daemon-restart
     "zettel: not restarted: the accepted daemon stop never completed"
     "reports that interactive restart timed out before daemon departure")
    ("elisp-build.el" zettel-workspace-elisp-reload-handle
     "zettel: elisp reload REFUSED -- the deploy is for %s, this Emacs runs %s"
     "tells the user a deploy's reload was refused because it names another checkout")
    ("elisp-build.el" zettel-workspace--elisp-reload-report-heartbeat
     "zettel: elisp reload left required timers unarmed: %s"
     "tells the user the reload left the editor's heartbeat broken")
    ("elisp-build.el" zettel-workspace--elisp-reload-run
     "zettel: elisp reload FAILED -- %s names no module"
     "tells the user the reload loaded nothing and why")
    ("elisp-build.el" zettel-workspace--elisp-reload-run
     "zettel: elisp reload FAILED -- %s could not be read: %s"
     "tells the user the reload loaded nothing and why")
    ("elisp-build.el" zettel-workspace--elisp-reload-finish
     "zettel: elisp reload: %d module(s) failed to load: %s"
     "tells the user which modules the reload could not load")
    ("emoji.el" zettel-workspace-install-commit-emoji-hook
     "Backed up existing hook to %s"
     "reports the backup made by the interactive installer")
    ("emoji.el" zettel-workspace-install-commit-emoji-hook
     "Installed prepare-commit-msg hook to %s"
     "confirms the interactive installer")
    ("find-file-workspace.el" zettel-workspace-find-file-workspace-reset
     "zettel: find-file routing reset"
     "confirms the interactive routing reset")
    ("find-file-workspace.el" zettel-workspace--ffw-acquire
     "zettel: could not open the workspace for %s; opening the file here"
     "warns the user that file placement differs from the request")
    ("held-edit.el" zettel-workspace--held-edit-enter
     "zettel: no composer is open to edit the held prompt in; the edit is cancelled"
     "tells the user why the held-prompt edit they began did not reach a composer")
    ("held-edit.el" zettel-workspace--held-edit-enter
     "zettel: the held prompt carries content the composer cannot hold; the edit is cancelled"
     "tells the user why the held-prompt edit they began was cancelled")
    ("held-edit.el" zettel-workspace--held-edit-on-refusal
     "zettel: editing the held prompt was refused -- %s"
     "reports why the user's held-prompt edit step was not taken")
    ("history.el" zettel-workspace-history-search
     "[zettel] input history is empty"
     "answers the interactive history search")
    ("host.el" zettel-workspace-host--unheld-select-refused "[zettel] The switch to %s did not happen (%s): pick it again"
     "tells the user the workspace they picked could not be switched to, and that picking it again retries")
    ("host.el" zettel-workspace-host-request-switch
     "[zettel] Cannot switch to %s: the daemon has not registered it"
     "explains why the user's switch request went nowhere")
    ("host.el" zettel-workspace-host--switch-held
     "[zettel] Cannot switch to %s: no daemon connection"
     "explains why the user's switch request went nowhere")
    ("input.el" zettel-workspace--input-resent
     "rollback: done, the prompt was sent again"
     "tells the user the rollback they asked for is done and their words were sent in the prompt's place")
    ("input.el" zettel-workspace--input-refilled
     "rollback: done"
     "tells the user the rollback they asked for is done")
    ("input.el" zettel-workspace-input-selection-escape
     "%s"
     "warns, in the minibuffer, that a second consecutive command-mode escape clears the feed selection")
    ("input.el" zettel-workspace--input-on-success
     "[zettel] Asked %s…"
     "tells the user their question about a card was handed to an intake workspace")
    ("input.el" zettel-workspace--input-on-bubble-refusal
     "zettel: the prompt was refused for this agent (%S)"
     "reports a prompt refusal requiring user action")
    ("input.el" zettel-workspace--input-on-bubble-refusal
     "zettel: refused -- %s%s"
     "reports a prompt refusal requiring user action")
    ("input.el" zettel-workspace--input-say-refusal
     "zettel: %s%s"
     "tells the user why their prompt was refused: the cold gate, no session yet, or an ask that settled first")
    ("input.el" zettel-workspace--input-on-error
     "zettel: refused -- a merge is in flight for this workspace"
     "reports why the user's prompt was not accepted")
    ("input.el" zettel-workspace--input-on-error
     "zettel: this submission's key was already accepted; the earlier submission stands"
     "reports idempotent acceptance to the submitting user")
    ("input.el" zettel-workspace--input-on-error
     "zettel: model change refused%s"
     "tells the user their model change was refused, in the refusal's own words")
    ("input.el" zettel-workspace--input-on-error
     "zettel: submission refused (%S)"
     "reports why the user's prompt was not accepted")
    ("input.el" zettel-workspace--input-on-update-response-failure
     "zettel: the daemon did not answer the update; it was not held (input history keeps: %s)"
     "tells the user their update of a response was not sent or held, with its words")
    ("input.el" zettel-workspace--input-on-failure
     "zettel: the daemon did not answer; the prompt is held"
     "tells the user their submitted text is held for the daemon")
    ("input.el" zettel-workspace--input-hold
     "zettel: the prompt could not be saved for the daemon (%s); it is in the input history: %s"
     "tells the user their prompt could not be held, with its words")
    ("input.el" zettel-workspace-send-held-now
     "zettel: no prompt sent from this composer to send now"
     "tells the user the send-now chord had no sent prompt to release")
    ("input.el" zettel-workspace-send-held-now
     "zettel: send now: %s"
     "tells the user why the daemon refused to send their held prompt now")
    ("keybindings.el" zettel-workspace-reload-config "[zettel] Reloaded %s"
     "confirms the interactive source reload")
    ("magit.el" zettel-workspace-magit-copy-commit-link
     "GitHub commit link copied to clipboard: %s"
     "confirms an interactive clipboard write")
    ("magit.el" zettel-workspace-open-workspace-pr-in-browser "Opened PR: %s"
     "confirms the interactive browser action")
    ("magit.el" zettel-workspace-magit-log-commit
     "zettel: %s is not among the commits %s's log shows"
     "tells the user the commit they clicked is not in the log that opened")
    ("persistent-wifi.el" zettel-workspace-persistent-wifi-handle "zettel: %s"
     "tells the user the machine's persistent-wifi standing changed")
    ("persistent-wifi.el" zettel-workspace-persistent-wifi--on-success "zettel: %s · %s · %s"
     "reports what the user's persistent-wifi toggle left, step by step")
    ("prompt-queue.el" zettel-workspace-queue-deferred-prompt
     "zettel: no input to queue"
     "explains why the interactive queue command did nothing")
    ("prompt-queue.el" zettel-workspace-queue-deferred-prompt
     "zettel: deferred the prompt for %s (it runs as its own turn once the current one ends)"
     "confirms the interactive queue command")
    ("roster.el" zettel-workspace-roster--roll-back
     "[zettel] Could not show %s, so the selection stays on %s"
     "tells the user the workspace they were taken to could not be shown, and where the selection stays")
    ("roster.el" zettel-workspace-roster-echo-finished
     "Agent finished in workspace: %s"
     "is the configured user-facing completion notification")
    ("sidebar-view.el" zettel-workspace-toggle-fullscreen-mode
     "[zettel] Fullscreen mode %s"
     "tells the user whether their fullscreen toggle turned the mode on or off")
    ("spell.el" zettel-workspace--spell-exchange
     "Spellcheck: %s did not answer for %S (%s); the word was left unchecked"
     "tells the user the spell checker was too slow to check a word")
    ("spell.el" zettel-workspace--spell-exchange
     "Spellcheck: %s did not answer for %S (%s); the spell process was reset"
     "tells the user the spell checker had stopped and was reset")
    ("status.el" zettel-workspace-tabbar-apply-row-count
     "zettel: tab-bar set to %s on this frame"
     "confirms the interactive tab-bar layout command")
    ("terminal.el" zettel-workspace-terminal-finished
     "zettel: the command %s; SPC o t shows its output"
     "tells the user the shell code block they ran failed or was interrupted, since its terminal popup closes on exit")
    ("threads.el" zettel-workspace-threads--create "[zettel] Starting a thread…"
     "tells the user their new-thread question was sent")
    ("threads.el" zettel-workspace-threads--create "[zettel] The thread was not started: the daemon could not be reached"
     "reports why the user's new thread was not started")
    ("threads.el" zettel-workspace-threads--created "[zettel] Thread %s started"
     "confirms the user's new thread, by its name")
    ("threads.el" zettel-workspace-threads--created "[zettel] The thread was not started: %s"
     "reports why the daemon refused the user's new thread")
    ("threads.el" zettel-workspace-threads--created "[zettel] The daemon answered the new thread with %S"
     "reports an answer to the user's new thread this build cannot read")
    ("threads.el" zettel-workspace-thread-send-background "[zettel] Asked %s"
     "confirms the question sent to the last thread without switching to it, by the thread's name")
    ("threads.el" zettel-workspace-threads--open-recent-launched
     "[zettel] There is no thread yet; SPC TAB t starts one"
     "tells the user who opened Chats from outside Emacs that there is no thread to show")
    ("verbs.el" zettel-workspace-verbs--on-refusal "%s refused: %s"
     "tells the user why a workspace with nothing left to restore it from cannot be opened")
    ("verbs.el" zettel-workspace-verbs--on-refusal "zettel: %s"
     "tells the user which workspace of the family stands in the way of their command")
    ("verbs.el" zettel-workspace-verbs--on-refusal
     "%s refused: the shim's lock helper %s %s; no other process owns this conversation"
     "tells the user the shim's lock helper failed, with its binary and how it failed")
    ("verbs.el" zettel-workspace-verbs--on-refusal "%s refused: %s%s"
     "reports a workspace command refusal to its user")
    ("verbs.el" zettel-workspace-verbs--send
     "zettel: %s failed -- the daemon did not answer"
     "reports failure of the user's workspace command")
    ("verbs.el" zettel-workspace-verbs--offer-finish-children-choice
     "zettel: finish of %s cancelled; its children stay open"
     "confirms the user cancelled a finish of a workspace with open children")
    ("verbs.el" zettel-workspace-verbs--confirm-unfinished "zettel: %s stays open"
     "confirms the user declined to close a workspace over its unfinished work")
    ("verbs.el" zettel-workspace-verbs--finish-ref
     "zettel: finish of %s answered %s, not finished; its tab stays"
     "tells the user their finish was answered with a landing's outcome, so the tab stays")
    ("verbs.el" zettel-workspace-verbs--finish-ref
     "finish refused: workspaces landing into %s are deploying (%s); ask again once they land"
     "tells the user their confirmed finish waits on merges already deploying into the workspace")
    ("verbs.el" zettel-workspace-verbs--finish-ref "finish blocked -- %s"
     "reports why the finish the user confirmed was still refused")
    ("verbs.el" zettel-workspace-verb-kill "zettel: kill of %s FAILED: %s"
     "tells the user a kill they ordered failed after the daemon accepted it")
    ("verbs.el" zettel-workspace-verb-land "deploy enqueued"
     "confirms the user's land command")
    ("verbs.el" zettel-workspace-verb-restart "zettel: the restart failed: %s"
     "tells the user their restart failed")
    ("verbs.el" zettel-workspace-verb-interrupt "zettel: turn stopped"
     "confirms the user's interrupt stopped the running turn")
    ("verbs.el" zettel-workspace-verb-interrupt "zettel: turn stopped, prompt kept (%s)"
     "tells the user their interrupt stopped the turn but could not roll its prompt back, and why")
    ("verbs.el" zettel-workspace-verb-interrupt "zettel: nothing to interrupt"
     "tells the user there was no running turn to interrupt")
    ("verbs.el" zettel-workspace-verb-interrupt "zettel: %s stopped"
     "confirms the user's interrupt stopped the response updates and how many")
    ("verbs.el" zettel-workspace-verb-interrupt "zettel: turn stopped, %s also ended"
     "confirms the interrupt stopped the turn and how many agents it also ended")
    ("verbs.el" zettel-workspace-verb-interrupt "zettel: the interrupt answer could not be read"
     "tells the user the interrupt outcome could not be read")
    ("verbs.el" zettel-workspace-verb-interrupt "zettel: turn left running"
     "tells the user the interrupt left the turn running")
    ("verbs.el" zettel-workspace-verbs--focus-merge-queue-offer
     "zettel: the merge is queued -- Evict, Prioritize or Cancel in its bubble"
     "tells the user their interrupt raised the merge-queue question and where to answer it")
    ("verbs.el" zettel-workspace-verb-set-priority "zettel: priority %s"
     "confirms the user's priority command")
    ("verbs.el" zettel-workspace-verb-set-backlogged "zettel: %s %s"
     "confirms the user's hide or show of a workspace")
    ("verbs.el" zettel-workspace-verb-show-ref "zettel: %s shown"
     "confirms the hidden workspace the user asked to show again is shown")
    ("verbs.el" zettel-workspace-verb-retry-vendor-error "%s"
     "reports what the user's RET in an empty composer did to the scheduled retry")
    ("verbs.el" zettel-workspace-remote-control-toggle "zettel: remote control %s for %s"
     "reports the remote-control mode the user's toggle left")
    ("verbs.el" zettel-workspace-remote-control-toggle "zettel: %s"
     "reports why the user's remote-control toggle was refused")
    ("verbs.el" zettel-workspace-send-backlogged-keepalives "zettel: %s"
     "reports how the user's keep-alive to the hidden workspaces went")
    ("verbs.el" zettel-workspace-verb-swap "zettel: swapped %s with %s"
     "confirms the user's swap command")
    ("verbs.el" zettel-workspace-verbs--no-tab-to-take
     "zettel: %s and %s are in different repositories, so %s cannot take that tab"
     "explains why the daemon refused the user's swap or move command")
    ("verbs.el" zettel-workspace-verbs--no-tab-to-take
     "zettel: %s and %s are not siblings, so %s cannot take that tab"
     "explains why the daemon refused the user's swap or move command")
    ("verbs.el" zettel-workspace-verb-move "zettel: moved %s onto %s's tab"
     "confirms the user's move command")
    ("verbs.el" zettel-workspace-verbs-select-minted
     "zettel: the new workspace carries no directory to switch to"
     "reports why the requested new workspace cannot be selected")
    ("verbs.el" zettel-workspace-verb-shutdown-schedule "zettel: shutdown %s"
     "confirms the user's shutdown-schedule command")
    ("verbs.el" zettel-workspace-verbs--merge-queue-on-error
     "merge-queue refused: the daemon's registry does not hold repository %S"
     "reports why the user's merge-queue command was refused")
    ("verbs.el" zettel-workspace-verb-merge-queue "zettel: merge queue %s"
     "confirms the user's merge-queue command")
    ("verbs.el" zettel-workspace-verbs--deploy-on-success "zettel: deploy%s: %s"
     "reports every component's decision for the user's deploy command")
    ("verbs.el" zettel-workspace-verbs--deploy-on-error "zettel: deploy refused: %s"
     "reports why the user's deploy command was refused, with its detail"))
  "Every permitted production `message' call and its user-facing reason.")

(ert-deftest zettel-workspace-test-message-sites-are-explicitly-user-facing ()
  "No diagnostic may use `message' unless this audit names its user purpose."
  ;; Arrange / Act
  (let ((actual
         (mapcar (lambda (call)
                   (list (car call) (cadr call) (nth 1 (nth 2 call))))
                 (zettel-workspace-test--production-source-calls '(message))))
        (allowed
         (mapcar (lambda (entry)
                   (should (and (stringp (nth 3 entry))
                                (not (string-empty-p (nth 3 entry)))))
                   (cl-subseq entry 0 3))
                 zettel-workspace-test--user-facing-message-sites)))
    ;; Assert
    (should (equal actual allowed))))

(ert-deftest zettel-workspace-test-log-excerpt-is-every-excerpt-s-one-cut ()
  "No Zettel source but core.el writes the excerpt marker by hand."
  ;; Arrange
  (let ((dir (file-name-directory (symbol-file 'zettel-workspace--log-excerpt)))
        (hand-rolled nil))
    (dolist (file (directory-files dir t "\\`[a-z-]+\\.el\\'"))
      (unless (or (string-prefix-p "test-" (file-name-nondirectory file))
                  (equal (file-name-nondirectory file) "core.el"))
        (with-temp-buffer
          (insert-file-contents file)
          ;; Act
          (when (search-forward "more characters not logged]" nil t)
            (push (file-name-nondirectory file) hand-rolled)))))
    ;; Assert
    (should (null hand-rolled))))

;;;; ---- log-site.el ----

(defconst zettel-workspace-test-log-site--macros
  '((zettel-workspace--log . 1) (zettel-workspace--log-verbose . 1) (zettel-workspace--info . 1)
    (zettel-workspace--warn . 1) (zettel-workspace--warn-once . 2) (zettel-workspace--error . 1)
    (zettel-workspace--fatal . 1) (zettel-workspace--log-decision . 3)
    (zettel-workspace--backend-phase . 1) (zettel-workspace--phase-echo . 1)
    (zettel-workspace--log-at . 2) (zettel-workspace--log-msg . 0)
    (zettel-workspace--boot-info . 0) (zettel-workspace--boot-warn . 0)
    (zettel-workspace-open-tabs--say . 0))
  "Every log macro, with how many arguments precede its template.
`zettel-workspace--boot-info', `zettel-workspace--boot-warn' (config.el) and
`zettel-workspace-open-tabs--say' (open-tabs.el) are log macros of their own
files, passing their template on to a rung.")

(defun zettel-workspace-test-log-site--source-files ()
  "Every Elisp source of the module: `lisp/*.el' and config.el."
  (cons (expand-file-name "config.el" zettel-workspace-test--module-root)
        (directory-files zettel-workspace-test--module-dir t "\\.el\\'")))

(defun zettel-workspace-test-log-site--scan-form (form file enclosing quasi visit)
  "Call VISIT on every log macro call in FORM, read from FILE.
ENCLOSING is the innermost definition's name around FORM, or nil; QUASI
is non-nil inside a backquote.  VISIT gets (FILE FUNCTION TEMPLATE QUASI
CALL).  Quoted data holds no calls and is not walked."
  (when (and (consp form) (not (eq (car form) 'quote)))
    (let ((enclosing (or (zettel-workspace-log-site-definition-name form) enclosing))
          (quasi (or quasi (eq (car form) '\`)))
          (lead (and (symbolp (car form))
                     (cdr (assq (car form) zettel-workspace-test-log-site--macros)))))
      (when (and lead (proper-list-p form) (> (length form) lead))
        (funcall visit file
                 (or enclosing (file-name-nondirectory file))
                 (nth (1+ lead) form) quasi form))
      (while (consp form)
        (zettel-workspace-test-log-site--scan-form (car form) file enclosing quasi visit)
        (setq form (cdr form))))))

(defun zettel-workspace-test-log-site--scan ()
  "Scan every source; answer (:sites ((KEY FUNCTION TEMPLATE FILE) ...) :faults
(TEXT ...))."
  (let ((sites nil) (faults nil))
    (dolist (file (zettel-workspace-test-log-site--source-files))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (condition-case nil
            (while t
              (zettel-workspace-test-log-site--scan-form
               (read (current-buffer)) file nil nil
               (lambda (file function template quasi call)
                 (cond
                  ;; A forwarding macro hands its own caller's template on.
                  ((and quasi (consp template) (eq (car template) '\,)))
                  (quasi
                   (push (format "%s: %S is written inside a backquote, so its site would be keyed by wherever the macro expands; move it into a function"
                                 (file-name-nondirectory file) call)
                         faults))
                  ((not (stringp template))
                   (push (format "%s: %S has no literal template"
                                 (file-name-nondirectory file) call)
                         faults))
                  (t
                   (push (list (zettel-workspace-log-site-key zettel-workspace-log-site-runtime
                                                        function template)
                               function template (file-name-nondirectory file))
                         sites))))))
          (end-of-file nil))))
    (list :sites (nreverse sites) :faults (nreverse faults))))

(ert-deftest zettel-workspace-test-log-site-scan-finds-every-call-literal ()
  "Every log call in every source has a literal template outside any backquote."
  ;; Act
  (let ((faults (plist-get (zettel-workspace-test-log-site--scan) :faults)))
    ;; Assert
    (should-not faults)))

(ert-deftest zettel-workspace-test-log-site-scan-finds-no-template-twice-in-one-function ()
  "No two calls in one function write one template: each gets its own wording."
  ;; Arrange
  (let ((seen (make-hash-table :test #'equal))
        (twice nil))
    ;; Act
    (dolist (site (plist-get (zettel-workspace-test-log-site--scan) :sites))
      (let ((where (list (nth 1 site) (nth 2 site))))
        (when (gethash where seen)
          (push (format "%s: %s writes %S twice" (nth 3 site) (nth 1 site) (nth 2 site))
                twice))
        (puthash where t seen)))
    ;; Assert
    (should-not (delete-dups twice))))

(ert-deftest zettel-workspace-test-log-site-scan-finds-no-colliding-keys ()
  "No two sites, of different functions or templates, share one key."
  ;; Arrange
  (let ((owners (make-hash-table :test #'equal))
        (collisions nil))
    ;; Act
    (dolist (site (plist-get (zettel-workspace-test-log-site--scan) :sites))
      (let ((owner (gethash (car site) owners))
            (this (list (nth 1 site) (nth 2 site))))
        (if (and owner (not (equal owner this)))
            (push (format "%s: %S and %S" (car site) owner this) collisions)
          (puthash (car site) this owners))))
    ;; Assert
    (should-not collisions)))

(ert-deftest zettel-workspace-test-log-site-scan-agrees-with-every-loaded-expansion ()
  "Every production site the scan finds was expanded, at load, under its own key."
  ;; Arrange
  (let ((missing nil))
    ;; Act
    (dolist (site (plist-get (zettel-workspace-test-log-site--scan) :sites))
      (unless (or (string-prefix-p "test-" (nth 3 site))
                  (equal (nth 3 site) "config.el")
                  (gethash (car site) zettel-workspace-log-site--expanded))
        (push (format "%s: %s %S" (nth 3 site) (nth 1 site) (nth 2 site)) missing)))
    ;; Assert
    (should-not missing)))

;;; test-rules-logging.el ends here
