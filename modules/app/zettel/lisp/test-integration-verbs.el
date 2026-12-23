;;; test-integration-verbs.el --- Integration: verbs.el against the fake daemon -*- lexical-binding: t; -*-

;;; Commentary:

;; Scenario 13 of elisp-fanout.md §14: every workspace and daemon-admin verb
;; Emacs wraps, asserted at the wire.
;;
;; Emacs commands are THIN WRAPPERS: send the request, await the ack, update
;; editor state.  Every piece of real machinery — git, worktrees, session
;; lifecycle, merge orchestration — is the daemon's, so what a verb test can
;; legitimately assert is the REQUEST it sent and the editor-state update it
;; made, never a git effect.
;;
;; Vocabulary note (the contract's): FINISH is the only way a workspace
;; ends (landed, delivered or abandoned), and KILL ends its session alone.

;;; Code:

(require 'ert)
(require 'cl-lib)

(load (expand-file-name "test-integration-helpers.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

;; Production names this suite depends on (verbs.el, §9; host.el, §7).
(declare-function zettel-workspace-verb-kill "verbs")
(declare-function zettel-workspace-verb-open "verbs")
(declare-function zettel-workspace-verb-finish "verbs")
(declare-function zettel-workspace-verb-land "verbs")
(declare-function zettel-workspace-verb-restart "verbs")
(declare-function zettel-workspace-verb-create "verbs")
(declare-function zettel-workspace-verb-set-priority "verbs")
(declare-function zettel-workspace-verb-shutdown-schedule "verbs")
(declare-function zettel-workspace-verb-merge-queue "verbs")
(declare-function zettel-workspace-daemon-health "verbs")
(declare-function zettel-workspace-session-health "verbs")
(declare-function zettel-workspace-host-register "host")
(declare-function zettel-workspace-host-subscribe "host")
(declare-function zettel-workspace-host-unsubscribe "host")
(declare-function zettel-workspace-connect-open "connect")
(declare-function zettel-workspace-connect-close "connect")
(declare-function zettel-workspace-link-primary "daemon-link")
(declare-function zettel-workspace--ws-known-p "workspace")
(declare-function zettel-workspace--ws-live-p "workspace")
(defvar zettel-workspace--workspaces)
(declare-function zettel-workspace--ws-put "workspace")
(declare-function zettel-workspace-frontend-daemon-stop "daemon")
(declare-function zettel-workspace-link-successor "daemon-link")
(declare-function zettel-workspace-host-faults "host")
(declare-function zettel-workspace-roster-subscribe "roster")
(declare-function zettel-workspace-merge-queue-pause "verbs")
(declare-function zettel-workspace-merge-queue-resume "verbs")
(declare-function zettel-workspace-create-workspace "verbs")
(declare-function zettel-workspace-create-child-workspace "verbs")
(declare-function zettel-workspace-fork-workspace "verbs")
(declare-function zettel-workspace-create-oneshot "verbs")
(declare-function zettel-workspace-open-workspace "verbs")
(declare-function zettel-workspace-daemon-shutdown-schedule "verbs")
(declare-function zettel-workspace-daemon-shutdown-cancel "verbs")
(declare-function zettel-workspace-daemon-shutdown-now "verbs")
(defvar zettel-workspace-roster-view)
(defvar zettel-workspace-roster-update-functions)
(defvar zettel-workspace-roster-finish-functions)

;;;; ---- Fixtures ----

(defconst zettel-workspace-itest-verbs--ws "itest-verbs-ws"
  "The Doom workspace name every verb in this suite targets.")

(defconst zettel-workspace-itest-verbs--dir
  (zettel-workspace-itest--fixture-dir "verbs-ws")
  "The workspace directory registered for that workspace.")

(defconst zettel-workspace-itest-verbs--repo
  (list :id "repo-itest" :dir (zettel-workspace-itest--fixture-dir "verbs-repo"))
  "The RepositoryRef fixture, as it would arrive from the roster's repository
space.")

(defmacro zettel-workspace-itest-verbs--with-workspace (daemon ref &rest body)
  "Register and subscribe the suite's workspace on DAEMON, then run BODY.
REF is bound to the minted WorkspaceRef.  Every verb resolves its ref
through `zettel-workspace-host-ref', so the workspace must be registered first."
  (declare (indent 2) (debug (form symbolp body)))
  `(let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address ,daemon))))
     (unwind-protect
         (let ((,ref nil))
           ;; `zettel-workspace--workspaces' outlives a scenario, and a teardown
           ;; TOMBSTONES rather than removes, so a fixture that reused the
           ;; name would start already-dead.  The record is dropped outright
           ;; here, which no production path may do.
           (remhash zettel-workspace-itest-verbs--ws zettel-workspace--workspaces)
           (zettel-workspace--ws-put zettel-workspace-itest-verbs--ws
                               :project-dir zettel-workspace-itest-verbs--dir)
           (zettel-workspace-host-register conn zettel-workspace-itest-verbs--dir
                                     (lambda (minted) (setq ,ref minted)))
           (zettel-workspace-itest--wait-until (lambda () ,ref) nil
                                         "RegisterWorkspace to answer")
           (zettel-workspace-host-subscribe conn zettel-workspace-itest-verbs--ws ,ref)
           (zettel-workspace-itest--await-subscriber ,daemon "host" (plist-get ,ref :id))
           ,@body)
       (ignore-errors (zettel-workspace-host-unsubscribe zettel-workspace-itest-verbs--ws))
       (zettel-workspace-connect-close conn))))

(defun zettel-workspace-itest-verbs--body (daemon method)
  "Return DAEMON's first recorded request body for METHOD."
  (car (zettel-workspace-itest--call-bodies daemon method)))

(defmacro zettel-workspace-itest-verbs--with-primary (daemon var &rest body)
  "Run BODY with VAR bound to a connection on DAEMON standing in as the primary.
Several verbs address no particular workspace -- CreateWorkspace,
UpdateShutdownSchedule, UpdateMergeQueue, DaemonHealth, OpenWorkspace, and
`zettel-workspace-frontend-daemon-stop' -- so `zettel-workspace-verbs--conn'
(and
`zettel-workspace-frontend-daemon-stop' directly) falls back to
`zettel-workspace-link-primary' rather than a workspace's own connection.  This
fixture stands that fallback up against DAEMON directly, without
daemon-link.el's own reconnect machinery."
  (declare (indent 2) (debug (form symbolp body)))
  `(let ((,var (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address ,daemon))))
     (unwind-protect
         (cl-letf (((symbol-function 'zettel-workspace-link-primary) (lambda () ,var)))
           ,@body)
       (zettel-workspace-connect-close ,var))))

(defun zettel-workspace-itest-verbs--host-live-with-faults (fault-detail)
  "Return a HostWorkspace protojson alist: a LIVE, open session with one fault.
FAULT-DETAIL is that fault's `detail' string.  Every non-optional field of
the live arm is populated, matching what `zettel-workspace-host--live' requires
to resolve at all.

THE FAULT NAMES ITS KIND.  \"`detail' supplements it and never replaces
it, so a fault with no kind is a contract breach\"
(`zettel-workspace-wire-decode-host-fault-kind'), and `opened_at_ms' is
required beside it -- a fixture missing either is refused while decoding,
which leaves the push landing NO host state at all."
  `((existing . ((id . ((value . "host-session-verbs")))
                 (live . ((generation . ((value . "gen-1")))
                          (shimAttached . t)
                          (claude . ((sessionId . "vendor-1")
                                     (configDir . "/home/itest/.claude")))
                          (backfill . ((done . ())))
                          (faults . [((detail . ,fault-detail)
                                      (openedAtMs . "1735689600000")
                                      (linkSevered . ()))])
                          (open . ())))))
    (naming . ()) (composerEntries . ())))

(defun zettel-workspace-itest-verbs--await-health (text)
  "Block until the health buffer carries TEXT.
THE BUFFER OUTLIVES THE SCENARIO -- every pull APPENDS into the one
`*zettel-workspace-health*\=' -- so waiting on the buffer's mere EXISTENCE is
satisfied instantly by the previous scenario's render and races the one
under test.  Waiting on the rendered TEXT is what actually observes this
pull.  Callers kill the buffer before acting so the text cannot be a
leftover either."
  (zettel-workspace-itest--wait-until
   (lambda ()
     (let ((buffer (get-buffer "*zettel-workspace-health*")))
       (and buffer
            (with-current-buffer buffer
              (string-match-p (regexp-quote text) (buffer-string))))))
   nil (format "the health buffer to carry %S" text)))

(defun zettel-workspace-itest-verbs--ack-logged-p (daemon op)
  "Return non-nil when DAEMON's log carries a success ack for OP.
Every verb logs through the SAME `elisp.verbs.ack' format string
(`zettel-workspace-verbs--send'), so the branch is read out of the expanded
MESSAGE field rather than the OPERATION slug, which cannot distinguish
them."
  (cl-some (lambda (record)
             (string-match-p (format "op=%s ws=" (regexp-quote op))
                             (or (alist-get 'message record) "")))
           (zettel-workspace-itest--log-entries daemon "elisp.verbs.ack" "info")))

;;;; ---- Per-verb requests ----

(ert-deftest zettel-workspace-itest-verbs-finish-delivered-sends-the-ref-and-the-outcome ()
  "A delivered finish sends the workspace's ref, echoed verbatim, and its outcome.
The finish does not stand: a blocked one is answered at once."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; Act.
      (zettel-workspace-verb-finish zettel-workspace-itest-verbs--ws :delivered)
      (zettel-workspace-itest--await-call daemon "FinishWorkspace")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "FinishWorkspace")))
        (should (equal (zettel-workspace-itest--body-field body 'workspace 'id)
                       (plist-get ref :id)))
        (should (assq 'delivered body))
        (should-not (assq 'land body))))))

(ert-deftest zettel-workspace-itest-verbs-finish-abandoned-sends-the-abandoned-outcome ()
  "An abandoned finish sends the `abandoned' arm and no other."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-finish zettel-workspace-itest-verbs--ws :abandoned)
      (zettel-workspace-itest--await-call daemon "FinishWorkspace")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "FinishWorkspace")))
        (should (assq 'abandoned body))
        (should-not (assq 'delivered body))))))

(ert-deftest zettel-workspace-itest-verbs-finish-success-tears-the-tab-down ()
  "A finish answered `finished' removes the tab; the roster's reconciliation
agrees.
Teardown is idempotent against the roster push that follows."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-finish zettel-workspace-itest-verbs--ws :delivered)
      (zettel-workspace-itest--await-call daemon "FinishWorkspace")
      ;; Assert: LIVENESS is what a torn-down tab loses.  `--ws-del'
      ;; TOMBSTONES the entry by design — the identity record survives so
      ;; reverse-lookups and the revival picker still resolve it — so
      ;; `--ws-known-p' stays true and says nothing about the tab.
      (zettel-workspace-itest--wait-until
       (lambda () (not (zettel-workspace--ws-live-p zettel-workspace-itest-verbs--ws)))
       nil "the finished workspace's tab to go away")
      (should-not (zettel-workspace--ws-live-p zettel-workspace-itest-verbs--ws)))))

(ert-deftest zettel-workspace-itest-verbs-finish-blocked-and-declined-keeps-the-tab ()
  "A `blocked' finish the user declines to force keeps the tab.
Unfinished work is discarded only on the user's yes, so a no sends the
daemon nothing more."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "FinishWorkspace"
                              '((error . ((blocked . ())))))
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
        ;; Act.
        (zettel-workspace-verb-finish zettel-workspace-itest-verbs--ws :delivered)
        (zettel-workspace-itest--await-log daemon "elisp.verbs.finish-force-declined" "info")
        ;; Assert.
        (should (zettel-workspace--ws-live-p zettel-workspace-itest-verbs--ws))
        (should (= 1 (length (zettel-workspace-itest--calls daemon "FinishWorkspace"))))))))

(ert-deftest zettel-workspace-itest-verbs-kill-echoes-the-ref ()
  "KillWorkspace sends the ref; it never blocks and never warns.
The big red button: forced session death; the workspace stays open."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; Act.
      (zettel-workspace-verb-kill zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "KillWorkspace")
      ;; Assert.
      (should (equal (zettel-workspace-itest--body-field
                      (zettel-workspace-itest-verbs--body daemon "KillWorkspace")
                      'workspace 'id)
                     (plist-get ref :id))))))

(ert-deftest zettel-workspace-itest-verbs-open-echoes-a-closed-rows-ref ()
  "OpenWorkspace just opens; any revival happens under the hood.
Its ref comes from a FINISHED roster row, which is the only place Emacs can
learn about a workspace it has no tab for."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; Act.
      (zettel-workspace-verb-open ref)
      (zettel-workspace-itest--await-call daemon "OpenWorkspace")
      ;; Assert.
      (should (equal (zettel-workspace-itest--body-field
                      (zettel-workspace-itest-verbs--body daemon "OpenWorkspace")
                      'workspace 'id)
                     (plist-get ref :id))))))

(ert-deftest zettel-workspace-itest-verbs-land-enqueues-and-keeps-no-state ()
  "A landing='s FinishWorkspace success means ENQUEUED, and Emacs keeps no deploy
state.
The deploy's whole life from there is the webapp feed's bubble and the
roster/footer; Emacs's durable merged memory was REMOVED."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; Act.
      (zettel-workspace-verb-land zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "FinishWorkspace")
      ;; Assert: the request carried the ref, and the tab is untouched — a
      ;; merged tab is neither hidden nor greyed by Emacs.
      (should (equal (zettel-workspace-itest--body-field
                      (zettel-workspace-itest-verbs--body daemon "FinishWorkspace")
                      'workspace 'id)
                     (plist-get ref :id)))
      (should (zettel-workspace--ws-live-p zettel-workspace-itest-verbs--ws)))))

(ert-deftest zettel-workspace-itest-verbs-restart-sends-no-force-field ()
  "A restart sends the workspace alone: there is no `force' field.
The daemon owns everything the restart entails, webapp bounce included, and
every restart is immediate."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-restart zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "RestartWorkspace")
      ;; Assert.
      (should-not (string-match-p
                   "\"force\""
                   (car (zettel-workspace-itest--call-raw-bodies daemon "RestartWorkspace")))))))

;;;; ---- CreateWorkspace: the two forms and the creation facts ----

(ert-deftest zettel-workspace-itest-verbs-create-standard-sends-the-repository ()
  "The standard form names the repository; THE DAEMON names and creates all.
The RepositoryRef comes from the roster's repository space, and no account
field exists — the account is DETERMINED by the repo-under-root rule."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo :standard)
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")))
        (should (equal (zettel-workspace-itest--body-field body 'repository 'id) "repo-itest"))
        ;; `standard' with nothing set is `{}', which parses back to nil, so
        ;; PRESENCE is the assertion — the same shape the fork and priority
        ;; cases assert.
        (should (assq 'standard body))))))

(ert-deftest zettel-workspace-itest-verbs-create-standard-carries-the-initial-prompt ()
  "An initial prompt rides the standard form as UserSaid.
Creation and the first prompt are one act: no host materialization
round-trip exists."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo
                              :standard :initial-prompt "fix the flake")
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert.
      (let* ((body (zettel-workspace-itest-verbs--body daemon "CreateWorkspace"))
             (blocks (zettel-workspace-itest--body-field
                      body 'standard 'initialPrompt 'content 'blocks)))
        (should (equal (zettel-workspace-itest--body-field (car blocks) 'text 'text)
                       "fix the flake"))))))

(ert-deftest zettel-workspace-itest-verbs-create-one-shot-sends-its-prompt-alone ()
  "The one-shot form rides the request as its prompt and its relationship alone.
ONE-SHOTS ride the wire now: Emacs supplies {prompt, model, parentage}
and the DAEMON owns naming, worktree and decoration.  There is no finish
choice at all -- completion is the repository's own directive."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo
                              :one-shot :prompt "land the fix")
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert.
      (let ((one-shot (zettel-workspace-itest--body-field
                       (zettel-workspace-itest-verbs--body daemon "CreateWorkspace") 'oneShot)))
        (should (assq 'prompt one-shot))
        (should (equal (mapcar #'car one-shot) '(prompt relationship)))))))

(ert-deftest zettel-workspace-itest-verbs-create-owner-carries-the-owners-ref ()
  "A child workspace names its parent by ref, inside its relationship.
Ownership is a creation fact the daemon derives everything else from; the
ref is echoed, never rebuilt from a path."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; Act.
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo :standard
                              :owner ref :fork-of ref)
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert.
      (should (equal (zettel-workspace-itest--body-field
                      (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")
                      'standard 'relationship 'child 'parent 'id)
                     (plist-get ref :id))))))

(ert-deftest zettel-workspace-itest-verbs-create-fork-names-its-context ()
  "A forked context names the workspace whose conversation it copies."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; Act.
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo :standard
                              :fork-of ref)
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")))
        (should (equal (zettel-workspace-itest--body-field body 'contextOrigin 'fork 'workspace 'id)
                       (plist-get ref :id)))))))

(ert-deftest zettel-workspace-itest-verbs-create-without-fork-is-fresh ()
  "Without a fork, the context origin says FRESH: nothing is implied."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; Act.
      (ignore ref)
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo :standard)
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")))
        (should (assq 'fresh (zettel-workspace-itest--body-field body 'contextOrigin)))))))

(ert-deftest zettel-workspace-itest-verbs-create-priority-rides-as-an-arm ()
  "A creation priority rides as the WorkspacePriority level ARM.
Every state is a oneof, never an enum, so a priority is `{p1:{}}' rather
than a number to compare."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo :standard
                              :priority :p1)
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")))
        (should (assq 'p1 (zettel-workspace-itest--body-field body 'priority)))))))

(ert-deftest zettel-workspace-itest-verbs-create-success-opens-no-tab-itself ()
  "Create success does nothing to the editor: the ROSTER push opens the tab.
The workspace appears on the roster and Emacs reacts — the same reactive
model as the webapp."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (let ((before (zettel-workspace--ws-known-p "itest-verbs-created")))
        ;; Act.
        (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo :standard)
        (zettel-workspace-itest--await-call daemon "CreateWorkspace")
        ;; Assert.
        (should (equal before (zettel-workspace--ws-known-p "itest-verbs-created")))))))

;;;; ---- SetWorkspacePriority ----

(ert-deftest zettel-workspace-itest-verbs-set-priority-sends-the-level-arm ()
  "Setting a priority sends its level arm beside the ref."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-set-priority zettel-workspace-itest-verbs--ws :p05)
      (zettel-workspace-itest--await-call daemon "SetWorkspacePriority")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "SetWorkspacePriority")))
        (should (assq 'p05 (zettel-workspace-itest--body-field body 'priority)))))))

(ert-deftest zettel-workspace-itest-verbs-clear-priority-omits-the-field ()
  "CLEARING a priority is the ABSENCE of the field, never a sentinel level.
`priority' is `optional' for exactly this reason."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-set-priority zettel-workspace-itest-verbs--ws nil)
      (zettel-workspace-itest--await-call daemon "SetWorkspacePriority")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "SetWorkspacePriority")))
        (should-not (assq 'priority body))))))

(ert-deftest zettel-workspace-itest-verbs-hide-sends-the-hide-arm ()
  "Hiding a workspace (`SPC TAB h') sends the `hide' arm beside the ref."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; Act.
      (zettel-workspace-hide-workspace zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "SetWorkspaceBacklogged")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "SetWorkspaceBacklogged")))
        (should (assq 'hide body))
        (should-not (assq 'show body))
        (should (equal (alist-get 'id (alist-get 'workspace body)) (plist-get ref :id)))))))

(ert-deftest zettel-workspace-itest-verbs-show-sends-the-show-arm-then-selects ()
  "Showing a backlogged workspace sends the `show' arm, then selects that
workspace."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; Act.
      (zettel-workspace-verb-set-backlogged zettel-workspace-itest-verbs--ws nil)
      (zettel-workspace-itest--await-call daemon "SetWorkspaceBacklogged")
      (zettel-workspace-itest--await-call daemon "SelectWorkspace")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "SetWorkspaceBacklogged")))
        (should (assq 'show body))
        (should-not (assq 'hide body)))
      (should (equal (alist-get 'id (alist-get 'workspace
                                               (zettel-workspace-itest-verbs--body
                                                daemon "SelectWorkspace")))
                     (plist-get ref :id))))))

;;;; ---- SwapWorkspaces ----

(ert-deftest zettel-workspace-itest-verbs-swap-sends-both-refs ()
  "A swap sends the workspace's ref and the target's over the wire."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (let ((host-ref (symbol-function 'zettel-workspace-host-ref))
            (other '(:id "ws-itest-other" :dir "/tmp/itest-other")))
        (cl-letf (((symbol-function 'zettel-workspace-host-ref)
                   (lambda (ws) (if (equal ws "itest-other") other (funcall host-ref ws))))
                  ((symbol-function 'zettel-workspace--ws-require-known) (lambda (&rest _) nil)))
          ;; Act.
          (zettel-workspace-verb-swap zettel-workspace-itest-verbs--ws "itest-other")
          (zettel-workspace-itest--await-call daemon "SwapWorkspaces"))
        ;; Assert.
        (let ((body (zettel-workspace-itest-verbs--body daemon "SwapWorkspaces")))
          (should (equal (zettel-workspace-itest--body-field body 'workspace 'id) (plist-get ref :id)))
          (should (equal (zettel-workspace-itest--body-field body 'target 'id) "ws-itest-other")))))))

;;;; ---- MoveWorkspace ----

(ert-deftest zettel-workspace-itest-verbs-move-sends-both-refs ()
  "A move sends the workspace's ref and the target's over the wire."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (let ((host-ref (symbol-function 'zettel-workspace-host-ref))
            (other '(:id "ws-itest-other" :dir "/tmp/itest-other")))
        (cl-letf (((symbol-function 'zettel-workspace-host-ref)
                   (lambda (ws) (if (equal ws "itest-other") other (funcall host-ref ws))))
                  ((symbol-function 'zettel-workspace--ws-require-known) (lambda (&rest _) nil)))
          ;; Act.
          (zettel-workspace-verb-move zettel-workspace-itest-verbs--ws "itest-other")
          (zettel-workspace-itest--await-call daemon "MoveWorkspace"))
        ;; Assert.
        (let ((body (zettel-workspace-itest-verbs--body daemon "MoveWorkspace")))
          (should (equal (zettel-workspace-itest--body-field body 'workspace 'id) (plist-get ref :id)))
          (should (equal (zettel-workspace-itest--body-field body 'target 'id) "ws-itest-other")))))))

;;;; ---- Daemon-admin verbs ----

(ert-deftest zettel-workspace-itest-verbs-shutdown-schedule-sends-a-reason ()
  "A scheduled shutdown carries its REQUIRED reason.
Ruled 2026-08-29: the reason is required on schedule, so every client can
draw the standing banner with a cause."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-shutdown-schedule
       (list :arm :schedule :at-ms 1735689600000
             :reason (list :arm :deploy)))
      (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "UpdateShutdownSchedule")))
        (should (assq 'deploy (zettel-workspace-itest--body-field body 'schedule 'reason)))))))

(ert-deftest zettel-workspace-itest-verbs-shutdown-cancel-sends-the-cancel-arm ()
  "Cancelling a shutdown sends the `cancel' arm, which carries nothing."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-shutdown-schedule (list :arm :cancel))
      (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "UpdateShutdownSchedule")))
        (should (assq 'cancel body))))))

(ert-deftest zettel-workspace-itest-verbs-shutdown-now-carries-its-reason ()
  "An immediate shutdown also names a reason: this is how Emacs stops one.
Emacs never KILLS a daemon that answers; it asks it to drain and exit."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-shutdown-schedule
       (list :arm :now :reason (list :arm :operator :note "emacs")))
      (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "UpdateShutdownSchedule")))
        (should (equal (zettel-workspace-itest--body-field body 'now 'reason 'operator 'note)
                       "emacs"))))))

(ert-deftest zettel-workspace-itest-verbs-merge-queue-pause-sends-the-pause-arm ()
  "Pausing the merge queue sends the `pause' arm.
Operator control; the visible state rides the merge bubble's queue tab."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-merge-queue (list :arm :pause))
      (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "UpdateMergeQueue")))
        (should (assq 'pause body))
        ;; endpoint_update_merge_queue.proto, UpdateMergeQueuePause: "WHICH
        ;; repository's queue.  UNSET = every repository that has a queue
        ;; (the daemon-wide switch)."  The absence IS the daemon-wide
        ;; meaning, so an encoder that started emitting an empty
        ;; `repository' object would change what the request ASKS FOR.
        (should-not (assq 'repository
                          (zettel-workspace-itest--body-field body 'pause)))))))

(ert-deftest zettel-workspace-itest-verbs-merge-queue-evict-carries-the-ref ()
  "Evicting from the merge queue names the workspace by ref."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; Act.
      (zettel-workspace-verb-merge-queue (list :arm :evict :workspace ref))
      (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
      ;; Assert.
      (should (equal (zettel-workspace-itest--body-field
                      (zettel-workspace-itest-verbs--body daemon "UpdateMergeQueue")
                      'evict 'workspace 'id)
                     (plist-get ref :id))))))

(ert-deftest zettel-workspace-itest-verbs-daemon-health-prints-the-faults ()
  "An UNHEALTHY daemon verdict is an ANSWER, and its faults are rendered.
Never a transport error: a success arm carrying typed fault lists with
dynamic detail strings."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    ;; THE KIND IS A TYPED ARM: `detail' supplements it, so a fault without
    ;; one is a contract breach the codec refuses before rendering.
    (let* ((fault '((logSinkPoisoned . ()) (detail . "merge worker wedged")))
           (response `((success . ((unhealthy . ((faults . [,fault]))))))))
      (zettel-workspace-itest--script daemon "DaemonHealth" response))
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (when (get-buffer "*zettel-workspace-health*") (kill-buffer "*zettel-workspace-health*"))
      ;; Act.
      (zettel-workspace-daemon-health)
      (zettel-workspace-itest--await-call daemon "DaemonHealth")
      ;; Assert.
      (zettel-workspace-itest-verbs--await-health "merge worker wedged")
      (with-current-buffer "*zettel-workspace-health*"
        (should (string-match-p "merge worker wedged" (buffer-string)))))))

(ert-deftest zettel-workspace-itest-verbs-session-health-echoes-the-ref ()
  "SessionHealth names one workspace and has its own fault vocabulary.
DaemonFault and SessionFault are deliberately SEPARATE vocabularies."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; Act.
      (zettel-workspace-session-health zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "SessionHealth")
      ;; Assert.
      (should (equal (zettel-workspace-itest--body-field
                      (zettel-workspace-itest-verbs--body daemon "SessionHealth")
                      'workspace 'id)
                     (plist-get ref :id))))))

(ert-deftest zettel-workspace-itest-verbs-error-arm-warns-rather-than-signals ()
  "A verb's error ARM is warned about, not raised as a transport failure.
The two are different facts: the daemon answered and refused, versus the
daemon could not be reached."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    ;; THE ARM IS THE REFUSAL, so the scripted error names one; an unset
    ;; cause would be a contract breach rather than a refusal to report.
    (zettel-workspace-itest--script daemon "FinishWorkspace"
                              '((error . ((alreadyQueued . ())))))
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-land zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "FinishWorkspace")
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.verbs.land-refused" "warn")
      (should (zettel-workspace-itest--logged-p daemon "elisp.verbs.land-refused" "warn")))))

(ert-deftest zettel-workspace-itest-verbs-transport-failure-logs-an-error ()
  "A verb whose daemon has gone away logs an ERROR, loudly.
Connection death is detected at the transport, and unary calls fail
loudly — no staleness machinery softens it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (zettel-workspace-itest--stop-daemon daemon t)
      ;; Act.
      (ignore-errors (zettel-workspace-verb-land zettel-workspace-itest-verbs--ws))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-itest--logged-p daemon "elisp.verbs.transport-failure" "error"))
       nil "the transport-failure log line")
      (should (zettel-workspace-itest--logged-p daemon "elisp.verbs.transport-failure" "error")))))

;;;; ---- Finish then kill on a workspace with a live panel ----

(ert-deftest zettel-workspace-itest-verbs-finish-then-kill-both-reach-the-daemon ()
  "Finish and kill run back to back over a live panel, and both are sent."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (let ((panel (generate-new-buffer " *zettel-workspace-itest-verbs-panel*")))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put zettel-workspace-itest-verbs--ws :input-buffer panel)
              ;; Act.
              (zettel-workspace-verb-finish zettel-workspace-itest-verbs--ws :delivered)
              (zettel-workspace-verb-kill zettel-workspace-itest-verbs--ws)
              ;; Assert.
              (zettel-workspace-itest--await-call daemon "FinishWorkspace")
              (zettel-workspace-itest--await-call daemon "KillWorkspace"))
          (zettel-workspace--ws-put zettel-workspace-itest-verbs--ws :input-buffer nil)
          (when (buffer-live-p panel) (kill-buffer panel)))))))

(ert-deftest zettel-workspace-itest-verbs-finish-then-kill-leaves-the-tab-torn-down-and-emacs-answering ()
  "After finish then kill over a live panel the tab is gone and the editor still
answers.
The recursion this pins -- a teardown re-entering a sentinel that kills
the buffer that ran it -- shows only as a command loop that stops, so the
test finishing, and a fresh round trip being served, is the assertion."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (let ((panel (generate-new-buffer " *zettel-workspace-itest-verbs-panel*")))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put zettel-workspace-itest-verbs--ws :input-buffer panel)
              ;; Act.
              (zettel-workspace-verb-finish zettel-workspace-itest-verbs--ws :delivered)
              (zettel-workspace-verb-kill zettel-workspace-itest-verbs--ws)
              (zettel-workspace-itest--await-call daemon "KillWorkspace")
              (zettel-workspace-itest--wait-until
               (lambda () (not (zettel-workspace--ws-live-p zettel-workspace-itest-verbs--ws)))
               nil "the tab to go away after finish then kill")
              ;; Assert: the wait above was served by the live command loop.
              (should-not (zettel-workspace--ws-live-p zettel-workspace-itest-verbs--ws)))
          (zettel-workspace--ws-put zettel-workspace-itest-verbs--ws :input-buffer nil)
          (when (buffer-live-p panel) (kill-buffer panel)))))))

;;;; ---- Kill success: the workspace stays open ----

(ert-deftest zettel-workspace-itest-verbs-kill-success-keeps-the-tab ()
  "A Kill success leaves the tab standing: a kill ends the SESSION only.
The workspace stays open and its next prompt resumes the session, so
tearing its tab down would strand the user off a workspace that is still
theirs."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-kill zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "KillWorkspace")
      ;; Assert: the success is recorded, and it is ordered after any
      ;; teardown the answer would have run, so the tab is still standing.
      (zettel-workspace-itest--await-log daemon "elisp.verbs.kill-done" "info")
      (should (zettel-workspace--ws-live-p zettel-workspace-itest-verbs--ws)))))

;;;; ---- Success messages (audit finding 70) ----

(ert-deftest zettel-workspace-itest-verbs-restart-success-is-recorded ()
  "A Restart success is recorded in the log as the restart having happened.
The daemon answers a restart once it HAPPENED (owner ruling, 2026-10-08), so
the success is the outcome itself and the log's `elisp.verbs.restart-done'
says so; it replaces the earlier \"Restart success -> `message'\" pin, which
announced a restart still under way."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (let (messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (apply #'format fmt args) messages)
                     nil)))
          ;; Act.
          (zettel-workspace-verb-restart zettel-workspace-itest-verbs--ws)
          (zettel-workspace-itest--await-call daemon "RestartWorkspace")
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda () (cl-some (lambda (m) (string-match-p "elisp\\.verbs\\.restart-done" m)) messages))
           nil "the restart's done record")
          (should (cl-some (lambda (m) (string-match-p "elisp\\.verbs\\.restart-done" m)) messages)))))))

(ert-deftest zettel-workspace-itest-verbs-land-success-messages-deploy-enqueued ()
  "A landing\='s success reports itself as exactly \"deploy enqueued\".
Emacs holds no deploy state, so this message is the whole of what the
user learns from the ack."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (let (messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (apply #'format fmt args) messages)
                     nil)))
          ;; Act.
          (zettel-workspace-verb-land zettel-workspace-itest-verbs--ws)
          (zettel-workspace-itest--await-call daemon "FinishWorkspace")
          ;; Assert: "Finish success -> `message \"deploy enqueued\"'".
          ;; WAIT FOR THE MESSAGE THIS TEST IS ABOUT, not for "some message":
          ;; the `elisp.verbs.send' info record `--send' writes on issuing the
          ;; call is already in this list before the daemon has even
          ;; answered (every rung below `zettel-workspace--error' emits through
          ;; `message', quietly, via `zettel-workspace--emit-message'), so waiting
          ;; on a non-empty list is satisfied by the send log and races the
          ;; success ack that produces "deploy enqueued" itself.
          (zettel-workspace-itest--wait-until
           (lambda () (member "deploy enqueued" messages))
           nil "the deploy success message")
          (should (member "deploy enqueued" messages)))))))

;;;; ---- Finish `blocked': asked once, then forced ----

(ert-deftest zettel-workspace-itest-verbs-finish-blocked-and-confirmed-forces-once ()
  "A yes to closing over unfinished work resends the finish with `force'.
A forced finish the daemon still answers `blocked' messages the footer
pointer and asks no second time."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "FinishWorkspace" '((error . ((blocked . ())))))
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (let (messages prompts)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (apply #'format fmt args) messages)
                     nil))
                  ((symbol-function 'y-or-n-p)
                   (lambda (prompt) (push prompt prompts) t)))
          ;; Act.
          (zettel-workspace-verb-finish zettel-workspace-itest-verbs--ws :delivered)
          ;; WAIT FOR THE MESSAGE THIS TEST IS ABOUT, not for "some message":
          ;; every ladder rung below `zettel-workspace--error' emits through
          ;; `message' (quietly, via `zettel-workspace--emit-message'), so the
          ;; `elisp.verbs.send' info record the finish itself writes is already
          ;; in this list before the daemon has even been asked.
          (zettel-workspace-itest--wait-until
           (lambda () (member "finish blocked -- see the workspace footer" messages))
           nil "the finish-blocked message"))
        ;; Assert.
        (should (equal prompts
                       (list (format "Workspace %s has unfinished work (see the workspace footer). Close anyway? "
                                     zettel-workspace-itest-verbs--ws))))
        (let ((raws (zettel-workspace-itest--call-raw-bodies daemon "FinishWorkspace")))
          (should (= 2 (length raws)))
          (should (string-match-p (regexp-quote "\"delivered\":{}") (nth 0 raws)))
          (should (string-match-p (regexp-quote "\"delivered\":{\"force\":true}")
                                  (nth 1 raws))))
        (should (zettel-workspace--ws-live-p zettel-workspace-itest-verbs--ws))))))

;;;; ---- Raw-wire explicit-false assertions (audit findings 72, 73) ----

(ert-deftest zettel-workspace-itest-verbs-land-sends-the-users-ask-on-the-raw-wire ()
  "Emacs's landing reaches the daemon as the user's ask at the back of the queue."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-land zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "FinishWorkspace")
      ;; Assert.
      (let ((raw (car (zettel-workspace-itest--call-raw-bodies daemon "FinishWorkspace"))))
        (should (string-match-p
                 (regexp-quote "\"requester\":{\"user\":{}},\"land\":{\"placement\":{\"back\":{}}}")
                 raw))))))

(ert-deftest zettel-workspace-itest-verbs-finish-sends-a-finish-that-does-not-stand-on-the-raw-wire ()
  "Emacs's finish reaches the daemon as the user's ask, its outcome arm empty:
`stand' false is omitted, so the finish never stands."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-finish zettel-workspace-itest-verbs--ws :abandoned)
      (zettel-workspace-itest--await-call daemon "FinishWorkspace")
      ;; Assert.
      (let ((raw (car (zettel-workspace-itest--call-raw-bodies daemon "FinishWorkspace"))))
        (should (string-match-p
                 (regexp-quote "\"requester\":{\"user\":{}},\"abandoned\":{}")
                 raw))))))

;;;; ---- CreateWorkspaceRequest fields (audit finding 75) ----

(ert-deftest zettel-workspace-itest-verbs-create-sends-the-model ()
  "The session model at creation rides `model' on the wire.
Pins \"CreateWorkspaceRequest model\" (elisp-fanout.md §5): a picked
model that never reaches the wire would start every workspace on the
daemon's default regardless of what the user chose."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo
                              :standard
                              :model "opus")
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")))
        (should (equal (zettel-workspace-itest--body-field body 'model) "opus"))))))

(ert-deftest zettel-workspace-itest-verbs-create-allow-ungated-is-presence-only ()
  "Ungated consent rides `allowUngated' as a present, empty message.
Pins \"CreateWorkspaceRequest ... allow_ungated\" (elisp-fanout.md §5):
presence itself is the consent, never a boolean to get backwards."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo
                              :standard
                              :allow-ungated t)
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert: present, and empty (`{}').
      (let ((body (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")))
        (should (assq 'allowUngated body))))))

(ert-deftest zettel-workspace-itest-verbs-create-standard-sends-the-name ()
  "The standard form's user-supplied name rides `standard.name'.
Pins \"CreateWorkspaceRequest ... standard.name\" (elisp-fanout.md §5):
an absent name means the daemon mints one, so a supplied name must reach
the wire to override that."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo
                              :standard :name "my-ws")
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")))
        (should (equal (zettel-workspace-itest--body-field body 'standard 'name) "my-ws"))))))

;;;; ---- CreateWorkspaceStandard: unset prompt is absence (audit finding 76) ----

(ert-deftest zettel-workspace-itest-verbs-create-standard-with-no-prompt-omits-initial-prompt ()
  "An unset standard-form prompt leaves `initialPrompt' ABSENT, not an empty
UserSaid.
Pins \"UNSET = an empty workspace; presence, never an empty UserSaid\"
(endpoint_create_workspace.proto, CreateWorkspaceStandard.initial_prompt):
an empty-but-present UserSaid would misrepresent a workspace with
nothing to say as one that said nothing."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo
                              :standard)
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")))
        (should-not (assq 'initialPrompt (zettel-workspace-itest--body-field body 'standard)))))))

;;;; ---- DrainReasonOperator note required non-blank (audit finding 77) ----

(ert-deftest zettel-workspace-itest-verbs-shutdown-schedule-blank-operator-note-refuses-before-send ()
  "A blank operator note is refused before send, with ZERO daemon calls.
Pins \"The note is REQUIRED non-blank -- a blank note is refused at the
request\" (drain_reason.proto, DrainReasonOperator): a blank note would
leave every client's standing drain banner naming no reason at all."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act / Assert.
      (should-error
       (zettel-workspace-verb-shutdown-schedule
        (list :arm :schedule :at-ms 1735689600000
              :reason (list :arm :operator :note "")))
       :type 'zettel-workspace-wire-error)
      (should (null (zettel-workspace-itest--calls daemon "UpdateShutdownSchedule"))))))

;;;; ---- UpdateShutdownSchedule.schedule.at_ms (audit finding 78) ----

(ert-deftest zettel-workspace-itest-verbs-shutdown-schedule-sends-the-at-ms ()
  "A scheduled shutdown carries its deadline instant on `schedule.atMs'.
Pins \"UpdateShutdownScheduleSchedule ... at_ms\"
(endpoint_update_shutdown_schedule.proto): a schedule without its own
deadline would leave every client's standing banner counting down to
nothing."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-verb-shutdown-schedule
       (list :arm :schedule :at-ms 1735689600000
             :reason (list :arm :deploy)))
      (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "UpdateShutdownSchedule")))
        (should (equal (format "%s" (zettel-workspace-itest--body-field body 'schedule 'atMs))
                       "1735689600000"))))))

;;;; ---- UpdateMergeQueue `resume' arm (audit finding 79) ----

(ert-deftest zettel-workspace-itest-verbs-merge-queue-resume-sends-the-resume-arm ()
  "Resuming the merge queue sends the `resume' arm.
Pins \"UpdateMergeQueue resume\" arm (endpoint_update_merge_queue.proto):
pause and evict are pinned elsewhere, so resume must land on the wire
too or the resume command would silently do nothing."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-verb-merge-queue (list :arm :resume))
      (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "UpdateMergeQueue")))
        (should (assq 'resume body))
        ;; endpoint_update_merge_queue.proto, UpdateMergeQueueResume: "UNSET
        ;; = every repository that has a queue (the daemon-wide switch)."
        (should-not (assq 'repository
                          (zettel-workspace-itest--body-field body 'resume)))))))

(ert-deftest zettel-workspace-itest-verbs-merge-queue-pause-scoped-names-the-repository ()
  "A pause that means ONE repository names it, rather than pausing everything.
Pins UpdateMergeQueuePause's `repository' (endpoint_update_merge_queue.proto,
added by landing 5): \"The queue is per repository, so a caller that means
one names it.\"  Without this the scoped pause silently becomes the
daemon-wide switch, which stops every other repository's queue too — the
kind of blast-radius defect no unscoped assertion can catch."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-verb-merge-queue
       (list :arm :pause :repository zettel-workspace-itest-verbs--repo))
      (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "UpdateMergeQueue")))
        ;; The RepositoryRef's own two fields, both of which ride: `id' is
        ;; "the sole supported repository identifier", `dir' is "NOT an
        ;; identifier" but travels with it (workspace.proto).
        (should (equal (zettel-workspace-itest--body-field body 'pause 'repository 'id)
                       "repo-itest"))
        (should (equal (zettel-workspace-itest--body-field body 'pause 'repository 'dir)
                       (zettel-workspace-itest--fixture-dir "verbs-repo")))))))

(ert-deftest zettel-workspace-itest-verbs-merge-queue-unknown-repository-is-reported ()
  "A scoped pause the daemon's registry cannot resolve is REFUSED by arm.
`UpdateMergeQueueUnknownRepository' is empty on purpose -- \"the echoed ref
is the only identity involved\" -- so the repository the operator is told
about is the one this pause sent, and it rides the log context."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "UpdateMergeQueue"
                              '((error . ((unknownRepository . ())))))
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      (let (messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (if args (apply #'format fmt args) fmt) messages)
                     nil)))
          ;; Act.
          (zettel-workspace-verb-merge-queue
           (list :arm :pause :repository zettel-workspace-itest-verbs--repo))
          (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
          (zettel-workspace-itest--await-log
           daemon "elisp.verbs.merge-queue-unknown-repository" "warn")
          ;; Assert.
          (should (zettel-workspace-itest--logged-p
                   daemon "elisp.verbs.merge-queue-unknown-repository" "warn"))
          (zettel-workspace-itest--wait-until
           (lambda ()
             (seq-some (lambda (m) (string-match-p "does not hold repository" m)) messages))
           nil "the unknown-repository message")
          (should (seq-some (lambda (m) (string-match-p "repo-itest" m)) messages)))))))

(ert-deftest zettel-workspace-itest-verbs-merge-queue-resume-scoped-names-the-repository ()
  "A resume that means ONE repository names it, rather than resuming everything.
Pins UpdateMergeQueueResume's `repository' (endpoint_update_merge_queue.proto,
added by landing 5): \"The queue is per repository, so a caller that means
one names it.\"  Resume carries the field independently of pause, so a
one-sided encoder would resume every repository after a scoped pause."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-verb-merge-queue
       (list :arm :resume :repository zettel-workspace-itest-verbs--repo))
      (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "UpdateMergeQueue")))
        (should (equal (zettel-workspace-itest--body-field body 'resume 'repository 'id)
                       "repo-itest"))
        (should (equal (zettel-workspace-itest--body-field body 'resume 'repository 'dir)
                       (zettel-workspace-itest--fixture-dir "verbs-repo")))))))

;;;; ---- Health rendering (audit finding 80) ----

(ert-deftest zettel-workspace-itest-verbs-daemon-health-healthy-renders-a-healthy-verdict ()
  "A HEALTHY daemon verdict renders as HEALTHY in the health buffer.
Pins \"zettel-workspace-daemon-health ... (render into *zettel-workspace-health*:
verdict, ...)\" (elisp-fanout.md §9): only the UNHEALTHY branch is
pinned elsewhere, leaving the healthy branch untested without this."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "DaemonHealth" '((success . ((healthy . ())))))
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      (when (get-buffer "*zettel-workspace-health*") (kill-buffer "*zettel-workspace-health*"))
      ;; Act.
      (zettel-workspace-daemon-health)
      (zettel-workspace-itest--await-call daemon "DaemonHealth")
      ;; Assert.
      (zettel-workspace-itest-verbs--await-health "daemon: HEALTHY")
      (with-current-buffer "*zettel-workspace-health*"
        (should (string-match-p "daemon: HEALTHY" (buffer-string)))))))

(ert-deftest zettel-workspace-itest-verbs-session-health-unhealthy-prints-faults-and-standing-host-faults ()
  "SessionHealth renders its own pulled faults AND the host stream's standing
faults.
Pins \"zettel-workspace-session-health ... (render into
*zettel-workspace-health*:
verdict, each fault's detail, plus the host stream's standing faults for
the workspace)\" (elisp-fanout.md §9)."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script
     daemon "SessionHealth"
     ;; THE ARM IS THE FAULT CLASS: a SessionFault with no `kind' is a
     ;; contract breach the codec refuses while decoding, so the scripted
     ;; fault names one (`zettel-workspace-wire-decode-session-fault-kind').
     '((success . ((unhealthy . ((faults . [((detail . "pulled fault")
                                             (linkSevered . ()))])))))))
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (zettel-workspace-itest--push
       daemon "host"
       `((host . ,(zettel-workspace-itest-verbs--host-live-with-faults "standing fault")))
       (plist-get ref :id))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-host-faults zettel-workspace-itest-verbs--ws))
       nil "the standing host fault to reach host state")
      (when (get-buffer "*zettel-workspace-health*") (kill-buffer "*zettel-workspace-health*"))
      ;; Act.
      (zettel-workspace-session-health zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "SessionHealth")
      ;; Assert.
      (zettel-workspace-itest-verbs--await-health "pulled fault")
      (zettel-workspace-itest-verbs--await-health "standing fault")
      (with-current-buffer "*zettel-workspace-health*"
        (should (string-match-p "pulled fault" (buffer-string)))
        (should (string-match-p "standing fault" (buffer-string)))))))

;;;; ---- Ref resolution: unregistered workspace refuses before send (audit finding 81) ----

(ert-deftest zettel-workspace-itest-verbs-unregistered-workspace-refuses-before-send ()
  "A verb on an unregistered workspace name signals `user-error', sending nothing.
Pins \"Each resolves REF via `zettel-workspace-host-ref' (nil ->
`user-error')\" (elisp-fanout.md §9): a workspace with no daemon
identity cannot be addressed at all, and the failure must happen before
any bytes leave Emacs."
  ;; Arrange / Act / Assert.
  (zettel-workspace-itest--with-fake-daemon daemon
    (should-error (zettel-workspace-verb-finish "itest-verbs-never-registered" :delivered) :type 'user-error)
    (should (null (zettel-workspace-itest--calls daemon "FinishWorkspace")))))

;;;; ---- CONN resolution across a handover (audit finding 82) ----

;;;; ---- zettel-workspace-frontend-daemon-stop wire shape (audit finding 83) ----

(ert-deftest zettel-workspace-itest-verbs-frontend-daemon-stop-sends-update-shutdown-schedule-now-operator-emacs ()
  "`zettel-workspace-frontend-daemon-stop' sends UpdateShutdownSchedule{now,
operator
\"emacs\"}.
Pins \"`zettel-workspace-frontend-daemon-stop' = UpdateShutdownSchedule{now,
operator \"emacs\"}\" (elisp-fanout.md §11): Emacs never kills a daemon
that answers, so this is the only shutdown Emacs itself ever sends."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-frontend-daemon-stop)
      (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
      ;; Assert.
      (let ((body (zettel-workspace-itest-verbs--body daemon "UpdateShutdownSchedule")))
        (should (assq 'now body))
        (should (equal (zettel-workspace-itest--body-field body 'now 'reason 'operator 'note)
                       "emacs"))))))

;;;; ---- Success-ack log lines, named per verbs.el's vocabulary (finding 91, partial) ----

(ert-deftest zettel-workspace-itest-verbs-finish-success-logs-its-ack ()
  "A finish's success logs `elisp.verbs.ack' naming op=finish.
verbs.el's vocabulary names a delivered or abandoned finish the end of a
workspace; its success ack must be findable in the production log by that op."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-finish zettel-workspace-itest-verbs--ws :delivered)
      (zettel-workspace-itest--await-call daemon "FinishWorkspace")
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-itest-verbs--ack-logged-p daemon "finish"))
       nil "the finish success ack log line")
      (should (zettel-workspace-itest-verbs--ack-logged-p daemon "finish")))))

(ert-deftest zettel-workspace-itest-verbs-kill-success-logs-its-ack ()
  "A Kill success logs `elisp.verbs.ack' naming op=kill.
verbs.el's vocabulary names KillWorkspace \"forced session death\"; its
success ack must be findable in the production log by that op."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-kill zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "KillWorkspace")
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-itest-verbs--ack-logged-p daemon "kill"))
       nil "the kill success ack log line")
      (should (zettel-workspace-itest-verbs--ack-logged-p daemon "kill")))))

(ert-deftest zettel-workspace-itest-verbs-open-success-logs-its-ack ()
  "An Open success logs `elisp.verbs.ack' naming op=open.
verbs.el's vocabulary names OpenWorkspace \"reopens a finished row\"; its
success ack must be findable in the production log by that op."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (zettel-workspace-itest-verbs--with-primary daemon conn
        (ignore conn)
        ;; Act.
        (zettel-workspace-verb-open ref)
        (zettel-workspace-itest--await-call daemon "OpenWorkspace")
        ;; Assert.
        (zettel-workspace-itest--wait-until
         (lambda () (zettel-workspace-itest-verbs--ack-logged-p daemon "open"))
         nil "the open success ack log line")
        (should (zettel-workspace-itest-verbs--ack-logged-p daemon "open"))))))

(ert-deftest zettel-workspace-itest-verbs-land-success-logs-its-ack ()
  "A landing\='s success logs `elisp.verbs.ack' naming op=land.
verbs.el's vocabulary names a landing's success as \"ENQUEUED\"; its
success ack must be findable in the production log by that op."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-land zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "FinishWorkspace")
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-itest-verbs--ack-logged-p daemon "land"))
       nil "the land success ack log line")
      (should (zettel-workspace-itest-verbs--ack-logged-p daemon "land")))))

(ert-deftest zettel-workspace-itest-verbs-restart-success-logs-its-ack ()
  "A Restart success logs `elisp.verbs.ack' naming op=restart.
verbs.el's vocabulary names RestartWorkspace as owning everything the
restart entails; its success ack must be findable in the production log
by that op."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-restart zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-call daemon "RestartWorkspace")
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-itest-verbs--ack-logged-p daemon "restart"))
       nil "the restart success ack log line")
      (should (zettel-workspace-itest-verbs--ack-logged-p daemon "restart")))))

(ert-deftest zettel-workspace-itest-verbs-create-success-logs-its-ack ()
  "A Create success logs `elisp.verbs.ack' naming op=create.
verbs.el's vocabulary names CreateWorkspace as the daemon naming and
creating everything; its success ack must be findable in the production
log by that op."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-verb-create zettel-workspace-itest-verbs--repo
                              :standard)
      (zettel-workspace-itest--await-call daemon "CreateWorkspace")
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-itest-verbs--ack-logged-p daemon "create"))
       nil "the create success ack log line")
      (should (zettel-workspace-itest-verbs--ack-logged-p daemon "create")))))

;;;; ---- Audit-2 additions (R-SUITE-2) ----
;;
;; Findings 24-31 of docs/overhaul/reports/elisp-suite-audit-2.md.  Kept in
;; their own section so they merge cleanly beside concurrent edits above.

(declare-function zettel-workspace-link-connect "daemon-link")
(declare-function zettel-workspace-link-teardown "daemon-link")
(declare-function zettel-workspace-restart-workspace "verbs")
(declare-function zettel-workspace--ws-current-name "workspace")
(defvar zettel-workspace-link-up-functions)
(defvar zettel-workspace-link-down-functions)
(defvar zettel-workspace-link-handover-functions)
(defvar zettel-workspace-link-drain-functions)
(defvar zettel-workspace-link-no-daemon-functions)
(defvar zettel-workspace-link-drain)
(defvar zettel-workspace-link-drain-segment)

(defun zettel-workspace-itest-verbs--announce (daemon address)
  "Push `shutdown_announced' on DAEMON's daemon stream naming ADDRESS.
The handover arms on a verb ack are relayed into host.el's ONE adopt
walk, and that walk adopts only onto a successor daemon-link has
ACCEPTED, so the scenario has to stand a real dual attach."
  (zettel-workspace-itest--push
   daemon "daemon"
   `((shutdownAnnounced
      . ((address . ,address)
         (cause . ((selfMergeRollout . ())))
         (expectedOutageMs . "1500")
         (mintedAtMs . ,(format "%d" (truncate (* 1000 (float-time))))))))))

(defmacro zettel-workspace-itest-verbs--with-link (daemon &rest body)
  "Stand a real link on DAEMON around BODY, with every link hook scratched."
  (declare (indent 1) (debug (form body)))
  `(let ((zettel-workspace-link-up-functions nil)
         (zettel-workspace-link-down-functions nil)
         (zettel-workspace-link-handover-functions nil)
         (zettel-workspace-link-drain-functions nil)
         (zettel-workspace-link-no-daemon-functions nil)
         (zettel-workspace-link-drain nil)
         (zettel-workspace-link-drain-segment nil))
     (unwind-protect
         (progn
           (zettel-workspace-link-connect)
           (zettel-workspace-itest--await-subscriber ,daemon "daemon")
           ,@body)
       (zettel-workspace-link-teardown))))

(defun zettel-workspace-itest-verbs--log-arguments (daemon operation level)
  "Return every logged value string for OPERATION at LEVEL on DAEMON.
`zettel-workspace--log-record' records each named value under its own name in
the record's `context', which is where fanout §0 puts dynamic values."
  (zettel-workspace-itest--logged-context-strings daemon operation level))

(ert-deftest zettel-workspace-itest-verbs-verb-lands-on-the-primary-after-a-transfer ()
  "After a workspace transfers, its verb lands on the primary link.
Every daemon serves one shared address (docs/investigations/
2026-11-18-stable-sockets-design.md): `transferred' re-adopts the
workspace on the primary link, whose daemon forwards each call to the
daemon serving the workspace, so no verb ever dials a successor's own
address."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-verbs--with-link primary
     (zettel-workspace-itest-verbs--with-workspace primary ref
      ;; Act: the transfer re-adopts the workspace on the primary.
      (zettel-workspace-itest--push primary "host" '((transferred . ()))
                              (plist-get ref :id))
      (zettel-workspace-itest--await-call primary "AdoptHostWorkspace")
      (zettel-workspace-verb-finish zettel-workspace-itest-verbs--ws :delivered)
      ;; Assert.
      (zettel-workspace-itest--await-call primary "FinishWorkspace")))))

;; audit-2 #24
(ert-deftest zettel-workspace-itest-verbs-land-transferring-away-routes-to-the-handover ()
  "`transferring_away' on a verb ack is HANDOVER NEWS, not a refusal to report.
verbs.el `zettel-workspace-verbs--handover-arms' + fanout §7 HANDOVER REDIAL.
Reporting it would be telling the user something went wrong during the
one rollout that is supposed to be invisible — so it is INFO, nothing is
drawn, and the workspace is adopted on the primary link instead."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-verbs--with-link primary
      (zettel-workspace-itest-verbs--with-workspace primary ref
        (zettel-workspace-itest--with-second-daemon primary successor
          (let ((messages nil))
            (zettel-workspace-itest--script
             primary "FinishWorkspace"
             `((error . ((transferringAway
                          . ((address . ,(zettel-workspace-itest-daemon-address successor))))))))
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
              ;; Act.
              (zettel-workspace-verb-land zettel-workspace-itest-verbs--ws)
              (zettel-workspace-itest--await-call primary "FinishWorkspace"))
            ;; Assert.
            (zettel-workspace-itest--await-log
             primary "elisp.verbs.land-handover-refusal" "info")
            (should (null (zettel-workspace-itest--log-entries
                           primary "elisp.verbs.land-refused" "warn")))
            (should-not (seq-some (lambda (m) (string-match-p "land refused" m)) messages))
            ;; The adopt goes out on the primary link: its daemon
            ;; forwards it to the successor over the shared address.
            (zettel-workspace-itest--await-call primary "AdoptHostWorkspace")
            (should (equal (zettel-workspace-itest--body-field
                            (car (zettel-workspace-itest--call-bodies
                                  primary "AdoptHostWorkspace"))
                            'workspace 'id)
                           (plist-get ref :id)))))))))

;; audit-2 #24
(ert-deftest zettel-workspace-itest-verbs-land-not-yet-adopted-routes-to-the-handover ()
  "`not_yet_adopted' on a verb ack is the OTHER silent handover arm.
fanout §7: the successor has not finished adopting the workspace yet, so
the adopt is retried once its `WatchDaemon' is accepted.  Nothing is
drawn here either."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-verbs--with-link primary
      (zettel-workspace-itest-verbs--with-workspace primary ref
        (zettel-workspace-itest--with-second-daemon primary successor
          (let ((messages nil))
            (zettel-workspace-itest--script primary "FinishWorkspace"
                                      '((error . ((notYetAdopted . ())))))
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
              ;; Act: the refusal arrives before any successor stands.
              (zettel-workspace-verb-land zettel-workspace-itest-verbs--ws)
              (zettel-workspace-itest--await-call primary "FinishWorkspace")
              (zettel-workspace-itest--await-log
               primary "elisp.verbs.land-handover-refusal" "info")
              ;; The successor is announced and accepted only now.
              (zettel-workspace-itest-verbs--announce
               primary (zettel-workspace-itest-daemon-address successor)))
            ;; Assert.
            (should (null (zettel-workspace-itest--log-entries
                           primary "elisp.verbs.land-refused" "warn")))
            (should-not (seq-some (lambda (m) (string-match-p "land refused" m)) messages))
            ;; The adopt goes out on the primary link: its daemon
            ;; forwards it to the successor over the shared address.
            (zettel-workspace-itest--await-call primary "AdoptHostWorkspace")
            (should (equal (zettel-workspace-itest--body-field
                            (car (zettel-workspace-itest--call-bodies
                                  primary "AdoptHostWorkspace"))
                            'workspace 'id)
                           (plist-get ref :id)))))))))

;; audit-2 #25
(ert-deftest zettel-workspace-itest-verbs-refusal-context-names-the-arm-keyword ()
  "A generic refusal's log CONTEXT carries the arm keyword itself.
fanout §0: \"Dynamic values go in the context\"; verbs.el logs `arm=%S
fields=%S'.  Asserting only the operation slug would pass with the arm
never recorded, which is exactly the fact a refusal reader needs."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "FinishWorkspace"
                              '((error . ((alreadyQueued . ())))))
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      ;; Act.
      (zettel-workspace-verb-land zettel-workspace-itest-verbs--ws)
      (zettel-workspace-itest--await-log daemon "elisp.verbs.land-refused" "warn")
      ;; Assert.
      (should (seq-some
               (lambda (s) (string-match-p ":already-queued" s))
               (zettel-workspace-itest-verbs--log-arguments
                daemon "elisp.verbs.land-refused" "warn"))))))

;; audit-2 #25
(ert-deftest zettel-workspace-itest-verbs-refusal-fields-reach-the-context-and-the-message ()
  "A PAYLOAD-BEARING refusal arm's own fields reach both surfaces.
`FinishWorkspaceWorkspaceRefMismatch{registry_dir}' is useless without the
dir: verbs.el renders \"finish refused: workspace-ref-mismatch <fields>\"
and logs the same fields in the context, so both are asserted."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script
     daemon "FinishWorkspace"
     '((error . ((workspaceRefMismatch . ((registryDir . "/x")))))))
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (let ((messages nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
          ;; Act.
          (zettel-workspace-verb-finish zettel-workspace-itest-verbs--ws :delivered)
          (zettel-workspace-itest--await-log daemon "elisp.verbs.finish-refused" "warn"))
        ;; Assert.
        (should (seq-some (lambda (s) (string-match-p "/x" s))
                          (zettel-workspace-itest-verbs--log-arguments
                           daemon "elisp.verbs.finish-refused" "warn")))
        (should (seq-some
                 (lambda (m) (string-match-p "finish refused: workspace-ref-mismatch" m))
                 messages))
        (should (seq-some (lambda (m) (string-match-p "/x" m)) messages))))))

;; audit-2 #27
(ert-deftest zettel-workspace-itest-verbs-shutdown-now-without-a-reason-refuses-before-send ()
  "An immediate shutdown with NO reason is refused before send.
`endpoint_update_shutdown_schedule.proto' `UpdateShutdownScheduleNow':
\"Why — REQUIRED\".  Every client draws the standing banner from the
reason, so a `now' without one would leave the fleet announcing nothing."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act / Assert.
      (should-error
       (zettel-workspace-verb-shutdown-schedule (list :arm :now))
       :type 'zettel-workspace-wire-error)
      (should (null (zettel-workspace-itest--calls daemon "UpdateShutdownSchedule"))))))

;; audit-2 #28
(ert-deftest zettel-workspace-itest-verbs-evict-without-a-workspace-refuses-before-send ()
  "An eviction naming NO workspace is refused before send.
`UpdateMergeQueueEvict.workspace' is a non-optional message; §0: \"an
incomplete request errors before send\".  An evict with no target is not a
daemon-wide act — unlike pause, which says so by omitting `repository'."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act / Assert.
      (should-error
       (zettel-workspace-verb-merge-queue (list :arm :evict))
       :type 'zettel-workspace-wire-error)
      (should (null (zettel-workspace-itest--calls daemon "UpdateMergeQueue"))))))

;; audit-2 #29
(ert-deftest zettel-workspace-itest-verbs-every-priority-level-arm-rides-the-wire ()
  "All FOUR `WorkspacePriority' level arms encode as their own arm.
`workspace_priority.proto' declares p05, p1, p2 and p3; only p05 and p1
have ever ridden this suite, so an encoder that mapped the two lower
levels onto each other would pass.  THE ARM IS THE PRIORITY LEVEL."
  ;; Arrange.
  (let ((arms '((:p05 . p05) (:p1 . p1) (:p2 . p2) (:p3 . p3))))
    (zettel-workspace-itest--with-fake-daemon daemon
      (zettel-workspace-itest-verbs--with-workspace daemon ref
        (ignore ref)
        (let ((sent 0))
          (dolist (case arms)
            ;; Act.
            (zettel-workspace-verb-set-priority zettel-workspace-itest-verbs--ws (car case))
            (setq sent (1+ sent))
            (zettel-workspace-itest--await-call daemon "SetWorkspacePriority" sent)
            ;; Assert.
            (let ((body (nth (1- sent) (zettel-workspace-itest--call-bodies
                                        daemon "SetWorkspacePriority"))))
              (should (assq (cdr case)
                            (zettel-workspace-itest--body-field body 'priority))))))))))

;; audit-2 #30
(ert-deftest zettel-workspace-itest-verbs-interactive-restart-ignores-a-prefix ()
  "`SPC o C-c' with a PREFIX ARGUMENT is the same immediate restart on the raw
wire.
There is no force mode: the prefix argument changes nothing, and the request
body carries no `force' field."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (cl-letf (((symbol-function 'zettel-workspace-roster-selection)
                 (lambda () (list :arm :settled :ws zettel-workspace-itest-verbs--ws)))
                ((symbol-function 'zettel-workspace--ws-current-name)
                 (lambda () zettel-workspace-itest-verbs--ws)))
        ;; Act.
        (let ((current-prefix-arg '(4)))
          (call-interactively #'zettel-workspace-restart-workspace))
        (zettel-workspace-itest--await-call daemon "RestartWorkspace")
        ;; Assert.
        (should-not (string-match-p
                     "\"force\""
                     (car (zettel-workspace-itest--call-raw-bodies daemon "RestartWorkspace"))))))))

;; audit-2 #31
(ert-deftest zettel-workspace-itest-verbs-session-health-error-arm-renders-no-verdict ()
  "A SessionHealth `error' arm is the question NOT BEING ANSWERED.
`endpoint_session_health.proto': \"error = the question could not be
ANSWERED (unknown workspace)\".  It is not an unhealthy verdict, so no
verdict may be rendered — a surface that drew \"healthy\" here would
report a workspace the daemon has never heard of as fine."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "SessionHealth"
                              '((error . ((unknownWorkspace . ())))))
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (when (get-buffer "*zettel-workspace-health*") (kill-buffer "*zettel-workspace-health*"))
      (let ((messages nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
          ;; Act.
          (zettel-workspace-session-health zettel-workspace-itest-verbs--ws)
          (zettel-workspace-itest--await-log daemon "elisp.verbs.session-health-refused" "warn"))
        ;; Assert: the arm is named, and NO verdict was drawn.
        (should (seq-some (lambda (s) (string-match-p ":unknown-workspace" s))
                          (zettel-workspace-itest-verbs--log-arguments
                           daemon "elisp.verbs.session-health-refused" "warn")))
        (should (seq-some
                 (lambda (m) (string-match-p "session-health refused: unknown-workspace" m))
                 messages))
        (should (null (get-buffer "*zettel-workspace-health*")))))))

;;;; ---- Audit-3 additions (R-SUITE-3) ----
;;
;; Findings 52-58 of docs/overhaul/reports/elisp-suite-audit-3.md.  Kept in
;; their own section so they merge cleanly beside concurrent edits above.

(defconst zettel-workspace-itest-verbs--repo-protojson
  `((id . "repo-itest") (dir . ,(zettel-workspace-itest--fixture-dir "verbs-repo")))
  "`zettel-workspace-itest-verbs--repo' as protojson, for building roster pushes.")

(cl-defun zettel-workspace-itest-verbs--roster-row (id dir &key finished name)
  "Return a minimal, valid RosterRow protojson alist for workspace ID/DIR.
Every non-optional field is populated, matching what
`zettel-workspace-roster-apply'
requires to decode at all (an unset `status' oneof or a missing `closed'
message are the invariant breaches audit-2's roster findings pin
elsewhere).  FINISHED renders the row finished (`RosterRowFinished'); NAME
overrides the display name, defaulting to ID."
  `((workspace . ((workspace . ((id . ,id) (dir . ,dir)))))
    (name . ((text . ,(or name id))))
    (ready . ())
    (current . ((current . :false)))
    (when . ((noTurnRunning . ())))
    (detail . ())
    (finished . ((finished . ,(if finished t :false))))
    (availability . ((available . ())))
    (click . ((select . ())))
    (lastUpdated . ((atMs . "1")))
    ;; The daemon shows an open row and never a closed one (wsm.Visibility).
    (visibility . ,(if finished '((notVisible . ())) '((unselectedVisible . ()))))))

(defun zettel-workspace-itest-verbs--roster (rows)
  "Return a WorkspaceRoster protojson alist carrying ROWS in the fixture space.
The one repository space is keyed by `zettel-workspace-itest-verbs--repo',
mirroring `zettel-workspace-itest-verbs--with-workspace''s fixture repo, so a
scoped merge-queue action resolved from it names the SAME repository the
rest of this suite already asserts against."
  `((repository
     . ((spaces
         . ,(vector (zettel-workspace-itest--space-lead
                     zettel-workspace-itest-verbs--repo-protojson "itest-repo" rows)))
         (openCount . ((workspaces . 1)))))
    (open . ((label . ((text . "Open"))) (expanded . ())))
    (backlog . ((header . ((label . ((text . "Backlog"))) (count . ((workspaces . 0)))))
               (rows . ((rows . [])))
               (expanded . ())))
    (recentlyMerged . ((header . ((label . ((text . "merge queue")))))
                        (groups . [])
                        (collapsed . ())))))

(defmacro zettel-workspace-itest-verbs--with-roster (daemon rows &rest body)
  "Subscribe to DAEMON's roster stream, push ROWS, wait for the view, run BODY.
`zettel-workspace-roster-view' and its hook lists are scratch bindings for the
scenario, exactly as `zettel-workspace-itest-roster--with-subscription' binds
them -- the roster is READ THROUGH THE WIRE and decoded by production
code, never hand-built as a decoded plist, so this fixture pins the same
schema the rest of the suite does."
  (declare (indent 2) (debug (form form body)))
  `(let ((zettel-workspace-itest-verbs--roster-conn
          (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address ,daemon)))
         (zettel-workspace-roster-view nil)
         (zettel-workspace-roster-update-functions nil)
         (zettel-workspace-roster-finish-functions nil))
     (unwind-protect
         (progn
           (zettel-workspace-roster-subscribe zettel-workspace-itest-verbs--roster-conn)
           (zettel-workspace-itest--await-subscriber ,daemon "roster")
           (zettel-workspace-itest--push
            ,daemon "roster"
            (list (cons 'streams (zettel-workspace-itest--streams
                                  (zettel-workspace-itest-verbs--roster ,rows)))))
           (zettel-workspace-itest--wait-until (lambda () zettel-workspace-roster-view) nil
                                         "the roster push to reach the view")
           ,@body)
       (zettel-workspace-connect-close zettel-workspace-itest-verbs--roster-conn))))

;;;; ---- #52: scoped merge-queue commands resolve REPOSITORY from the roster

;; audit-3 #52
(ert-deftest zettel-workspace-itest-verbs-merge-queue-pause-resolves-repository-from-the-roster ()
  "A scoped merge-queue pause resolves its repository from the ROSTER.
Pins fanout §9 + endpoint_update_merge_queue.proto \"a caller that means
one names it\": `zettel-workspace-verbs--merge-queue-repository' reads the
roster section holding the current workspace, so `pause.repository.id'
must equal that section's own key."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; The row must carry the fixture's workspace NAME.  `--roster-row'
      ;; defaults the display name to the ref ID, and a roster row whose name
      ;; differs from the tab already holding that id is a RENAME (fanout §8):
      ;; reconcile would rename `itest-verbs-ws' to the opaque id and
      ;; `zettel-workspace-host-rename' would move the host entry with it, after
      ;; which `zettel-workspace-host-ref' for the fixture name answers nil and the
      ;; verb refuses for want of a daemon identity.  Naming the row is what
      ;; makes the roster describe the SAME workspace this fixture registered.
      (zettel-workspace-itest-verbs--with-roster
       daemon (list (zettel-workspace-itest-verbs--roster-row
                     (plist-get ref :id) (plist-get ref :dir)
                     :name zettel-workspace-itest-verbs--ws))
        (cl-letf (((symbol-function 'zettel-workspace-roster-selection)
                   (lambda () (list :arm :settled :ws zettel-workspace-itest-verbs--ws)))
                  ((symbol-function 'zettel-workspace--ws-current-name)
                   (lambda () zettel-workspace-itest-verbs--ws)))
          ;; Act.
          (zettel-workspace-merge-queue-pause)
          (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
          ;; Assert.
          (should (equal (zettel-workspace-itest--body-field
                          (zettel-workspace-itest-verbs--body daemon "UpdateMergeQueue")
                          'pause 'repository 'id)
                         "repo-itest")))))))

;; audit-3 #52
(ert-deftest zettel-workspace-itest-verbs-merge-queue-pause-without-a-roster-repository-refuses-before-send ()
  "Without a roster repository for the workspace, pause refuses before send.
`zettel-workspace-verbs--merge-queue-repository' errors rather than fall back to
the daemon-wide switch: sending that instead would pause every OTHER
repository too on a caller who asked about just this one."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (let ((zettel-workspace-roster-view nil))
        (cl-letf (((symbol-function 'zettel-workspace-roster-selection)
                   (lambda () (list :arm :settled :ws zettel-workspace-itest-verbs--ws)))
                  ((symbol-function 'zettel-workspace--ws-current-name)
                   (lambda () zettel-workspace-itest-verbs--ws)))
          ;; Act / Assert.
          (should-error (zettel-workspace-merge-queue-pause) :type 'user-error)
          (zettel-workspace-itest--await-log daemon "elisp.verbs.no-repository" "warn")
          (should (null (zettel-workspace-itest--calls daemon "UpdateMergeQueue"))))))))

;; audit-3 #52
(ert-deftest zettel-workspace-itest-verbs-merge-queue-pause-daemon-wide-omits-repository-on-the-raw-wire ()
  "A prefix-argument pause omits `repository' from the raw wire entirely.
The daemon-wide switch is the ABSENCE of the field (UpdateMergeQueuePause),
so a prefix argument must never resolve, and never send, a repository."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-merge-queue-pause t)
      (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
      ;; Assert.
      (let ((raw (car (zettel-workspace-itest--call-raw-bodies daemon "UpdateMergeQueue"))))
        (should-not (string-match-p (regexp-quote "\"repository\"") raw))))))

;; audit-3 #52
(ert-deftest zettel-workspace-itest-verbs-merge-queue-resume-resolves-repository-from-the-roster ()
  "A scoped merge-queue resume resolves its repository from the ROSTER.
The other half of pause's roster resolution: a resolver that only worked
for pause would leave resume silently daemon-wide."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; The row must carry the fixture's workspace NAME.  `--roster-row'
      ;; defaults the display name to the ref ID, and a roster row whose name
      ;; differs from the tab already holding that id is a RENAME (fanout §8):
      ;; reconcile would rename `itest-verbs-ws' to the opaque id and
      ;; `zettel-workspace-host-rename' would move the host entry with it, after
      ;; which `zettel-workspace-host-ref' for the fixture name answers nil and the
      ;; verb refuses for want of a daemon identity.  Naming the row is what
      ;; makes the roster describe the SAME workspace this fixture registered.
      (zettel-workspace-itest-verbs--with-roster
       daemon (list (zettel-workspace-itest-verbs--roster-row
                     (plist-get ref :id) (plist-get ref :dir)
                     :name zettel-workspace-itest-verbs--ws))
        (cl-letf (((symbol-function 'zettel-workspace-roster-selection)
                   (lambda () (list :arm :settled :ws zettel-workspace-itest-verbs--ws)))
                  ((symbol-function 'zettel-workspace--ws-current-name)
                   (lambda () zettel-workspace-itest-verbs--ws)))
          ;; Act.
          (zettel-workspace-merge-queue-resume)
          (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
          ;; Assert.
          (should (equal (zettel-workspace-itest--body-field
                          (zettel-workspace-itest-verbs--body daemon "UpdateMergeQueue")
                          'resume 'repository 'id)
                         "repo-itest")))))))

;; audit-3 #52
(ert-deftest zettel-workspace-itest-verbs-merge-queue-resume-without-a-roster-repository-refuses-before-send ()
  "Without a roster repository for the workspace, resume refuses before send.
Mirrors pause's refusal exactly, on the other admin verb."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (let ((zettel-workspace-roster-view nil))
        (cl-letf (((symbol-function 'zettel-workspace-roster-selection)
                   (lambda () (list :arm :settled :ws zettel-workspace-itest-verbs--ws)))
                  ((symbol-function 'zettel-workspace--ws-current-name)
                   (lambda () zettel-workspace-itest-verbs--ws)))
          ;; Act / Assert.
          (should-error (zettel-workspace-merge-queue-resume) :type 'user-error)
          (zettel-workspace-itest--await-log daemon "elisp.verbs.no-repository" "warn")
          (should (null (zettel-workspace-itest--calls daemon "UpdateMergeQueue"))))))))

;; audit-3 #52
(ert-deftest zettel-workspace-itest-verbs-merge-queue-resume-daemon-wide-omits-repository-on-the-raw-wire ()
  "A prefix-argument resume omits `repository' from the raw wire entirely."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      ;; Act.
      (zettel-workspace-merge-queue-resume t)
      (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
      ;; Assert.
      (let ((raw (car (zettel-workspace-itest--call-raw-bodies daemon "UpdateMergeQueue"))))
        (should-not (string-match-p (regexp-quote "\"repository\"") raw))))))

;;;; ---- #53: the interactive create family

;; audit-3 #53(a)
(ert-deftest zettel-workspace-itest-verbs-create-workspace-interactive-is-primary ()
  "`zettel-workspace-create-workspace' states a PEER relationship.
Pins fanout §9 \"the interactive create family\": a
plain create is a TOP-LEVEL workspace, never implicitly parented onto the
workspace the command was invoked from.  No git/gh boundary is reached by
this command -- the daemon owns creation -- so only the two Emacs readers
are stubbed."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; The DYNAMIC creation modes take their repository from the roster
      ;; section the CURRENT workspace's row sits in (owner ruling,
      ;; 2026-09-12), so the row has to be on the roster for one to run at
      ;; all -- and `completing-read' errors here because a dynamic create
      ;; asks for no repository.
      (zettel-workspace-itest-verbs--with-roster
          daemon (list (zettel-workspace-itest-verbs--roster-row
                        (plist-get ref :id) (plist-get ref :dir)
                        :name zettel-workspace-itest-verbs--ws))
        (cl-letf (((symbol-function 'zettel-workspace-roster-selection)
                   (lambda () (list :arm :settled :ws zettel-workspace-itest-verbs--ws)))
                  ((symbol-function 'zettel-workspace--ws-current-name)
                   (lambda () zettel-workspace-itest-verbs--ws))
                  ;; `SPC TAB n' is fixed to doom's repository, found through git;
                  ;; git is never reached in a test, so the roster's one repository space stands in.
                  ((symbol-function 'zettel-workspace-verbs--zettel-repository)
                   (lambda ()
                     (zettel-workspace-verbs--repo-space-ref
                      (zettel-workspace-verbs--repo-space-of-ws zettel-workspace-itest-verbs--ws))))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _)
                     (error "`SPC TAB n' must not ask for a repository")))
                  ((symbol-function 'read-string)
                   (lambda (prompt &optional initial &rest _) (ignore prompt initial) "")))
          ;; Act.
          (zettel-workspace-create-workspace)
          (zettel-workspace-itest--await-call daemon "CreateWorkspace")
          ;; Assert.
          (should (assq 'peer (zettel-workspace-itest--body-field
                                  (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")
                                  'standard 'relationship))))))))

(ert-deftest zettel-workspace-itest-verbs-fork-into-primary-forks-the-context-of-a-primary ()
  "`zettel-workspace-fork-workspace-into-primary' copies the conversation into a
PRIMARY workspace: `contextOrigin.fork.workspace.id' echoes the CURRENT
workspace's ref verbatim, and the relationship is peer."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; The DYNAMIC creation modes take their repository from the roster
      ;; section the CURRENT workspace's row sits in (owner ruling,
      ;; 2026-09-12), so the row has to be on the roster for one to run at
      ;; all -- and `completing-read' errors here because a dynamic create
      ;; asks for no repository.
      (zettel-workspace-itest-verbs--with-roster
          daemon (list (zettel-workspace-itest-verbs--roster-row
                        (plist-get ref :id) (plist-get ref :dir)
                        :name zettel-workspace-itest-verbs--ws))
        (cl-letf (((symbol-function 'zettel-workspace-roster-selection)
                   (lambda () (list :arm :settled :ws zettel-workspace-itest-verbs--ws)))
                  ((symbol-function 'zettel-workspace--ws-current-name)
                   (lambda () zettel-workspace-itest-verbs--ws))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _)
                     (error "a dynamic create must not ask for a repository")))
                  ((symbol-function 'read-string)
                   (lambda (prompt &optional initial &rest _) (ignore prompt initial) "")))
          ;; Act.
          (zettel-workspace-fork-workspace-into-primary)
          (zettel-workspace-itest--await-call daemon "CreateWorkspace")
          ;; Assert.
          (let ((body (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")))
            (should (equal (zettel-workspace-itest--body-field body 'contextOrigin 'fork 'workspace 'id)
                           (plist-get ref :id)))
            (should (assq 'peer (zettel-workspace-itest--body-field body 'standard 'relationship)))))))))

;; audit-3 #53(c)
(ert-deftest zettel-workspace-itest-verbs-fork-workspace-interactive-sends-owner-and-fork ()
  "`zettel-workspace-fork-workspace' names the current workspace as owner AND as
the forked context: a child forked from its owner, which lands itself."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; The DYNAMIC creation modes take their repository from the roster
      ;; section the CURRENT workspace's row sits in (owner ruling,
      ;; 2026-09-12), so the row has to be on the roster for one to run at
      ;; all -- and `completing-read' errors here because a dynamic create
      ;; asks for no repository.
      (zettel-workspace-itest-verbs--with-roster
          daemon (list (zettel-workspace-itest-verbs--roster-row
                        (plist-get ref :id) (plist-get ref :dir)
                        :name zettel-workspace-itest-verbs--ws))
        (cl-letf (((symbol-function 'zettel-workspace-roster-selection)
                   (lambda () (list :arm :settled :ws zettel-workspace-itest-verbs--ws)))
                  ((symbol-function 'zettel-workspace--ws-current-name)
                   (lambda () zettel-workspace-itest-verbs--ws))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _)
                     (error "a dynamic create must not ask for a repository")))
                  ((symbol-function 'read-string)
                   (lambda (prompt &optional initial &rest _)
                     (ignore prompt initial) "forked prompt")))
          ;; Act.
          (zettel-workspace-fork-workspace)
          (zettel-workspace-itest--await-call daemon "CreateWorkspace")
          ;; Assert.
          (let ((body (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")))
            (should (equal (zettel-workspace-itest--body-field body 'standard 'relationship 'child 'parent 'id)
                           (plist-get ref :id)))
            (should (equal (zettel-workspace-itest--body-field body 'contextOrigin 'fork 'workspace 'id)
                           (plist-get ref :id)))))))))

;; audit-3 #53(e)
(ert-deftest zettel-workspace-itest-verbs-create-oneshot-with-a-model-prefix-sends-the-chosen-model ()
  "A model-prefix one-shot offers the daemon's catalog and sends the CHOSEN model.
The picker's candidates are what ListCreationModels serves for the
one-shot's repository; without this a prefix that asked for a model
choice could offer models the login does not know, or silently create
on the daemon's default instead."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      ;; A one-shot finds its repository -- Zettel's own (owner ruling,
      ;; 2026-10-19), here the fixture repository standing in for it -- so
      ;; the only picker it may open is the model one this prefix asks for.
      (zettel-workspace-itest-verbs--with-roster
          daemon (list (zettel-workspace-itest-verbs--roster-row
                        (plist-get ref :id) (plist-get ref :dir)
                        :name zettel-workspace-itest-verbs--ws))
        (let (offered)
          (cl-letf (((symbol-function 'zettel-workspace-roster-selection)
                     (lambda () (list :arm :settled :ws zettel-workspace-itest-verbs--ws)))
                    ((symbol-function 'zettel-workspace--ws-current-name)
                     (lambda () zettel-workspace-itest-verbs--ws))
                    ((symbol-function 'zettel-workspace--main-worktree-for-dir)
                     (lambda (_dir)
                       (zettel-workspace--path-canonical
                        (plist-get zettel-workspace-itest-verbs--repo :dir))))
                    ((symbol-function 'completing-read)
                     (lambda (prompt collection &rest _)
                       (if (string-prefix-p "Model" prompt)
                           (progn (setq offered (all-completions "" collection)) "haiku")
                         (error "a one-shot must not ask for a repository"))))
                    ((symbol-function 'read-string)
                     (lambda (prompt &optional initial &rest _)
                       (ignore prompt initial) "one-shot with a model")))
            (zettel-workspace-itest--script
             daemon "ListCreationModels"
             '((success . ((configDir . "/home/me/.claude")
                           (known . ((options . [((model . ((name . "opus"))) (displayName . "Opus"))
                                                 ((model . ((name . "haiku"))) (displayName . "Haiku"))])))))))
            ;; Act.
            (zettel-workspace-create-oneshot t)
            (zettel-workspace-itest--await-call daemon "CreateWorkspace")
            ;; Assert.
            (should (equal offered '("opus" "haiku")))
            (should (equal (zettel-workspace-itest--body-field
                            (zettel-workspace-itest-verbs--body daemon "ListCreationModels")
                            'repository 'id)
                           (plist-get zettel-workspace-itest-verbs--repo :id)))
            (should (equal (zettel-workspace-itest--body-field
                            (zettel-workspace-itest-verbs--body daemon "CreateWorkspace")
                            'model)
                           "haiku"))))))))

;;;; ---- #54: OpenWorkspace picks a CLOSED roster row; shutdown-schedule reads

;; audit-3 #54
(ert-deftest zettel-workspace-itest-verbs-open-workspace-interactive-picks-a-closed-row ()
  "`zettel-workspace-open-workspace' completes over CLOSED rows and opens the one
PICKED.
Pins fanout §9 \"(completing-read over closed rows)\": OpenWorkspace must
carry the CLOSED row's own ref -- id AND dir -- never the open row's, even
though the open row is present on the same roster."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      (zettel-workspace-itest-verbs--with-roster
       daemon (list (zettel-workspace-itest-verbs--roster-row
                     "itest-open-ws" (zettel-workspace-itest--fixture-dir "itest-open-ws"))
                    (zettel-workspace-itest-verbs--roster-row
                     "itest-closed-ws" (zettel-workspace-itest--fixture-dir "itest-closed-ws") :finished t))
        (let (offered)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (prompt candidates &rest _)
                       (ignore prompt)
                       (setq offered candidates)
                       "itest-closed-ws")))
            ;; Act.
            (zettel-workspace-open-workspace)
            (zettel-workspace-itest--await-call daemon "OpenWorkspace"))
          ;; Assert: only the CLOSED row was a candidate at all.
          (should (equal offered '("itest-closed-ws")))
          (let ((body (zettel-workspace-itest-verbs--body daemon "OpenWorkspace")))
            (should (equal (zettel-workspace-itest--body-field body 'workspace 'id)
                           "itest-closed-ws"))
            (should (equal (zettel-workspace-itest--body-field body 'workspace 'dir)
                           (zettel-workspace-itest--fixture-dir "itest-closed-ws")))))))))

;; audit-3 #54
(ert-deftest zettel-workspace-itest-verbs-open-workspace-interactive-with-no-closed-rows-refuses-before-send ()
  "With NO closed rows on the roster, `zettel-workspace-open-workspace' refuses
before send, prompting for nothing at all."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      (zettel-workspace-itest-verbs--with-roster
       daemon (list (zettel-workspace-itest-verbs--roster-row
                     "itest-open-ws" (zettel-workspace-itest--fixture-dir "itest-open-ws")))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _)
                     (error "zettel-workspace-itest: no closed row should prompt"))))
          ;; Act / Assert.
          (should-error (zettel-workspace-open-workspace) :type 'user-error)
          (should (null (zettel-workspace-itest--calls daemon "OpenWorkspace"))))))))

;; audit-3 #54
(ert-deftest zettel-workspace-itest-verbs-daemon-shutdown-schedule-interactive-converts-minutes-to-at-ms ()
  "`zettel-workspace-daemon-shutdown-schedule' converts its MINUTES argument to
`atMs'.
The interactive layer is what a keybinding actually reaches; `at-ms' must
be an epoch instant MINUTES from now, not the bare minute count."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      (let ((before (truncate (* 1000 (float-time)))))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "deploy"))
                  ((symbol-function 'read-string) (lambda (&rest _) "")))
          ;; Act.
          (zettel-workspace-daemon-shutdown-schedule 5)
          (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
          ;; Assert: at-ms lands within [now, now + 5min] plus generous slack
          ;; for the time the test itself took to run.
          (let* ((body (zettel-workspace-itest-verbs--body daemon "UpdateShutdownSchedule"))
                 (at-ms (string-to-number
                         (format "%s" (zettel-workspace-itest--body-field body 'schedule 'atMs)))))
            (should (>= at-ms (+ before (* 5 60 1000))))
            (should (<= at-ms (+ before (* 5 60 1000) 60000)))))))))

(ert-deftest zettel-workspace-itest-verbs-daemon-shutdown-schedule-interactive-sends-the-picked-reason ()
  "`zettel-workspace-daemon-shutdown-schedule' sends the reason arm the user
picked."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "maintenance")))
        ;; Act.
        (zettel-workspace-daemon-shutdown-schedule 5)
        (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
        ;; Assert.
        (should (assq 'maintenance
                      (zettel-workspace-itest--body-field
                       (zettel-workspace-itest-verbs--body daemon "UpdateShutdownSchedule")
                       'schedule 'reason)))))))

;; audit-3 #54
(ert-deftest zettel-workspace-itest-verbs-daemon-shutdown-now-interactive-blank-operator-note-refuses-before-send ()
  "`zettel-workspace-daemon-shutdown-now' with a BLANK operator note refuses before
send.
`zettel-workspace-verbs--read-drain-reason' enforces the note's non-blankness
at the READER, before any request is even built."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "operator"))
                ((symbol-function 'read-string) (lambda (&rest _) "")))
        ;; Act / Assert.
        (should-error (zettel-workspace-daemon-shutdown-now) :type 'user-error)
        (should (null (zettel-workspace-itest--calls daemon "UpdateShutdownSchedule")))))))

;;;; ---- #55: every typed fault KIND rides the health path, with its payload

;; audit-3 #55
(ert-deftest zettel-workspace-itest-verbs-daemon-health-every-fault-kind-renders ()
  "Every `DaemonFault' kind, with its own payload, renders its detail.
`DaemonFault' declares SIX typed, payload-bearing kind arms; the
pre-existing suite scripts only `wsmReadOnly', so an encoder/decoder
regression on any of the other five would go uncaught."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      (when (get-buffer "*zettel-workspace-health*") (kill-buffer "*zettel-workspace-health*"))
      (let ((kinds
             `((adoptionWindowExpired
                . ((workspace . ((id . "aw-ws") (dir . "/tmp/aw-ws")))))
               (logSinkPoisoned . ((sink . "emacs.jsonl")))
               (successorSpawnFailed . ((detail . "bind: address in use")))
               (promptsDirMissing . ((path . "/var/prompts")))
               (wsmReadOnly . ())))
            (n 0))
        (dolist (kind kinds)
          (setq n (1+ n))
          (let* ((detail (format "daemon-fault-detail-%d" n))
                 (fault `((,(car kind) . ,(cdr kind)) (detail . ,detail)))
                 (response `((success . ((unhealthy . ((faults . [,fault]))))))))
            ;; Act.
            (zettel-workspace-itest--script daemon "DaemonHealth" response)
            (zettel-workspace-daemon-health)
            (zettel-workspace-itest--await-call daemon "DaemonHealth" n)
            ;; Assert.
            (zettel-workspace-itest-verbs--await-health detail)))
        (should (null (zettel-workspace-itest--log-entries
                       daemon "elisp.verbs.health-unknown-arm" "error")))))))

;; audit-3 #55
(ert-deftest zettel-workspace-itest-verbs-session-health-every-fault-kind-renders ()
  "Every `SessionFault' kind, with its own payload, renders its detail.
`SessionFault' declares THIRTEEN typed kind arms -- its own
vocabulary, deliberately separate from `DaemonFault''s -- and the
pre-existing suite scripts only `linkSevered'."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (when (get-buffer "*zettel-workspace-health*") (kill-buffer "*zettel-workspace-health*"))
      (let ((kinds
             `((shimStartFailed . ((exitCode . 1) (stderrTail . "panic: oops")))
               (shimDied . ((exitCode . 137)))
               (linkSevered . ())
               (resumeFailed . ((cause . "transcript truncated")))
               (bounceDied . ())
               (bounceUnknown . ())
               (classifierFailed . ((detail . "classifier timed out")))
               (shimReported . ((component . "hooks") (kind . "permission-denied")))
               (conversationAbandoned . ((vendorSessionId . "vs-9")))
               (sessionAbsent . ())
               (watchOpenRefused . ((operation . "WatchTranscript") (handle . "h-3")))
               (daemonStateUnreadable . ((cause . "store closed")))
               (adoptionWindowExpired . ((adoptionWindow . "30s")))))
            (n 0))
        (dolist (kind kinds)
          (setq n (1+ n))
          (let* ((detail (format "session-fault-detail-%d" n))
                 (fault `((,(car kind) . ,(cdr kind)) (detail . ,detail)))
                 (response `((success . ((unhealthy . ((faults . [,fault]))))))))
            ;; Act.
            (zettel-workspace-itest--script daemon "SessionHealth" response)
            (zettel-workspace-session-health zettel-workspace-itest-verbs--ws)
            (zettel-workspace-itest--await-call daemon "SessionHealth" n)
            ;; Assert.
            (zettel-workspace-itest-verbs--await-health detail)))
        (should (null (zettel-workspace-itest--log-entries
                       daemon "elisp.verbs.health-unknown-arm" "error")))))))

;;;; ---- #56: a transport failure's exact per-op message

;; audit-3 #56
(ert-deftest zettel-workspace-itest-verbs-transport-failure-messages-the-exact-per-op-text ()
  "A transport failure messages EXACTLY \"land failed -- the daemon did not
answer\", not merely an ERROR log line.
Pins fanout §9 `zettel-workspace--error' + `message': the pre-existing
`zettel-workspace-itest-verbs-transport-failure-logs-an-error' asserts only the
log side, leaving the user-facing text (`--send''s `:on-failure') unpinned."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (zettel-workspace-itest--stop-daemon daemon t)
      (let (messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
          ;; Act.
          (ignore-errors (zettel-workspace-verb-land zettel-workspace-itest-verbs--ws))
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda ()
             (seq-some (lambda (m)
                         (string-match-p
                          (regexp-quote "land failed -- the daemon did not answer") m))
                       messages))
           nil "the exact land transport-failure message")
          (should (seq-some
                   (lambda (m)
                     (string-match-p
                      (regexp-quote "land failed -- the daemon did not answer") m))
                   messages)))))))

;;;; ---- #57: a restart's success says nothing to the user

;; audit-3 #57, re-pinned 2026-10-08
(ert-deftest zettel-workspace-itest-verbs-restart-success-shows-no-notice ()
  "A Restart success shows the user no notice: the restart simply happened.
Owner ruling 2026-10-08: \"i really expect no notification, i expect it to
just restart instantly (not 'work on it' when it 'gets around to it')\".
This replaces the exact \"zettel: restart under way\" pin."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (ignore ref)
      (let (messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
          ;; Act.
          (zettel-workspace-verb-restart zettel-workspace-itest-verbs--ws)
          (zettel-workspace-itest--await-call daemon "RestartWorkspace")
          (zettel-workspace-itest--wait-until
           (lambda () (cl-some (lambda (m) (string-match-p "elisp\\.verbs\\.restart-done" m)) messages))
           nil "the restart's done record")
          ;; Assert.
          (should-not (zettel-workspace-test--said messages)))))))

;;;; ---- #58: admin-verb refusal arms and their op-named slugs

;; audit-3 #58
(ert-deftest zettel-workspace-itest-verbs-shutdown-cancel-nothing-scheduled-warns-with-the-op-named-slug ()
  "Cancelling with NOTHING scheduled logs `elisp.verbs.shutdown-schedule-refused'
at WARN and messages the arm by name.
`zettel-workspace-daemon-shutdown-cancel' issues
`zettel-workspace-verb-shutdown-schedule'
under `:op \"shutdown-schedule\"', so that -- not a bare \"shutdown\" -- is
the slug the arm-generic refusal handler actually writes."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "UpdateShutdownSchedule"
                              '((error . ((nothingScheduled . ())))))
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      (let (messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
          ;; Act.
          (zettel-workspace-daemon-shutdown-cancel)
          (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
          (zettel-workspace-itest--await-log
           daemon "elisp.verbs.shutdown-schedule-refused" "warn")
          ;; Assert.
          (should (zettel-workspace-itest--logged-p
                   daemon "elisp.verbs.shutdown-schedule-refused" "warn"))
          (should (seq-some
                   (lambda (m) (string-match-p
                               "shutdown-schedule refused: nothing-scheduled" m))
                   messages)))))))

;; audit-3 #58
(ert-deftest zettel-workspace-itest-verbs-merge-queue-pause-already-paused-warns-with-the-op-named-slug ()
  "Pausing an ALREADY-PAUSED queue logs `elisp.verbs.merge-queue-refused' at
WARN and messages the arm by name."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "UpdateMergeQueue"
                              '((error . ((alreadyPaused . ())))))
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      (let (messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
          ;; Act.
          (zettel-workspace-verb-merge-queue (list :arm :pause))
          (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
          (zettel-workspace-itest--await-log daemon "elisp.verbs.merge-queue-refused" "warn")
          ;; Assert.
          (should (zettel-workspace-itest--logged-p
                   daemon "elisp.verbs.merge-queue-refused" "warn"))
          (should (seq-some
                   (lambda (m) (string-match-p "merge-queue refused: already-paused" m))
                   messages)))))))

;; audit-3 #58
(ert-deftest zettel-workspace-itest-verbs-merge-queue-resume-not-paused-warns-with-the-op-named-slug ()
  "Resuming a queue that is NOT paused logs `elisp.verbs.merge-queue-refused'
at WARN and messages the arm by name."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "UpdateMergeQueue"
                              '((error . ((notPaused . ())))))
    (zettel-workspace-itest-verbs--with-primary daemon conn
      (ignore conn)
      (let (messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
          ;; Act.
          (zettel-workspace-verb-merge-queue (list :arm :resume))
          (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
          (zettel-workspace-itest--await-log daemon "elisp.verbs.merge-queue-refused" "warn")
          ;; Assert.
          (should (zettel-workspace-itest--logged-p
                   daemon "elisp.verbs.merge-queue-refused" "warn"))
          (should (seq-some
                   (lambda (m) (string-match-p "merge-queue refused: not-paused" m))
                   messages)))))))

;; audit-3 #58
(ert-deftest zettel-workspace-itest-verbs-merge-queue-evict-no-such-queued-merge-warns-with-the-op-named-slug ()
  "Evicting a workspace with NO queued merge logs
`elisp.verbs.merge-queue-refused' at WARN and messages the arm by name."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "UpdateMergeQueue"
                              '((error . ((noSuchQueuedMerge . ())))))
    (zettel-workspace-itest-verbs--with-workspace daemon ref
      (let (messages)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
          ;; Act.
          (zettel-workspace-verb-merge-queue (list :arm :evict :workspace ref))
          (zettel-workspace-itest--await-call daemon "UpdateMergeQueue")
          (zettel-workspace-itest--await-log daemon "elisp.verbs.merge-queue-refused" "warn")
          ;; Assert.
          (should (zettel-workspace-itest--logged-p
                   daemon "elisp.verbs.merge-queue-refused" "warn"))
          (should (seq-some
                   (lambda (m) (string-match-p
                               "merge-queue refused: no-such-queued-merge" m))
                   messages)))))))

(provide 'test-integration-verbs)

;;; test-integration-verbs.el ends here
