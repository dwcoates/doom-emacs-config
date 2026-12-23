;;; test-integration-roster.el --- Integration: roster.el against the fake daemon -*- lexical-binding: t; -*-

;;; Commentary:

;; Scenarios 9, 10 and 11 of elisp-fanout.md §14.
;;
;; 9.  Every RosterRow.status arm the frozen contract declares decodes, and a
;;     breach (an unset status oneof) is logged ERROR, dropped, and leaves the
;;     stream standing.
;; 10. Tab reconciliation: rows appear, `closed' rows are torn down, a
;;     daemon-originated `current' change is a tab-SWITCH REQUEST (R8), and
;;     Emacs's own switch produces exactly ONE SelectWorkspace (re-selection
;;     is idempotent, so no loop forms).
;; 11. The FINISH EDGE — the roster row's turn-running → idle transition — as
;;     the one trigger for all four Emacs-local reactions.
;;
;; The roster is READ-ONLY for Emacs: the daemon authors it wholesale, and
;; Emacs's only two inputs to it are Register and Select.

;;; Code:

(require 'ert)
(require 'cl-lib)

(load (expand-file-name "test-integration-helpers.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

;; Production names this suite depends on (roster.el and status.el, §8).
(declare-function zettel-workspace-roster-subscribe "roster")
(declare-function zettel-workspace-roster-reconcile "roster")
(declare-function zettel-workspace-status-tab-state "status")
(declare-function zettel-workspace-status-sync-attention "status")
(declare-function zettel-workspace-status-blink-tab "status")
(declare-function zettel-workspace-connect-open "connect")
(declare-function zettel-workspace-connect-close "connect")
(declare-function zettel-workspace--ws-by-ref-id "workspace")
(declare-function zettel-workspace--ws-known-p "workspace" (ws))
(declare-function zettel-workspace-roster-tab-order "roster")
(declare-function zettel-workspace--ws-put "workspace")
(declare-function zettel-workspace--ws-switch "workspace")
(declare-function zettel-workspace--ws-dir-owner "workspace")
(declare-function zettel-workspace-status-tab-glyph "status" (ws arm))
(declare-function zettel-workspace-status-attention-visible-p "status" (ws))
(declare-function zettel-workspace--tab-badge-str "status" (name arm))
(declare-function zettel-workspace-host-ref "host" (ws))
(declare-function zettel-workspace-host--on-workspace-activated "host" (&rest _))
(declare-function zettel-workspace-roster-echo-finished "roster" (ws))
(declare-function zettel-workspace-roster-refresh-magit "roster" (ws))
(declare-function zettel-workspace--input-said "input" (parts))
(defvar zettel-workspace-roster-view)
(defvar zettel-workspace-roster--rows-by-id)
(defvar persp-names-cache)
(defvar zettel-workspace-wire-roster-row-status-keywords)
(defvar zettel-workspace-status-color-table)
(defvar zettel-workspace--color-by-name)
(declare-function zettel-workspace--ws-tabline-names "workspace")
(defvar zettel-workspace-roster-update-functions)
(defvar zettel-workspace-roster-finish-functions)
(defvar zettel-workspace-host-last-selected-id)
(defvar zettel-workspace-link--primary)
(defvar persp-activated-functions)

;;;; ---- Fixtures ----

(defconst zettel-workspace-itest-roster--repo-dir
  (zettel-workspace-itest--fixture-dir "roster-repo")
  "The repository directory every fixture row lives under.")

(defun zettel-workspace-itest-roster--row (id name status &rest overrides)
  "Return a RosterRow protojson alist.
ID names the workspace, NAME its row label, STATUS the status arm's
protojson key symbol.  OVERRIDES replaces entries, so one test changes
exactly one fact.

Every non-optional field is populated, `visibility' as an ordinary open
row's.  `when' carries `noTurnRunning', and
`detail' carries no lines, which the proto comments declare legal —
presence itself is the fact for RosterRowDetail's three lines."
  (append overrides
          `((workspace . ((workspace . ((id . ,id)
                                        (dir . ,(zettel-workspace-itest--fixture-dir (concat "roster-" id)))))))
            (name . ((text . ,name)))
            (,status . ())
            (current . ((current . :false)))
            (when . ((noTurnRunning . ())))
            (detail . ())
            (finished . ((finished . :false)))
            (availability . ((available . ())))
            (click . ((select . ())))
            (lastUpdated . ((atMs . "1")))
            ;; THE DAEMON SHOWS AN ORDINARY OPEN ROW (wsm.Visibility); a test
            ;; about another visibility overrides it.
            (visibility . ((unselectedVisible . ()))))))

(defun zettel-workspace-itest-roster--roster (rows &rest overrides)
  "Return a WorkspaceRoster protojson alist carrying ROWS in one repository's
space.
The space's lead is `lead-itest-repo' (`zettel-workspace-itest--space-lead').
OVERRIDES replaces top-level entries (notably `current')."
  (append
   overrides
   `((repository
      . ((spaces
          . ,(vector (zettel-workspace-itest--space-lead
                      `((id . "repo-itest") (dir . ,zettel-workspace-itest-roster--repo-dir))
                      "itest-repo" rows)))
         (openCount . ((workspaces . 1)))))
     (open . ((label . ((text . "Open"))) (expanded . ())))
     (backlog . ((header . ((label . ((text . "Backlog"))) (count . ((workspaces . 0)))))
                (rows . ((rows . [])))
                (expanded . ())))
     (recentlyMerged . ((header . ((label . ((text . "merge queue")))))
                         (groups . [])
                         (collapsed . ()))))))

(defun zettel-workspace-itest-roster--merged-group (rows)
  "Return a RosterMergedRepoGroup fixture of the fixture repository.
ROWS is a vector of RosterRow alists, which `zettel-workspace-itest--listed'
counts into the group's summary: a merged workspace is in no stream."
  `((key . ((repository . ((id . "repo-itest")
                           (dir . ,zettel-workspace-itest-roster--repo-dir)))))
    (header . ((label . ((text . "itest-repo")))))
    (rows . ((rows . ,rows)))))

(defun zettel-workspace-itest-roster--push (daemon roster)
  "Push ROSTER on DAEMON's roster stream."
  (zettel-workspace-itest--push daemon "roster" `((streams . ,(zettel-workspace-itest--streams roster)))))

(defmacro zettel-workspace-itest-roster--with-subscription (daemon &rest body)
  "Subscribe the roster consumer to DAEMON, run BODY, then tear it down."
  (declare (indent 1) (debug (form body)))
  `(let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address ,daemon)))
         (zettel-workspace-roster-view nil)
         (zettel-workspace-roster-update-functions nil)
         (zettel-workspace-roster-finish-functions nil))
     (unwind-protect
         (progn
           (zettel-workspace-roster-subscribe conn)
           (zettel-workspace-itest--await-subscriber ,daemon "roster")
           ,@body)
       (zettel-workspace-connect-close conn))))

(defun zettel-workspace-itest-roster--await-view (daemon)
  "Block until a roster push has reached `zettel-workspace-roster-view'."
  (zettel-workspace-itest--wait-until (lambda () zettel-workspace-roster-view) nil
                                "a roster push to reach the view")
  (ignore daemon))

(defun zettel-workspace-itest-roster--roster-two-spaces (rows-a rows-b)
  "Return a WorkspaceRoster carrying TWO repositories' spaces, A then B, in order.
`--roster' only ever builds one space; the space-order findings need
a second one, with its own distinct repo key and label, to tell walk
order apart from declaration order."
  `((repository
     . ((spaces
         . ,(vector (zettel-workspace-itest--space-lead
                     `((id . "repo-a") (dir . ,(zettel-workspace-itest--fixture-dir "itest-repo-a")))
                     "repo-a" rows-a)
                    (zettel-workspace-itest--space-lead
                     `((id . "repo-b") (dir . ,(zettel-workspace-itest--fixture-dir "itest-repo-b")))
                     "repo-b" rows-b)))
         (openCount . ((workspaces . 1)))))
    (open . ((label . ((text . "Open"))) (expanded . ())))
    (backlog . ((header . ((label . ((text . "Backlog"))) (count . ((workspaces . 0)))))
               (rows . ((rows . [])))
               (expanded . ())))
    (recentlyMerged . ((header . ((label . ((text . "merge queue")))))
                        (groups . [])
                        (collapsed . ())))))

(defun zettel-workspace-itest-roster--row-missing (id name status omit)
  "Return a RosterRow like `--row', but with field OMIT entirely absent.
Findings 48 pin the validation invariant against each non-optional field
in turn — the field must be MISSING, not merely empty, so this deletes
the key rather than nulling its value.

THE SPINE IS COPIED FIRST.  `assq-delete-all' deletes by `setcdr', and
the builders above return backquoted structure whose constant tail is a
SHARED LITERAL — deleting through it would strip the field from every
later call in the same Emacs process, silently poisoning the rest of the
suite."
  (assq-delete-all omit (copy-sequence (zettel-workspace-itest-roster--row id name status))))

(defun zettel-workspace-itest-roster--roster-missing (rows omit)
  "Return a WorkspaceRoster like `--roster', but with field OMIT absent.
The spine is copied for the reason `--row-missing' documents."
  (assq-delete-all omit (copy-sequence (zettel-workspace-itest-roster--roster rows))))

(defun zettel-workspace-itest-roster--push-invalid-carries-raw (daemon needle)
  "Return non-nil when a push-invalid ERROR log entry's context mentions NEEDLE.
Fanout §4: an invalid push is logged \"with the raw JSON in context\" —
the elisp side records the pre-decode payload as one of the record's named
`context' values (`zettel-workspace--log-record') so the diagnosis has the body
that failed, not only the fact that something did."
  (seq-some (lambda (value) (string-match-p (regexp-quote needle) value))
            (zettel-workspace-itest--logged-context-strings daemon "elisp.rpc.push-invalid" "error")))

(defmacro zettel-workspace-itest-roster--with-real-select (&rest body)
  "Run BODY with a REAL `zettel-workspace--ws-switch' able to drive a real Select.
Doom's persp-mode is never loaded in this batch harness, so
`zettel-workspace--ws-add-activated-hook''s `with-eval-after-load' `persp-mode'
body (host.el's own registration of
`zettel-workspace-host--on-workspace-activated') never runs — the hook that
turns a tab switch into a SelectWorkspace would otherwise be entirely
absent from every integration test.  This macro registers it for real and
simulates ONLY the Doom/persp-mode primitive underneath it
\(`+workspace-switch', already a test-helpers no-op stub for every other
test in this harness\) as firing `persp-activated-functions' the way the
real one does; `zettel-workspace--ws-switch' and
`zettel-workspace-host--on-workspace-activated' themselves run completely
unstubbed."
  (declare (indent 0) (debug body))
  `(let ((zettel-workspace-itest-roster--current-ws nil))
     (add-hook 'persp-activated-functions #'zettel-workspace-host--on-workspace-activated)
     (unwind-protect
         (cl-letf (((symbol-function '+workspace-switch)
                    (lambda (name &rest _)
                      (setq zettel-workspace-itest-roster--current-ws name)
                      (run-hook-with-args 'persp-activated-functions)))
                   ((symbol-function '+workspace-current-name)
                    (lambda () zettel-workspace-itest-roster--current-ws)))
           ,@body)
       (remove-hook 'persp-activated-functions #'zettel-workspace-host--on-workspace-activated))))

;;;; ---- Scenario 9: every status arm ----

(defconst zettel-workspace-itest-roster--status-arms
  '((submitting . :submitting)
    (thinking . :thinking)
    (clearing . :clearing)
    (compacting . :compacting)
    (permission . :permission)
    (done . :done)
    (interrupted . :interrupted)
    (turnFailed . :turn-failed)
    (ready . :ready)
    (idleAsync . :idle-async)
    (vendorBlocked . :vendor-blocked)
    (vendorFault . :vendor-fault)
    (networkFault . :network-fault)
    (apiRetrying . :api-retrying)
    (init . :init)
    (severed . :severed)
    (startFailed . :start-failed)
    (degraded . :degraded)
    (dead . :dead)
    (merging . :merging)
    (mergeQueued . :merge-queued)
    (mergeFailed . :merge-failed)
    (merged . :merged)
    (none . :none)
    (inactive . :inactive))
  "Every RosterRow.status arm frontend/v1/sidebar.proto declares, and the
keyword §8 pins for it.  The list is EXHAUSTIVE by contract: 22 arms, and
the roster's vocabulary is the ONE source for tab coloring and the sidebar
dot.  An undeclared arm appearing on the wire must be a loud failure, not a
silent default, which is why the suite pins the count as well as the
mapping.")

(ert-deftest zettel-workspace-itest-roster-declares-the-twenty-five-status-arms ()
  "The suite's arm table matches the contract's 25 arms exactly.
A drifted table would let a new arm ship untested, and the coloring would
silently fall through to `none'.  `merge_enqueuing' and `merge_conflict'
are retired (merge-landing.md, Landed change 1)."
  ;; Arrange / Act / Assert.
  (should (equal 25 (length zettel-workspace-itest-roster--status-arms))))

(ert-deftest zettel-workspace-itest-roster-every-status-arm-decodes-to-its-keyword ()
  "Each of the 22 status arms resolves to exactly one tab-state keyword.
The roster's per-row state vocabulary is the ONE source for tab coloring;
there is no HostWorkspace lifecycle axis to fall back on."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (dolist (case zettel-workspace-itest-roster--status-arms)
        (let* ((arm (car case))
               (expected (cdr case))
               (ws-name (format "itest-roster-%s" arm)))
          (zettel-workspace--ws-put ws-name :project-dir (zettel-workspace-itest--fixture-dir ws-name))
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row ws-name ws-name arm))))
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda () (eq (zettel-workspace-status-tab-state ws-name) expected))
           nil (format "the %s arm to resolve to %s" arm expected))
          (should (eq (zettel-workspace-status-tab-state ws-name) expected)))))))

(ert-deftest zettel-workspace-itest-roster-row-without-a-status-is-refused ()
  "A row whose status oneof is unset is a contract breach: ERROR, dropped.
An unset oneof is an error BY DEFAULT — there is no neutral status to
fall back to, and inventing one would paint a wrong tab silently."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act: every other field present, no status arm.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list `((workspace . ((workspace . ((id . "ws-x") (dir . ,(zettel-workspace-itest--fixture-dir "ws-x"))))))
                       (name . ((text . "ws-x")))
                       (current . ((current . :false)))
                       (when . ((noTurnRunning . ())))
                       (detail . ())
                       (finished . ((finished . :false)))))))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error")))))

(ert-deftest zettel-workspace-itest-roster-invalid-push-leaves-the-stream-standing ()
  "A dropped roster push does not end the stream; the next one arrives.
Losing the roster would lose the ONLY source of which workspaces exist."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list `((workspace . ((workspace . ((id . "ws-x") (dir . ,(zettel-workspace-itest--fixture-dir "ws-x"))))))
                       (name . ((text . "ws-x")))
                       (current . ((current . :false)))
                       (when . ((noTurnRunning . ())))
                       (detail . ())
                       (finished . ((finished . :false)))))))
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "ws-ok" "ws-ok" 'ready))))
      ;; Assert.
      (zettel-workspace-itest-roster--await-view daemon)
      (should zettel-workspace-roster-view))))

(ert-deftest zettel-workspace-itest-roster-unknown-status-arm-never-reaches-emacs ()
  "An invented status arm is refused before it can be pushed at all.
The fake validates every push against the GENERATED response type, so
this pins that no such arm exists on the wire to be handled — the retired
`hibernated' vocabulary above all."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (let ((result (zettel-workspace-itest--control
                     daemon "/_fake/push"
                     (json-serialize
                      `((stream . "roster")
                        (message
                         . ((streams
                             . ,(zettel-workspace-itest--streams
                                 (zettel-workspace-itest-roster--roster
                                  (list (zettel-workspace-itest-roster--row
                                         "ws-h" "ws-h" 'hibernated))))))))))))
        ;; Assert.
        (should (equal (car result) 400))))))

(ert-deftest zettel-workspace-itest-roster-attention-marker-triggers-the-blink ()
  "A row carrying `attention' blinks that tab per the canonical cadence.
RosterRowAttention's own comment is the ONE cadence spec; the webapp
sidebar and the Emacs tab-bar both implement exactly it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; The fixture blanks the update hook so scenarios do not see each
      ;; other's reactions; THIS scenario's subject IS that reaction, so it
      ;; puts the production consumer back and nothing else.
      (let ((blinked nil)
            (zettel-workspace-roster-update-functions
             (list #'zettel-workspace-status-sync-attention)))
        (zettel-workspace--ws-put "itest-attn" :project-dir (zettel-workspace-itest--fixture-dir "itest-attn"))
        (cl-letf (((symbol-function 'zettel-workspace-status-blink-tab)
                   (lambda (ws) (push ws blinked))))
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-attn" "itest-attn" 'thinking
                          '(attention . ())))))
          ;; Assert.
          (zettel-workspace-itest--wait-until (lambda () blinked) nil "the attention blink")
          (should (member "itest-attn" blinked)))))))

(ert-deftest zettel-workspace-itest-roster-attention-blink-fires-the-exact-schedule ()
  "The attention blink cadence is EXACTLY 0/500/1000/1500/2000 ms, unstubbed.
RosterRowAttention's own comment is THE CANONICAL BLINK CADENCE: two
blinks — 500 ms on, 500 ms off, twice — then a steady marker until
cleared.  Driven by a REAL attention push through status.el's real
`zettel-workspace-status-blink-tab'; only `run-with-timer' is instrumented, to
record what it is asked to schedule, and every call still runs for real."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((captured nil)
            (real-run-with-timer (symbol-function 'run-with-timer))
            (zettel-workspace-roster-update-functions
             (list #'zettel-workspace-status-sync-attention)))
        (zettel-workspace--ws-put "itest-cadence" :project-dir (zettel-workspace-itest--fixture-dir "itest-cadence"))
        (cl-letf (((symbol-function 'run-with-timer)
                   (lambda (delay repeat fn &rest args)
                     (when (eq fn #'zettel-workspace-status--set-marker)
                       (push (cons delay (nth 1 args)) captured))
                     (apply real-run-with-timer delay repeat fn args))))
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-cadence" "itest-cadence" 'thinking
                          '(attention . ())))))
          ;; Assert.
          (zettel-workspace-itest--wait-until (lambda () (= 5 (length captured))) nil
                                        "all five blink steps to be scheduled")
          (should (equal (reverse captured)
                         '((0.0 . t) (0.5 . nil) (1.0 . t) (1.5 . nil) (2.0 . t)))))))))

(ert-deftest zettel-workspace-itest-roster-attention-that-returns-restarts-the-cadence ()
  "An attention marker that leaves and returns RESTARTS the cadence.
status.el: a second blink RESTARTS the cadence rather than interleaving
with it, because each step is armed under a deterministic per-workspace
key that replaces its predecessor.  Two arrivals must leave exactly ONE
five-step schedule standing, not ten steps."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((captured nil)
            (real-run-with-timer (symbol-function 'run-with-timer))
            (zettel-workspace-roster-update-functions
             (list #'zettel-workspace-status-sync-attention)))
        (zettel-workspace--ws-put "itest-recadence" :project-dir (zettel-workspace-itest--fixture-dir "itest-recadence"))
        (cl-letf (((symbol-function 'run-with-timer)
                   (lambda (delay repeat fn &rest args)
                     (let ((timer (apply real-run-with-timer delay repeat fn args)))
                       (when (eq fn #'zettel-workspace-status--set-marker)
                         (push (list delay timer) captured))
                       timer))))
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-recadence" "itest-recadence" 'thinking
                          '(attention . ())))))
          (zettel-workspace-itest--wait-until (lambda () (= 5 (length captured))) nil
                                        "the first schedule's five timers")
          (let ((first-schedule (copy-sequence captured)))
            ;; Act: the marker leaves, then arrives again.
            (zettel-workspace-itest-roster--push
             daemon (zettel-workspace-itest-roster--roster
                     (list (zettel-workspace-itest-roster--row
                            "itest-recadence" "itest-recadence" 'thinking))))
            (zettel-workspace-itest-roster--push
             daemon (zettel-workspace-itest-roster--roster
                     (list (zettel-workspace-itest-roster--row
                            "itest-recadence" "itest-recadence" 'thinking
                            '(attention . ())))))
            ;; Assert.
            (zettel-workspace-itest--wait-until (lambda () (= 10 (length captured))) nil
                                          "the second schedule's five more timers")
            ;; The first schedule's own timers were cancelled: the marker's
            ;; clear cancels a blink in flight, and the new blink's steps
            ;; replace their keys.  The 0 ms step has almost certainly
            ;; already FIRED, which also removes it from `timer-list', so it
            ;; is excluded, not asserted false.
            (dolist (entry first-schedule)
              (let ((delay (car entry)) (timer (cadr entry)))
                (unless (= delay 0.0)
                  (should-not (memq timer timer-list)))))))))))

(ert-deftest zettel-workspace-itest-roster-attention-still-present-does-not-reblink ()
  "A row that keeps `attention' across a re-push does not blink a second time.
Fanout §8: \"Attention present → blink once (below) then a steady marker
until the marker leaves the row\" — a repeated blink for the same unread
notification would be a spurious re-alert."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; The fixture blanks the update hook; this scenario's subject IS the
      ;; production consumer's reaction, so it puts that one consumer back.
      (let ((blinked nil)
            (zettel-workspace-roster-update-functions
             (list #'zettel-workspace-status-sync-attention)))
        (zettel-workspace--ws-put "itest-attn2" :project-dir (zettel-workspace-itest--fixture-dir "itest-attn2"))
        (cl-letf (((symbol-function 'zettel-workspace-status-blink-tab)
                   (lambda (ws) (push ws blinked))))
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-attn2" "itest-attn2" 'thinking
                          '(attention . ())))))
          (zettel-workspace-itest--wait-until (lambda () blinked) nil "the first blink")
          ;; Act: the same row, attention still present.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-attn2" "itest-attn2" 'thinking
                          '(attention . ())))))
          (zettel-workspace-itest-roster--await-view daemon)
          ;; Assert.
          (should (equal (length blinked) 1)))))))

(ert-deftest zettel-workspace-itest-roster-a-permission-ask-on-an-unselected-workspace-draws-the-marker ()
  "A `permission' row carrying `attention' draws the steady marker on its tab.
EMACS ANSWERS NOTHING: the notification policy is its whole reaction to an ask,
and the workspace under the ask is not the selected one."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((zettel-workspace-roster-update-functions
             (list #'zettel-workspace-status-sync-attention)))
        (zettel-workspace--ws-put "itest-perm" :project-dir (zettel-workspace-itest--fixture-dir "itest-perm"))
        (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "itest-other")))
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-perm" "itest-perm" 'permission
                          '(attention . ())))))
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace-status-attention-visible-p "itest-perm"))
           nil "the permission ask's marker to show")
          (should (zettel-workspace-status-attention-visible-p "itest-perm")))))))

(ert-deftest zettel-workspace-itest-roster-attention-clears-when-removed-from-the-row ()
  "A row that stops carrying `attention' clears the steady marker.
Fanout §8: \"a steady marker until the marker leaves the row\" — a marker
that never clears would flag a workspace with nothing left unread."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; The fixture blanks the update hook; the marker's lifecycle IS that
      ;; consumer's work, so it is put back for this scenario.
      (let ((zettel-workspace-roster-update-functions
             (list #'zettel-workspace-status-sync-attention)))
      (zettel-workspace--ws-put "itest-attn3" :project-dir (zettel-workspace-itest--fixture-dir "itest-attn3"))
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-attn3" "itest-attn3" 'thinking
                      '(attention . ())))))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-status-attention-visible-p "itest-attn3"))
       nil "the marker to show steady")
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-attn3" "itest-attn3" 'thinking))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (not (zettel-workspace-status-attention-visible-p "itest-attn3")))
       nil "the marker to clear")
      (should-not (zettel-workspace-status-attention-visible-p "itest-attn3"))))))

;;;; ---- Scenario 10: tab reconciliation ----

(ert-deftest zettel-workspace-itest-roster-open-rows-become-known-workspaces ()
  "A `closed = false' row means the workspace exists: open its buffers.
Tab REHYDRATION on connect: the daemon is the source of which workspaces
exist, and Emacs holds no durable roster snapshot of its own."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-open" "itest-open" 'ready))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace--ws-by-ref-id "itest-open"))
       nil "the open row's tab to be opened")
      (should (equal (zettel-workspace--ws-by-ref-id "itest-open") "itest-open")))))

(ert-deftest zettel-workspace-itest-roster-closed-rows-are-torn-down ()
  "A `closed = true' row means tear the tab down; teardown is idempotent.
Merged, closed and killed rows all carry closed = true (E5); a nuked row
leaves the roster entirely."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-close" "itest-close" 'ready))))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace--ws-by-ref-id "itest-close"))
       nil "the open row's tab to be opened")
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-close" "itest-close" 'merged
                      '(finished . ((finished . t)))))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (not (zettel-workspace--ws-by-ref-id "itest-close")))
       nil "the closed row's tab to be torn down")
      (should-not (zettel-workspace--ws-by-ref-id "itest-close")))))

(ert-deftest zettel-workspace-itest-roster-tab-order-is-the-walk-order ()
  "Tab order IS the roster walk order, strictly.
Client-authored ordering and hiding are DEAD — the resolver orders
(priority included), and Emacs reproduces that order and nothing else."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "ws-a" "ws-a" 'ready)
                     (zettel-workspace-itest-roster--row "ws-b" "ws-b" 'ready)
                     (zettel-workspace-itest-roster--row "ws-c" "ws-c" 'ready))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (equal (zettel-workspace-roster-tab-order) '("ws-a" "ws-b" "ws-c")))
       nil "the tabs to take the roster's walk order")
      (should (equal (zettel-workspace-roster-tab-order) '("ws-a" "ws-b" "ws-c"))))))

(ert-deftest zettel-workspace-itest-roster-reordered-rows-reorder-the-tabs ()
  "A reordered roster reorders the tabs; nothing local pins the old order.
The daemon may reorder at any time — a priority change alone does it —
and Emacs follows rather than remembering."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "ws-a" "ws-a" 'ready)
                     (zettel-workspace-itest-roster--row "ws-b" "ws-b" 'ready))))
      (zettel-workspace-itest--wait-until
       (lambda () (equal (zettel-workspace-roster-tab-order) '("ws-a" "ws-b")))
       nil "the initial tab order")
      ;; Act: the same two rows, the other way round.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "ws-b" "ws-b" 'ready)
                     (zettel-workspace-itest-roster--row "ws-a" "ws-a" 'ready))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (equal (zettel-workspace-roster-tab-order) '("ws-b" "ws-a")))
       nil "the tabs to follow the new walk order")
      (should (equal (zettel-workspace-roster-tab-order) '("ws-b" "ws-a"))))))

(ert-deftest zettel-workspace-itest-roster-closed-rows-get-no-tab-at-all ()
  "A row that arrives already `closed' never gets a tab.
Membership is the whole `closed = false' rule; a merged row arriving on a
fresh connect must not open a tab just because it is on the roster."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "ws-open" "ws-open" 'ready)
                     (zettel-workspace-itest-roster--row
                      "ws-gone" "ws-gone" 'merged
                      '(finished . ((finished . t)))))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (equal (zettel-workspace-roster-tab-order) '("ws-open")))
       nil "only the open row to get a tab")
      (should (null (zettel-workspace--ws-by-ref-id "ws-gone"))))))

(ert-deftest zettel-workspace-itest-roster-daemon-originated-current-switches-the-tab ()
  "A `current' Emacs did not originate is a tab-SWITCH REQUEST (R8).
Cross-workspace navigation from the webapp calls SelectWorkspace, and
Emacs reacts to the resulting roster change; re-selection is idempotent
so no loop forms."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((switched nil)
            (zettel-workspace-host-last-selected-id nil))
        (zettel-workspace--ws-put "itest-cur" :project-dir (zettel-workspace-itest--fixture-dir "itest-cur"))
        (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                   (lambda (ws &rest _) (push ws switched))))
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-cur" "itest-cur" 'ready
                          '(current . ((current . t)))))
                   `(current . ((workspace . ((id . "itest-cur")
                                              (dir . ,(zettel-workspace-itest--fixture-dir "itest-cur"))))))))
          ;; Assert.
          (zettel-workspace-itest--wait-until (lambda () switched) nil
                                        "the daemon-originated tab switch")
          (should (member "itest-cur" switched)))))))

(ert-deftest zettel-workspace-itest-roster-a-current-emacs-once-selected-is-followed ()
  "A `current' naming a workspace Emacs once selected still moves the frame.
Regression, 2026-10-02: ids Emacs had selected were taken for its own and
skipped, so a sidebar click to a visited workspace went nowhere.  The
follow sends no SelectWorkspace of its own."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((switched nil)
            (zettel-workspace-host-last-selected-id "itest-own"))
        (zettel-workspace--ws-put "itest-own" :project-dir (zettel-workspace-itest--fixture-dir "itest-own"))
        (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                   (lambda (ws &rest _) (push ws switched))))
          ;; Act: the roster names the workspace Emacs selected before.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-own" "itest-own" 'ready
                          '(current . ((current . t)))))
                   `(current . ((workspace . ((id . "itest-own")
                                              (dir . ,(zettel-workspace-itest--fixture-dir "itest-own"))))))))
          (zettel-workspace-itest-roster--await-view daemon)
          ;; The frame follows once the tab is answered open (open-tabs.el),
          ;; which is after the view.
          (zettel-workspace-itest--wait-until (lambda () (member "itest-own" switched))
                                        nil "the frame to follow the opened tab")
          ;; Assert: the frame followed, and no SelectWorkspace of our own.
          (should (member "itest-own" switched))
          (should (null (zettel-workspace-itest--calls daemon "SelectWorkspace"))))))))

(ert-deftest zettel-workspace-itest-roster-row-rename-keeps-the-same-workspace ()
  "A row whose NAME changed but whose ref id did not is the same workspace.
The id is the identity; the name is display text the daemon may re-derive
at any time."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-ren" "old-name" 'ready))))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace--ws-by-ref-id "itest-ren"))
       nil "the initial row's tab")
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-ren" "new-name" 'ready))))
      ;; Assert: one workspace, under its new name.
      (zettel-workspace-itest--wait-until
       (lambda () (equal (zettel-workspace--ws-by-ref-id "itest-ren") "new-name"))
       nil "the renamed row's tab")
      (should (equal (zettel-workspace--ws-by-ref-id "itest-ren") "new-name")))))

(ert-deftest zettel-workspace-itest-roster-children-walk-depth-first-before-the-next-sibling ()
  "A row's children are walked depth-first: parent, then child, THEN sibling.
Fanout §8: \"rows depth-first (row, then its children)\" — a family drawn
out of order would tuck a child under the wrong sibling's tab."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((child (zettel-workspace-itest-roster--row "ws-child" "ws-child" 'ready)))
        ;; Act.
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row
                        "ws-parent" "ws-parent" 'ready
                        `(children . ,(vector child)))
                       (zettel-workspace-itest-roster--row "ws-sibling" "ws-sibling" 'ready))))
        ;; Assert.
        (zettel-workspace-itest--wait-until
         (lambda () (equal (zettel-workspace-roster-tab-order)
                           '("ws-parent" "ws-child" "ws-sibling")))
         nil "parent, then child, then the next sibling")
        (should (equal (zettel-workspace-roster-tab-order)
                       '("ws-parent" "ws-child" "ws-sibling")))))))

(ert-deftest zettel-workspace-itest-roster-a-merged-workspace-is-in-no-stream-and-has-no-tab ()
  "A merged workspace is in no stream: the summary counts it, the walk holds
the repo section's row alone, and only that row is on the bar."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((merged-row (zettel-workspace-itest-roster--row "ws-merged" "ws-merged" 'merged
                                                      '(finished . ((finished . t))))))
        ;; Act.
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "ws-repo" "ws-repo" 'ready))
                 `(recentlyMerged
                   . ((header . ((label . ((text . "merge queue")))))
                      (groups . ,(vector (zettel-workspace-itest-roster--merged-group
                                          (vector merged-row))))
                      (collapsed . ())))))
        ;; Assert.
        (zettel-workspace-itest--wait-until
         (lambda () (equal (zettel-workspace-roster-tab-order) '("ws-repo")))
         nil "the repo section's row alone on the bar")
        (should (equal (list (mapcar (lambda (entry) (zettel-workspace-roster-row-id (plist-get entry :row)))
                                     (zettel-workspace-roster-walk zettel-workspace-roster-view))
                             (plist-get (plist-get (plist-get (plist-get zettel-workspace-roster-view :recently-merged)
                                                              :header)
                                                   :count)
                                        :workspaces))
                       '(("lead-itest-repo" "ws-repo") 1)))))))

(ert-deftest zettel-workspace-itest-roster-two-repo-spaces-walk-in-the-resolver-order ()
  "Two repositories' spaces walk in the resolver's order, A before B.
sidebar.proto: \"In the repositories' stored order; clients do not
re-sort\" — Emacs must never re-sort spaces by, say, label."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster-two-spaces
               (list (zettel-workspace-itest-roster--row "ws-a1" "ws-a1" 'ready))
               (list (zettel-workspace-itest-roster--row "ws-b1" "ws-b1" 'ready))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (equal (zettel-workspace-roster-tab-order) '("ws-a1" "ws-b1")))
       nil "section A's row before section B's")
      (should (equal (zettel-workspace-roster-tab-order) '("ws-a1" "ws-b1"))))))

(ert-deftest zettel-workspace-itest-roster-colliding-names-get-the-repo-label-suffix ()
  "Two rows named identically in different repos both get \"·<repo label>\".
Fanout §8: \"on collision within the roster, append '·<repo label>'\" —
without it, two same-named workspaces would draw as indistinguishable
tabs."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster-two-spaces
               (list (zettel-workspace-itest-roster--row "ws-fix-a" "fix" 'ready))
               (list (zettel-workspace-itest-roster--row "ws-fix-b" "fix" 'ready))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (equal (length (zettel-workspace-roster-tab-order)) 2))
       nil "both colliding rows to open a tab")
      (should (equal (zettel-workspace-roster-tab-order) '("fix·repo-a" "fix·repo-b"))))))

(ert-deftest zettel-workspace-itest-roster-current-matching-selected-tab-does-not-switch ()
  "`current' naming the ALREADY-SELECTED tab switches nothing, whatever
`zettel-workspace-host-last-selected-id' says.
Fanout §8: switch only when `current' differs from BOTH the selected
tab's ref id AND `zettel-workspace-host-last-selected-id' — matching either one
is enough to skip."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((switched nil)
            (zettel-workspace-host-last-selected-id "some-other-id"))
        (zettel-workspace--ws-put "itest-cur-eq" :project-dir (zettel-workspace-itest--fixture-dir "itest-cur-eq"))
        (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                   (lambda (ws &rest _) (push ws switched)))
                  ((symbol-function '+workspace-current-name)
                   (lambda () "itest-cur-eq")))
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-cur-eq" "itest-cur-eq" 'ready
                          '(current . ((current . t)))))
                   `(current . ((workspace . ((id . "itest-cur-eq")
                                              (dir . ,(zettel-workspace-itest--fixture-dir "itest-cur-eq"))))))))
          (zettel-workspace-itest-roster--await-view daemon)
          ;; Assert.
          (should (null switched)))))))

(ert-deftest zettel-workspace-itest-roster-roster-without-current-does-not-switch-or-error ()
  "A roster carrying no `current' at all switches nothing and logs no error.
sidebar.proto: \"UNSET when there is none\" — an absent selection is
legal, never a contract breach."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((switched nil))
        (zettel-workspace--ws-put "itest-nocur" :project-dir (zettel-workspace-itest--fixture-dir "itest-nocur"))
        (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                   (lambda (ws &rest _) (push ws switched))))
          ;; Act: `--roster' emits no `current' key at all unless overridden.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row "itest-nocur" "itest-nocur" 'ready))))
          (zettel-workspace-itest-roster--await-view daemon)
          ;; Assert.
          (should (null switched))
          (should-not (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error")))))))

(ert-deftest zettel-workspace-itest-roster-emacs-own-switch-sends-exactly-one-select-workspace ()
  "Emacs's own tab switch sends ONE SelectWorkspace even once the echo returns.
Fanout §14 scenario 10: \"Emacs's own switch → exactly one SelectWorkspace\"
— host.el's activation hook fires the real Select, and the roster's echo
of that very selection must not fire a second one."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((zettel-workspace-link--primary conn)
            (zettel-workspace-host-last-selected-id nil))
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "itest-ownswitch" "itest-ownswitch" 'ready))))
        (zettel-workspace-itest--wait-until
         (lambda () (zettel-workspace-host-ref "itest-ownswitch"))
         nil "the tab's host ref to attach")
        (zettel-workspace-itest-roster--with-real-select
          ;; Act: Emacs switches to the tab for real.
          (zettel-workspace--ws-switch "itest-ownswitch")
          (zettel-workspace-itest--await-call daemon "SelectWorkspace")
          ;; The daemon echoes the selection back on the roster.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-ownswitch" "itest-ownswitch" 'ready
                          '(current . ((current . t)))))
                   `(current . ((workspace . ((id . "itest-ownswitch")
                                              (dir . ,(zettel-workspace-itest--fixture-dir "itest-roster-itest-ownswitch"))))))))
          (zettel-workspace-itest-roster--await-view daemon)
          ;; Assert.
          (should (equal (length (zettel-workspace-itest--calls daemon "SelectWorkspace")) 1)))))))

(ert-deftest zettel-workspace-itest-roster-daemon-originated-switch-sends-no-select-back ()
  "Following the roster's `current' sends NO SelectWorkspace back.
A `current' drives a REAL `zettel-workspace--ws-switch', which (unstubbed) runs
host.el's activation hook; the daemon already holds that selection, and
an echo would race a newer request and take the frame back to it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((zettel-workspace-link--primary conn)
            (zettel-workspace-host-last-selected-id nil))
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "itest-r8loop" "itest-r8loop" 'ready))))
        (zettel-workspace-itest--wait-until
         (lambda () (zettel-workspace-host-ref "itest-r8loop"))
         nil "the tab's host ref to attach")
        (zettel-workspace-itest-roster--with-real-select
          ;; Act: the daemon names a `current' Emacs never asked for.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-r8loop" "itest-r8loop" 'ready
                          '(current . ((current . t)))))
                   `(current . ((workspace . ((id . "itest-r8loop")
                                              (dir . ,(zettel-workspace-itest--fixture-dir "itest-roster-itest-r8loop"))))))))
          (zettel-workspace-itest--wait-until
           (lambda () (equal zettel-workspace-itest-roster--current-ws "itest-r8loop"))
           nil "the frame to follow the roster's current")
          ;; The daemon pushes the same roster again.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-r8loop" "itest-r8loop" 'ready
                          '(current . ((current . t)))))
                   `(current . ((workspace . ((id . "itest-r8loop")
                                              (dir . ,(zettel-workspace-itest--fixture-dir "itest-roster-itest-r8loop"))))))))
          (zettel-workspace-itest-roster--await-view daemon)
          ;; Assert.
          (should (null (zettel-workspace-itest--calls daemon "SelectWorkspace"))))))))

;;;; ---- Validation: RosterRow and WorkspaceRoster non-optional fields ----

(ert-deftest zettel-workspace-itest-roster-row-missing-workspace-is-refused ()
  "A row with no `workspace' field at all is a contract breach: ERROR, dropped.
Fanout §0: a push missing a non-optional field is a validation-invariant
breach, exactly like an unset oneof."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row-missing
                      "missing-workspace-marker" "missing-workspace-marker" 'ready 'workspace))))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      (should (zettel-workspace-itest-roster--push-invalid-carries-raw
               daemon "missing-workspace-marker")))))

(ert-deftest zettel-workspace-itest-roster-row-missing-name-is-refused ()
  "A row with no `name' field at all is a contract breach: ERROR, dropped."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row-missing
                      "missing-name-marker" "missing-name-marker" 'ready 'name))))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      (should (zettel-workspace-itest-roster--push-invalid-carries-raw
               daemon "missing-name-marker")))))

(ert-deftest zettel-workspace-itest-roster-row-missing-current-is-refused ()
  "A row with no `current' field at all is a contract breach: ERROR, dropped."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row-missing
                      "missing-current-marker" "missing-current-marker" 'ready 'current))))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      (should (zettel-workspace-itest-roster--push-invalid-carries-raw
               daemon "missing-current-marker")))))

(ert-deftest zettel-workspace-itest-roster-row-missing-finished-is-refused ()
  "A row with no `finished' field at all is a contract breach: ERROR, dropped."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row-missing
                      "missing-finished-marker" "missing-finished-marker" 'ready 'finished))))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      (should (zettel-workspace-itest-roster--push-invalid-carries-raw
               daemon "missing-finished-marker")))))

(ert-deftest zettel-workspace-itest-roster-roster-missing-repository-is-refused ()
  "A `WorkspaceRoster' with no `repository' field at all: ERROR, dropped.
Fanout §0: a message missing a non-optional field is a contract breach,
never a silently-empty view."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster-missing
               (list (zettel-workspace-itest-roster--row
                      "ws-no-repository-marker" "ws-no-repository-marker" 'ready))
               'repository))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      ;; The raw-context needle is the Recently Merged section's header, NOT the
      ;; row's marker: the rows live inside `repository', so deleting that
      ;; field deletes them with it and no row text is on the wire at all.
      ;; What is left of the roster is what the raw context must still carry.
      (should (zettel-workspace-itest-roster--push-invalid-carries-raw
               daemon "merge queue")))))

(ert-deftest zettel-workspace-itest-roster-a-first-push-without-recently-merged-is-refused ()
  "A subscription's first push missing the Recently Merged stream: ERROR, refused
whole, no tab opened."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster-missing
               (list (zettel-workspace-itest-roster--row
                      "ws-no-merged-marker" "ws-no-merged-marker" 'ready))
               'recentlyMerged))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.roster.push" "error")
      (should (equal (list zettel-workspace-roster-view (zettel-workspace--ws-by-ref-id "ws-no-merged-marker"))
                     '(nil nil))))))

;;;; ---- Scenario 11: the finish edge ----

(ert-deftest zettel-workspace-itest-roster-running-to-settled-fires-the-finish-edge ()
  "thinking → done is THE FINISH EDGE, and it fires once.
All three Emacs-local reactions ride this transition: the unfocused
banner, the cross-workspace echo and the magit refresh."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((finished nil))
        (zettel-workspace--ws-put "itest-fin" :project-dir (zettel-workspace-itest--fixture-dir "itest-fin"))
        (add-hook 'zettel-workspace-roster-finish-functions
                  (lambda (ws) (push ws finished)))
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "itest-fin" "itest-fin" 'thinking))))
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-status-tab-state "itest-fin") :thinking))
         nil "the running state")
        ;; Act.
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "itest-fin" "itest-fin" 'done))))
        ;; Assert.
        (zettel-workspace-itest--wait-until (lambda () finished) nil "the finish edge")
        (should (equal finished (list "itest-fin")))))))

(ert-deftest zettel-workspace-itest-roster-finish-edge-fires-once-per-transition ()
  "A repeated settled push does NOT re-fire the finish edge.
The edge is the TRANSITION, not the state: pushing the same view again is
a no-change push and must produce no reaction."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((count 0))
        (zettel-workspace--ws-put "itest-fin1" :project-dir (zettel-workspace-itest--fixture-dir "itest-fin1"))
        (add-hook 'zettel-workspace-roster-finish-functions
                  (lambda (_ws) (setq count (1+ count))))
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "itest-fin1" "itest-fin1" 'thinking))))
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-status-tab-state "itest-fin1") :thinking))
         nil "the running state")
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "itest-fin1" "itest-fin1" 'ready))))
        (zettel-workspace-itest--wait-until (lambda () (> count 0)) nil "the finish edge")
        ;; Act.
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "itest-fin1" "itest-fin1" 'ready))))
        (zettel-workspace-itest-roster--await-view daemon)
        ;; Assert.
        (should (equal count 1))))))

(ert-deftest zettel-workspace-itest-roster-running-to-running-does-not-fire ()
  "permission → thinking is running-to-running: no finish edge.
RUNNING is {submitting thinking clearing compacting permission}; a move
inside that set is not a finish."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((count 0))
        (zettel-workspace--ws-put "itest-fin2" :project-dir (zettel-workspace-itest--fixture-dir "itest-fin2"))
        (add-hook 'zettel-workspace-roster-finish-functions
                  (lambda (_ws) (setq count (1+ count))))
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row
                        "itest-fin2" "itest-fin2" 'permission))))
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-status-tab-state "itest-fin2") :permission))
         nil "the permission state")
        ;; Act.
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row
                        "itest-fin2" "itest-fin2" 'thinking))))
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-status-tab-state "itest-fin2") :thinking))
         nil "the thinking state")
        ;; Assert.
        (should (equal count 0))))))

(ert-deftest zettel-workspace-itest-roster-idle-async-is-a-settled-state ()
  "thinking → idle_async IS a finish: the turn ended, work continues.
SETTLED is {ready done interrupted idle-async} — detached work running is
not the turn running."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((finished nil))
        (zettel-workspace--ws-put "itest-fin3" :project-dir (zettel-workspace-itest--fixture-dir "itest-fin3"))
        (add-hook 'zettel-workspace-roster-finish-functions
                  (lambda (ws) (push ws finished)))
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "itest-fin3" "itest-fin3" 'thinking))))
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-status-tab-state "itest-fin3") :thinking))
         nil "the running state")
        ;; Act.
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row
                        "itest-fin3" "itest-fin3" 'idleAsync))))
        ;; Assert.
        (zettel-workspace-itest--wait-until (lambda () finished) nil "the finish edge")
        (should (equal finished (list "itest-fin3")))))))

(ert-deftest zettel-workspace-itest-roster-finish-edge-fires-for-every-running-source-and-the-interrupted-target ()
  "Every RUNNING source finishes into a SETTLED target, table-driven.
Fanout §8: RUNNING = {submitting thinking clearing compacting permission},
SETTLED = {ready done interrupted idle-async}; thinking->done/ready/
idle_async are pinned elsewhere, so this covers the remaining sources
\(submitting, clearing, compacting, permission\) and the `interrupted'
target."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (dolist (case '((submitting . done) (clearing . done) (compacting . done)
                      (permission . done) (thinking . interrupted)))
        (let* ((source (car case))
               (target (cdr case))
               (ws (format "itest-fe-%s-%s" source target))
               (finished nil))
          (zettel-workspace--ws-put ws :project-dir (zettel-workspace-itest--fixture-dir ws))
          (add-hook 'zettel-workspace-roster-finish-functions
                    (let ((ws ws)) (lambda (w) (when (equal w ws) (push w finished)))))
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row ws ws source))))
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace-status-tab-state ws)) nil
           (format "the %s running state" source))
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row ws ws target))))
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda () finished) nil (format "the %s -> %s finish edge" source target))
          (should (equal finished (list ws))))))))

(ert-deftest zettel-workspace-itest-roster-settled-to-settled-does-not-fire ()
  "ready -> done is settled-to-settled: no finish edge fires.
Fanout §8 (\"once per edge\"): only a RUNNING -> SETTLED move is a finish;
a move within SETTLED never is."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((count 0))
        (zettel-workspace--ws-put "itest-settled-settled" :project-dir (zettel-workspace-itest--fixture-dir "itest-settled-settled"))
        (add-hook 'zettel-workspace-roster-finish-functions
                  (lambda (_ws) (setq count (1+ count))))
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row
                        "itest-settled-settled" "itest-settled-settled" 'ready))))
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-status-tab-state "itest-settled-settled") :ready))
         nil "the ready state")
        ;; Act.
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row
                        "itest-settled-settled" "itest-settled-settled" 'done))))
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-status-tab-state "itest-settled-settled") :done))
         nil "the done state")
        ;; Assert.
        (should (equal count 0))))))

(ert-deftest zettel-workspace-itest-roster-first-sighting-already-settled-does-not-fire ()
  "A row first pushed already SETTLED fires no finish edge.
Fanout §8 (\"once per edge\"): a first sighting (no previous status) is
not a transition, whatever the arriving state is."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((finished nil))
        (zettel-workspace--ws-put "itest-first-settled" :project-dir (zettel-workspace-itest--fixture-dir "itest-first-settled"))
        (add-hook 'zettel-workspace-roster-finish-functions
                  (lambda (ws) (push ws finished)))
        ;; Act: the very first push already carries a SETTLED status.
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row
                        "itest-first-settled" "itest-first-settled" 'ready))))
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-status-tab-state "itest-first-settled") :ready))
         nil "the ready state")
        (zettel-workspace-itest-roster--await-view daemon)
        ;; Assert.
        (should (null finished))))))

(ert-deftest zettel-workspace-itest-roster-finish-edge-echoes-a-message-when-not-selected ()
  "Reaction (2): the cross-workspace echo message fires when WS is not selected.
Fanout §8: \"cross-workspace echo `message' when WS is not the selected
tab\" — `zettel-workspace-roster-echo-finished' is a no-op for the selected
tab; if the guard or the text broke, an unselected workspace would finish
silently."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; The fixture blanks the finish hook; this scenario's subject IS the
      ;; production consumer's reaction, so it puts that one consumer back.
      (let ((zettel-workspace-roster-finish-functions
             (list #'zettel-workspace-roster-echo-finished)))
      (zettel-workspace--ws-put "itest-fin-echo" :project-dir (zettel-workspace-itest--fixture-dir "itest-fin-echo"))
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-fin-echo" "itest-fin-echo" 'thinking))))
      (zettel-workspace-itest--wait-until
       (lambda () (eq (zettel-workspace-status-tab-state "itest-fin-echo") :thinking))
       nil "the running state")
      ;; THE ECHO IS OBSERVED AT THE `message' CALL, not in the echo area:
      ;; `current-message' is unconditionally nil under `-batch', where there
      ;; is no echo area to hold one, so reading it back could never see this
      ;; reaction however well it worked.
      (let ((echoed nil))
        (cl-letf* ((real (symbol-function 'message))
                   ((symbol-function 'message)
                    (lambda (format-string &rest args)
                      (let ((text (and format-string (apply #'format format-string args))))
                        (when text (push text echoed))
                        (apply real format-string args)))))
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row "itest-fin-echo" "itest-fin-echo" 'done))))
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda () (member "Agent finished in workspace: itest-fin-echo" echoed))
           nil "the cross-workspace echo message")
          (should (member "Agent finished in workspace: itest-fin-echo" echoed))))))))

(ert-deftest zettel-workspace-itest-roster-finish-edge-refreshes-magit-for-the-workspaces-dir ()
  "Reaction (3): the finish edge refreshes magit-status for WS's directory.
Fanout §8: \"magit-status refresh for the dir\" —
`zettel-workspace-roster-refresh-magit' must pass the WORKSPACE'S dir, not a
stale or global one."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; The fixture blanks the finish hook; the magit refresh IS this
      ;; scenario's subject, so the production consumer goes back on alone.
      (let ((refreshed nil)
            (zettel-workspace-roster-finish-functions
             (list #'zettel-workspace-roster-refresh-magit)))
        (cl-letf (((symbol-function 'zettel-workspace--refresh-magit-status-for-dir)
                   (lambda (dir &optional _ws) (push dir refreshed))))
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-fin-magit" "itest-fin-magit" 'thinking))))
          (zettel-workspace-itest--wait-until
           (lambda () (eq (zettel-workspace-status-tab-state "itest-fin-magit") :thinking))
           nil "the running state")
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-fin-magit" "itest-fin-magit" 'done))))
          ;; Assert.
          (zettel-workspace-itest--wait-until (lambda () refreshed) nil "the magit refresh")
          (should (member (zettel-workspace-itest--fixture-dir "roster-itest-fin-magit") refreshed)))))))

;;;; ---- Paint: badges and glyphs through the render path ----

(ert-deftest zettel-workspace-itest-roster-priority-badge-draws-before-the-name ()
  "A row name's priority icon draws BEFORE the name in the tab-bar badge run.
The icon rides the name's prefix (`RosterRowName.prefix', a
`WorkspaceNamePrefix' whose `priority' arm is the level), whose label is
the text under the picture."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-badge" "itest-badge" 'ready
                      '(name . ((text . "itest-badge")
                                (prefix . ((priority . ((p1 . ())))))))))))
      (zettel-workspace-itest--wait-until
       (lambda ()
         (and (zettel-workspace--ws-known-p "itest-badge")
              (eq (zettel-workspace-status-tab-state "itest-badge") :ready)))
       nil "the row to resolve")
      ;; Assert.
      (should (string-prefix-p
               "P1" (zettel-workspace--tab-badge-str "itest-badge" (zettel-workspace-status-tab-state
                                                              "itest-badge")))))))

(ert-deftest zettel-workspace-itest-roster-inactive-arm-draws-no-glyph ()
  "The `inactive' arm draws no glyph, read through
`zettel-workspace-status-tab-state'.
An incidentally inactive workspace is grey with nothing to report (owner
ruling, 2026-10-13)."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-glyph-inactive" "itest-glyph-inactive" 'inactive))))
      (zettel-workspace-itest--wait-until
       (lambda ()
         (and (zettel-workspace--ws-known-p "itest-glyph-inactive")
              (eq (zettel-workspace-status-tab-state "itest-glyph-inactive") :inactive)))
       nil "the inactive state")
      ;; Assert.
      (should (null (zettel-workspace-status-tab-glyph
                     "itest-glyph-inactive"
                     (zettel-workspace-status-tab-state "itest-glyph-inactive")))))))

(ert-deftest zettel-workspace-itest-roster-merge-failed-arm-draws-its-glyph ()
  "The `merge_failed' arm draws the merge glyph through the render path.
A failed merge is a green tab whose merge glyph is inked red (owner
ruling, 2026-10-13), so the tab says both that the workspace is back with
the user and that what there is to see is a failed merge."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-glyph-failed" "itest-glyph-failed" 'mergeFailed))))
      (zettel-workspace-itest--wait-until
       (lambda ()
         (and (zettel-workspace--ws-known-p "itest-glyph-failed")
              (eq (zettel-workspace-status-tab-state "itest-glyph-failed") :merge-failed)))
       nil "the merge-failed state")
      ;; Assert.
      (should (equal (zettel-workspace-status-tab-glyph
                      "itest-glyph-failed"
                      (zettel-workspace-status-tab-state "itest-glyph-failed"))
                     (alist-get :merge-failed zettel-workspace-status-merge-glyphs))))))

(ert-deftest zettel-workspace-itest-roster-one-shot-row-draws-its-mark-while-it-works ()
  "A one-shot row draws 🎯 through the render path while it works, and its
arm's own mark once it stops (owner ruling, 2026-10-13)."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-one-shot" "itest-one-shot" 'thinking
                      '(oneShot . ())))))
      (zettel-workspace-itest--wait-until
       (lambda () (eq (zettel-workspace-status-tab-state "itest-one-shot") :thinking))
       nil "the working one-shot")
      (should (equal (zettel-workspace-status-tab-glyph
                      "itest-one-shot" (zettel-workspace-status-tab-state "itest-one-shot"))
                     zettel-workspace-status-one-shot-glyph))
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-one-shot" "itest-one-shot" 'done
                      '(oneShot . ())))))
      (zettel-workspace-itest--wait-until
       (lambda () (eq (zettel-workspace-status-tab-state "itest-one-shot") :done))
       nil "the one-shot's turn end")
      ;; Assert.
      (should (null (zettel-workspace-status-tab-glyph
                     "itest-one-shot" (zettel-workspace-status-tab-state "itest-one-shot")))))))

(ert-deftest zettel-workspace-itest-roster-logs-the-roster-stream-open ()
  "The roster subscription is logged through the canonical ladder."
  ;; Arrange / Act.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.stream-open" "info")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.stream-open" "info")))))

;;;; ---- Audit-2 additions (R-SUITE-2) ----
;;
;; Findings 17-23 of docs/overhaul/reports/elisp-suite-audit-2.md.  Kept in
;; their own section so they merge cleanly beside concurrent edits above.

(declare-function zettel-workspace-wire-decode-watch-workspace-roster-response "wire-roster")
(declare-function zettel-workspace--emacs-focused-p "notifications")
(declare-function zettel-workspace--ws-get "workspace")

;; audit-2 #17
(ert-deftest zettel-workspace-itest-roster-row-that-left-the-roster-is-torn-down ()
  "A row that VANISHES from the roster loses its tab.
E5: \"nuked rows leave the roster\" — they are not marked `closed', they
are simply gone.  R8: \"Tabs derive from `closed = false' rows\", and
roster.el's reconcile \"tears down every roster-owned tab whose row is
gone\".  A client that only reacted to `closed' would keep a tab for a
workspace that no longer exists anywhere."
  ;; Arrange: two rows, both open.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-stay" "itest-stay" 'ready)
                     (zettel-workspace-itest-roster--row "itest-gone" "itest-gone" 'ready))))
      (zettel-workspace-itest--wait-until
       (lambda () (and (zettel-workspace--ws-by-ref-id "itest-stay")
                       (zettel-workspace--ws-by-ref-id "itest-gone")))
       nil "both rows' tabs to be opened")
      ;; Act: the second row is nuked — it leaves the roster entirely.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-stay" "itest-stay" 'ready))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (not (zettel-workspace--ws-by-ref-id "itest-gone")))
       nil "the vanished row's tab to be torn down")
      (should (null (zettel-workspace--ws-by-ref-id "itest-gone")))
      (should (equal (zettel-workspace--ws-by-ref-id "itest-stay") "itest-stay")))))

;; audit-2 #18
(ert-deftest zettel-workspace-itest-roster-tab-carries-the-rows-own-ref ()
  "A tab is created with the ROW'S ref: its `:dir' is the ref's dir.
fanout §8: \"workspace.el creates it with `:ref', `:dir' = ref.dir,
`:name'\".  A path is never an identity, and a tab whose dir was derived
anywhere but from the ref would send every later per-workspace rpc at the
wrong directory.  `:project-dir' is asserted beside `:dir' because it is
the identity key the rest of the system reads -- the durable log sink,
history, the composer's attachment root, panels and magit all key on it.

The ref is read off the WORKSPACE, which is the seam §8 gives tab creation
(\"workspace.el creates it with `:ref', `:dir' = ref.dir, `:name'\").
host.el's own registry is not it: this fixture opens a bare conn and never
makes it the link primary, so `zettel-workspace-roster--subscribe-host'
correctly
skips, and host.el is handed no ref to hold."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-ref" "itest-ref" 'ready))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace--ws-by-ref-id "itest-ref"))
       nil "the row's tab to be opened")
      (let ((ws (zettel-workspace--ws-by-ref-id "itest-ref")))
        (should (equal (zettel-workspace--ws-get ws :project-dir) (zettel-workspace-itest--fixture-dir "roster-itest-ref")))
        (should (equal (zettel-workspace--ws-get ws :dir) (zettel-workspace-itest--fixture-dir "roster-itest-ref")))
        (should (equal (plist-get (zettel-workspace--ws-get ws :ref) :id) "itest-ref"))
        (should (equal (plist-get (zettel-workspace--ws-get ws :ref) :dir)
                       (zettel-workspace-itest--fixture-dir "roster-itest-ref")))))))

;; audit-2 #19
(ert-deftest zettel-workspace-itest-roster-finish-reactions-are-globally-registered ()
  "The two finish-edge reactions are registered at LOAD time, globally.
Every other finish-edge test binds `zettel-workspace-roster-finish-functions'
to exactly the consumer it exercises, so a production that dropped its
`add-hook' would pass all of them.  The GLOBAL value is the only place
the wiring itself is observable.  A deferred prompt is NOT a third: the
daemon holds it and runs it as its own turn (owner ruling, 2026-09-28),
so nothing on this edge releases one (test-prompt-queue.el pins that)."
  ;; Arrange / Act / Assert.
  (let ((registered (default-value 'zettel-workspace-roster-finish-functions)))
    (should-not (memq 'zettel-workspace-roster-notify-finished registered))
    (should (memq #'zettel-workspace-roster-echo-finished registered))
    (should (memq #'zettel-workspace-roster-refresh-magit registered))))

;; audit-2 #19
(ert-deftest zettel-workspace-itest-roster-attention-sync-is-globally-registered ()
  "`zettel-workspace-status-sync-attention' is registered on the update hook.
The attention marker is redrawn from every roster push; the reaction is
installed once at load time (status.el), and every attention test in this
suite re-installs it, so nothing else would notice its loss."
  ;; Arrange / Act / Assert.
  (should (memq #'zettel-workspace-status-sync-attention
                (default-value 'zettel-workspace-roster-update-functions))))

;; audit-2 #20
(ert-deftest zettel-workspace-itest-roster-closed-teardown-is-idempotent ()
  "Tearing a `closed' row down twice tears it down ONCE.
fanout §8: \"`closed' true → ensure no tab (teardown is idempotent)\".
The daemon re-pushes the whole roster on every change, so a closed row is
seen again and again — a teardown that ran per sighting would log and act
repeatedly against a tab that is already gone."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-idem" "itest-idem" 'ready))))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace--ws-by-ref-id "itest-idem"))
       nil "the open row's tab")
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-idem" "itest-idem" 'merged
                      '(finished . ((finished . t)))))))
      (zettel-workspace-itest--await-log daemon "elisp.roster.tab-teardown")
      ;; Act: the same closed row is pushed again, plus a fresh open row so
      ;; the second push's application is observable.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-idem" "itest-idem" 'merged
                      '(finished . ((finished . t))))
                     (zettel-workspace-itest-roster--row
                      "itest-idem-2" "itest-idem-2" 'ready))))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace--ws-by-ref-id "itest-idem-2"))
       nil "the second push to be applied")
      ;; Assert: one teardown in total, and no error anywhere.
      (should (equal 1 (length (zettel-workspace-itest--log-entries
                                daemon "elisp.roster.tab-teardown"))))
      (should (null (zettel-workspace-itest--log-entries daemon "elisp.roster.push" "error"))))))

;; audit-2 #21
(ert-deftest zettel-workspace-itest-roster-current-naming-a-closed-row-does-not-switch ()
  "A `current' naming a row that is `closed' switches nothing.
frontend/v1/sidebar.proto: `current' is \"the last SelectWorkspace the
daemon received\", which can LAG a close.  There is no tab to switch to —
switching would call `zettel-workspace--ws-switch' on a workspace that was just
torn down — and a lagging pointer is not a contract breach either, so
nothing is dropped as invalid."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((switched nil)
            (zettel-workspace-host-last-selected-id nil))
        (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                   (lambda (ws &rest _) (push ws switched))))
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-lag" "itest-lag" 'merged
                          '(finished . ((finished . t)))
                          '(current . ((current . t))))
                         (zettel-workspace-itest-roster--row
                          "itest-live" "itest-live" 'ready))
                   `(current . ((workspace . ((id . "itest-lag")
                                              (dir . ,(zettel-workspace-itest--fixture-dir "itest-roster-itest-lag"))))))))
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace--ws-by-ref-id "itest-live"))
           nil "the push to be applied")
          ;; Assert.
          (should (null switched))
          (should (null (zettel-workspace-itest--log-entries
                         daemon "elisp.rpc.push-invalid" "error"))))))))

;; audit-2 #21
(ert-deftest zettel-workspace-itest-roster-current-naming-an-absent-row-does-not-switch ()
  "A `current' naming a row that is not on the roster at all switches nothing.
A nuked workspace leaves the roster while the daemon's `current' pointer
still names it; the same lag, reached by the other way a row disappears."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((switched nil)
            (zettel-workspace-host-last-selected-id nil))
        (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                   (lambda (ws &rest _) (push ws switched))))
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row
                          "itest-present" "itest-present" 'ready))
                   `(current . ((workspace . ((id . "itest-vanished")
                                              (dir . ,(zettel-workspace-itest--fixture-dir "itest-roster-itest-vanished"))))))))
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace--ws-by-ref-id "itest-present"))
           nil "the push to be applied")
          ;; Assert.
          (should (null switched))
          (should (null (zettel-workspace-itest--log-entries
                         daemon "elisp.rpc.push-invalid" "error"))))))))

;; audit-2 #22
(ert-deftest zettel-workspace-itest-roster-two-status-arms-set-is-a-breach ()
  "A row whose status oneof has TWO arms set is a contract breach.
fanout §14 scenario 9 lists it explicitly; only the UNSET and the UNKNOWN
arm are covered above.  protojson cannot put two arms of one oneof on the
wire, so the fake refuses it before the transport and the DECODER is
pinned directly."
  ;; Arrange / Act / Assert.
  (should-error
   (zettel-workspace-wire-decode-watch-workspace-roster-response
    `((streams
       . ((revision . "1")
          (change . ((baseRevision . "0")))
          (rows
           . [((workspace . ((workspace . ((id . "ws-x")
                                           (dir . ,(zettel-workspace-itest--fixture-dir "ws-x"))))))
               (name . ((text . "ws-x")))
               (ready . nil)
               (thinking . nil)
               (current . ((current . :false)))
               (when . ((noTurnRunning . ())))
               (detail . nil)
               (finished . ((finished . :false))))])))))
   :type 'zettel-workspace-wire-error))

(defun zettel-workspace-itest-roster--host-live (composer)
  "Return a minimal valid live `HostWorkspace' alist with COMPOSER's arm set.
Every non-optional field of the live arm is populated, mirroring
`test-integration-host.el''s own fixture, so a push through this exercises
the composer gate alone."
  `((existing . ((id . ((value . "host-session-1")))
                 (live . ((generation . ((value . "gen-1")))
                          (shimAttached . t)
                          (claude . ((sessionId . "vendor-1")
                                     (configDir . "/home/itest/.claude")))
                          (backfill . ((done . ())))
                          (,composer . ())))))
    (naming . ()) (composerEntries . ())))

(defun zettel-workspace-itest-roster--push-snapshot (daemon roster)
  "Push ROSTER on DAEMON's roster stream as a SNAPSHOT.
Stored and replayed to the next subscriber, which is how a reconnect's
re-pull is staged without driving the real link/reconnect machinery that
test-integration-link.el owns."
  (zettel-workspace-itest--push daemon "roster" `((streams . ,(zettel-workspace-itest--streams roster))) nil t))

;; audit-3 #33
(ert-deftest zettel-workspace-itest-roster-rename-re-keys-the-host-entry ()
  "RULING: a renamed tab's host entry moves to the NEW name, never stays keyed to
OLD.
`zettel-workspace-roster--rename-tab' re-keys the host state
(`zettel-workspace-host-rename') in the same breath as the workspace table and
the persp -- fanout §8 \"a rename of the row renames the tab\" + §7 host
state keyed by WS-NAME + §9 REF via `zettel-workspace-host-ref' (nil ->
`user-error' at every verb and the composer).  A daemon rename
(zettel.v1.SetWorkspaceName) reaches Emacs this way."
  ;; Arrange: a primary link, so the open tab starts a REAL host subscription.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((zettel-workspace-link--primary conn))
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "itest-rekey" "old" 'ready))))
        (zettel-workspace-itest--wait-until
         (lambda () (zettel-workspace-host-ref "old")) nil "the old tab's host ref to attach")
        (let ((ref (zettel-workspace-host-ref "old")))
          ;; Act.
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row "itest-rekey" "new" 'ready))))
          (zettel-workspace-itest--wait-until
           (lambda () (equal (zettel-workspace--ws-by-ref-id "itest-rekey") "new"))
           nil "the renamed row's tab")
          ;; Assert: the ref moved to the new name and the old key is gone.
          (should (equal (zettel-workspace-host-ref "new") ref))
          (should (null (zettel-workspace-host-ref "old")))
          (should (not (member "old" (zettel-workspace--live-ws-names))))
          (should (equal (zettel-workspace-roster-tab-order) '("new")))
          ;; A following host push for the SAME id must update the NEW
          ;; name's composer gate — not a name nothing reads any more.
          (zettel-workspace-itest--push
           daemon "host" `((host . ,(zettel-workspace-itest-roster--host-live 'open)))
           "itest-rekey")
          (zettel-workspace-itest--wait-until
           (lambda () (eq (zettel-workspace-host-composer-gate "new") :open))
           nil "the renamed tab's composer gate to update")
          (should (eq (zettel-workspace-host-composer-gate "new") :open)))))))

(ert-deftest zettel-workspace-itest-roster-rename-onto-a-tombstoned-name-purges-it-and-renames-whole ()
  "A rename onto a name a closed workspace's tombstone holds purges the tombstone.
Superseded ruling (owner, 2026-11-15): audit-3 #33 refused such a rename,
which left the tab on its old name while the sidebar and the CLI used the
new one.  The daemon frees a name once its workspace is closed for good, so
the tombstone is stale: the roster purges it at INFO and the rename lands
whole, never half-applied, and never as an invalid push."
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Arrange: two open rows, then tombstone one by closing it.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-collide-live" "live" 'ready)
                     (zettel-workspace-itest-roster--row "itest-collide-dead" "dead" 'ready))))
      (zettel-workspace-itest--wait-until
       (lambda () (and (zettel-workspace--ws-by-ref-id "itest-collide-live")
                       (zettel-workspace--ws-by-ref-id "itest-collide-dead")))
       nil "both rows' tabs")
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-collide-live" "live" 'ready)
                     (zettel-workspace-itest-roster--row
                      "itest-collide-dead" "dead" 'merged '(finished . ((finished . t)))))))
      (zettel-workspace-itest--wait-until
       (lambda () (not (zettel-workspace--ws-by-ref-id "itest-collide-dead")))
       nil "the dead row's tab to be torn down")
      ;; Act: rename the live row onto the now-tombstoned name.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-collide-live" "dead" 'ready))))
      ;; Assert: purged at INFO, renamed whole, nothing refused or invalid.
      (zettel-workspace-itest--await-log daemon "elisp.roster.tombstone-purged" "info")
      (zettel-workspace-itest--wait-until
       (lambda () (equal (zettel-workspace--ws-by-ref-id "itest-collide-live") "dead"))
       nil "the live row's tab under its new name")
      (should-not (zettel-workspace-itest--logged-p daemon "elisp.roster.tab-rename-refused" "error"))
      (should-not (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error")))))

;; audit-3 #34
(ert-deftest zettel-workspace-itest-roster-when-turn-running-started-at-ms-decodes-from-a-decimal-string ()
  "`when.turnRunning.startedAtMs' rides the wire as a STRING and still decodes.
fanout §2: Go emits int64 as a decimal string; a decoder mis-typing
`atMs' as a bare number would refuse every real push while a fixture
that always sends unset `when' stays green."
  ;; Arrange / Act.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-when-ac" "itest-when-ac" 'ready
                      '(when . ((turnRunning . ((startedAtMs . "1700000000000")))))))))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-roster-row-for-ws "itest-when-ac")) nil "the row to be indexed")
      ;; Assert.
      (should-not (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      (let ((when-value (plist-get (zettel-workspace-roster-row-for-ws "itest-when-ac") :when)))
        (should (eq (plist-get when-value :arm) :turn-running))
        (should (= (plist-get (plist-get when-value :value) :started-at-ms) 1700000000000))))))

;; audit-3 #34
(ert-deftest zettel-workspace-itest-roster-when-merged-at-ms-decodes-from-a-decimal-string ()
  "`when.merged.atMs' rides the wire as a STRING and still decodes.
The `merged' arm of the same oneof, pinned separately from `turnRunning'."
  ;; Arrange / Act.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-when-mg" "itest-when-mg" 'ready
                      '(when . ((merged . ((atMs . "1700000005000")))))))))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-roster-row-for-ws "itest-when-mg")) nil "the row to be indexed")
      ;; Assert.
      (should-not (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      (let ((when-value (plist-get (zettel-workspace-roster-row-for-ws "itest-when-mg") :when)))
        (should (eq (plist-get when-value :arm) :merged))
        (should (= (plist-get (plist-get when-value :value) :at-ms) 1700000005000))))))

;; audit-3 #34
(ert-deftest zettel-workspace-itest-roster-detail-s-three-lines-all-ride-a-push ()
  "All three `detail' lines — branch, parentBranch, summary — ride one push.
fanout §5: \"detail with presence-optional lines\" — every fixture row
above sends an empty `detail', so a decoder mis-typing any one line would
refuse every real push while the suite stayed green."
  ;; Arrange / Act.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-detail" "itest-detail" 'ready
                      '(detail . ((branch . ((name . "feature-x")))
                                  (parentBranch . ((name . "main")))
                                  (summary . ((text . "running the tests")))))))))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-roster-row-for-ws "itest-detail")) nil "the row to be indexed")
      ;; Assert.
      (should-not (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      (let ((detail (plist-get (zettel-workspace-roster-row-for-ws "itest-detail") :detail)))
        (should (equal (plist-get (plist-get detail :branch) :name) "feature-x"))
        (should (equal (plist-get (plist-get detail :parent-branch) :name) "main"))
        (should (equal (plist-get (plist-get detail :summary) :text) "running the tests"))))))

;; audit-3 #35
(ert-deftest zettel-workspace-itest-roster-a-clean-stream-end-is-a-loud-error-the-view-is-kept-and-a-fresh-subscribe-stands ()
  "The roster stream ending CLEANLY (a bare end frame) is a loud ERROR.
fanout §3; roster.el's `elisp.roster.stream-close' ERROR path — audit-2
pinned this for the daemon (#2) and host (#12) streams only, never the
roster's own GLOBAL stream.  The last view is KEPT and a fresh subscribe
stands a fresh subscriber."
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-end-clean" "itest-end-clean" 'ready))))
      (zettel-workspace-itest-roster--await-view daemon)
      (let ((kept zettel-workspace-roster-view))
        ;; Act.
        (zettel-workspace-itest--end daemon "roster")
        ;; Assert.
        (zettel-workspace-itest--await-log daemon "elisp.roster.stream-close" "error")
        (should (equal zettel-workspace-roster-view kept))
        (zettel-workspace-roster-subscribe conn)
        (zettel-workspace-itest--await-subscriber daemon "roster")
        (should (equal 1 (length (zettel-workspace-itest--subscribers daemon "roster"))))))))

(ert-deftest zettel-workspace-itest-roster-a-clean-end-after-the-planned-ending-is-info ()
  "A clean end after the daemon's planned ending is a stand-down at INFO.
The daemon's last frame (`DaemonStreamEnding') says the end is PLANNED, so
roster.el writes no ERROR and keeps the last view."
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-end-planned" "itest-end-planned" 'ready))))
      (zettel-workspace-itest-roster--await-view daemon)
      (let ((kept zettel-workspace-roster-view))
        ;; Act.
        (zettel-workspace-itest--push daemon "roster" '((ending . ())))
        (zettel-workspace-itest--await-log daemon "elisp.roster.stream-ending" "info")
        (zettel-workspace-itest--end daemon "roster")
        ;; Assert.
        (zettel-workspace-itest--await-log daemon "elisp.roster.stream-close: reason=planned-ending" "info")
        (should-not (zettel-workspace-itest--logged-p daemon "elisp.roster.stream-close" "error"))
        (should (equal zettel-workspace-roster-view kept))))))

;; audit-3 #35
(ert-deftest zettel-workspace-itest-roster-an-aborted-stream-is-a-loud-error-the-view-is-kept-and-a-fresh-subscribe-stands ()
  "The roster stream ABORTING (no end frame at all) is a loud ERROR too.
The other producer-side end fanout §3 names: a dropped TCP connection with
no terminal envelope, which reaches roster.el's own catch-all branch
rather than the `:ended' one."
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-end-abort" "itest-end-abort" 'ready))))
      (zettel-workspace-itest-roster--await-view daemon)
      (let ((kept zettel-workspace-roster-view))
        ;; Act.
        (zettel-workspace-itest--end daemon "roster" nil nil t)
        ;; Assert.
        (zettel-workspace-itest--await-log daemon "elisp.roster.stream-close" "error")
        (should (equal zettel-workspace-roster-view kept))
        (zettel-workspace-roster-subscribe conn)
        (zettel-workspace-itest--await-subscriber daemon "roster")
        (should (equal 1 (length (zettel-workspace-itest--subscribers daemon "roster"))))))))

;; audit-3 #36
(ert-deftest zettel-workspace-itest-roster-closed-then-reopened-row-opens-once-and-a-repeat-adds-no-third ()
  "A row cycling open -> closed -> open re-opens exactly ONCE; a repeat adds none.
fanout §8 \"closed false -> ensure a tab exists\"; `--ws-del' tombstones and
`--open-tab' writes through `--ws-put', so a reopen after teardown must
open again rather than silently resurrecting the tombstone."
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act: open.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-reopen" "itest-reopen" 'ready))))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace--ws-by-ref-id "itest-reopen")) nil "the first open")
      ;; Act: close.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-reopen" "itest-reopen" 'merged '(finished . ((finished . t)))))))
      (zettel-workspace-itest--wait-until
       (lambda () (not (zettel-workspace--ws-by-ref-id "itest-reopen"))) nil "the teardown")
      ;; Act: reopen the SAME id.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-reopen" "itest-reopen" 'ready))))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace--ws-by-ref-id "itest-reopen")) nil "the reopen")
      ;; Assert: a LIVE name and exactly two `tab-open' records.
      (should (equal (zettel-workspace--ws-by-ref-id "itest-reopen") "itest-reopen"))
      (should (equal 2 (length (zettel-workspace-itest--log-entries daemon "elisp.roster.tab-open"))))
      ;; Act: the identical open push again.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-reopen" "itest-reopen" 'ready))))
      (zettel-workspace-itest-roster--await-view daemon)
      ;; Assert: no third `tab-open'.
      (should (equal 2 (length (zettel-workspace-itest--log-entries daemon "elisp.roster.tab-open")))))))

;; audit-3 #37
(ert-deftest zettel-workspace-itest-roster-a-replayed-snapshot-after-a-reconnect-touches-no-tab ()
  "The SAME rows replayed as a SNAPSHOT after a reconnect touch no tab.
elisp.md \"a reconnect re-opens and re-pulls\": a re-pull that changes
nothing must reconcile as `tab-kept' throughout — never a fresh
`tab-open' and never a `tab-teardown' — and the tab order is unchanged."
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((roster (zettel-workspace-itest-roster--roster
                     (list (zettel-workspace-itest-roster--row "itest-reconn-a" "itest-reconn-a" 'ready)
                           (zettel-workspace-itest-roster--row "itest-reconn-b" "itest-reconn-b" 'ready)))))
        (zettel-workspace-itest-roster--push daemon roster)
        (zettel-workspace-itest--wait-until
         (lambda () (equal (zettel-workspace-roster-tab-order) '("itest-reconn-a" "itest-reconn-b")))
         nil "both rows' tabs to open")
        ;; Act: a SECOND connection stages the IDENTICAL roster as a
        ;; SNAPSHOT and subscribes -- exactly what a reconnect's re-pull
        ;; delivers, without driving the real link/reconnect machinery
        ;; test-integration-link.el owns.
        (let ((second (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address daemon))))
          (unwind-protect
              (progn
                (zettel-workspace-itest-roster--push-snapshot daemon roster)
                (zettel-workspace-roster-subscribe second)
                (zettel-workspace-itest--await-subscriber daemon "roster" nil 1)
                (zettel-workspace-itest-roster--await-view daemon)
                ;; Assert.
                (should (equal (zettel-workspace-roster-tab-order)
                               '("itest-reconn-a" "itest-reconn-b")))
                (should (null (zettel-workspace-itest--log-entries daemon "elisp.roster.tab-teardown")))
                (should (equal 2 (length (zettel-workspace-itest--log-entries
                                          daemon "elisp.roster.tab-open")))))
            (zettel-workspace-connect-close second)))))))

;; audit-3 #38
(ert-deftest zettel-workspace-itest-roster-duplicate-ref-id-in-one-push-drops-the-whole-push ()
  "Two rows sharing one ref id in a single push are dropped WHOLE.
sidebar.proto RosterRow.workspace: \"its identity\"; roster.el's own
`reason=duplicate-ref-id' ERROR -- the push decodes fine (each row is
individually valid) and is dropped by roster.el's own invariant, not by
the wire decoder."
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-dup-control" "itest-dup-control" 'ready))))
      (zettel-workspace-itest-roster--await-view daemon)
      (let ((kept zettel-workspace-roster-view))
        ;; Act.
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "itest-dup-id" "dup-name-1" 'ready)
                       (zettel-workspace-itest-roster--row "itest-dup-id" "dup-name-2" 'ready))))
        ;; Assert.
        (zettel-workspace-itest--await-log daemon "elisp.roster.push" "error")
        (should (seq-some
                 (lambda (entry)
                   (string-match-p "duplicate-ref-id" (or (alist-get 'message entry) "")))
                 (zettel-workspace-itest--log-entries daemon "elisp.roster.push" "error")))
        (should (null (zettel-workspace--ws-by-ref-id "itest-dup-id")))
        (should (equal zettel-workspace-roster-view kept))))))

(ert-deftest zettel-workspace-itest-roster-roster-missing-backlog-is-refused ()
  "A `WorkspaceRoster' with no `backlog' field at all is a contract breach.
sidebar.proto: the backlog is always set, empty when nothing is
backlogged, so its absence is a malformed push, dropped at ERROR."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster-missing
               (list (zettel-workspace-itest-roster--row
                      "ws-no-hidden-marker" "ws-no-hidden-marker" 'ready))
               'backlog))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      (should (zettel-workspace-itest-roster--push-invalid-carries-raw
               daemon "ws-no-hidden-marker")))))

(ert-deftest zettel-workspace-itest-roster-a-backlogged-row-keeps-its-tab-off-the-drawing ()
  "A backlogged row the daemon shows gets a tab the bar does not draw.
The daemon shows a backlogged row only while it is the selection
\(wsm.Visibility).  The backlog walks after the repository
spaces, as a collapsed repository's rows do: in the tab order, out of
the drawn order."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (let ((hidden-row (zettel-workspace-itest-roster--row "ws-hidden" "ws-hidden" 'ready
                                                      '(visibility . ((selected . ()))))))
        ;; Act.
        (zettel-workspace-itest-roster--push
         daemon (zettel-workspace-itest-roster--roster
                 (list (zettel-workspace-itest-roster--row "ws-repo" "ws-repo" 'ready))
                 `(backlog
                   . ((header . ((label . ((text . "Backlog"))) (count . ((workspaces . 1)))))
                      (rows . ((rows . ,(vector hidden-row))))
                      (expanded . ())))))
        ;; Assert.
        (zettel-workspace-itest--wait-until
         (lambda () (equal (zettel-workspace-roster-tab-order) '("ws-repo" "ws-hidden")))
         nil "the repo section's row, then the backlogged row")
        (should (equal (zettel-workspace-roster-drawn-tab-order) '("ws-repo")))))))

;; audit-3 #42
(ert-deftest zettel-workspace-itest-roster-priority-badge-clears-when-the-row-drops-it ()
  "A row whose name stops carrying a prefix loses its icon on the next push.
workspace_name_prefix.proto: a name that wears no mark carries no prefix
-- an icon that never cleared would flag a workspace the resolver has
since deprioritized."
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row
                      "itest-badge-clear" "itest-badge-clear" 'ready
                      '(name . ((text . "itest-badge-clear")
                                (prefix . ((priority . ((p1 . ())))))))))))
      (zettel-workspace-itest--wait-until
       (lambda ()
         (and (zettel-workspace--ws-known-p "itest-badge-clear")
              (string-prefix-p
               "P1" (or (zettel-workspace--tab-badge-str
                         "itest-badge-clear"
                         (zettel-workspace-status-tab-state "itest-badge-clear"))
                        ""))))
       nil "the priority badge to draw")
      ;; Act.
      (zettel-workspace-itest-roster--push
       daemon (zettel-workspace-itest-roster--roster
               (list (zettel-workspace-itest-roster--row "itest-badge-clear" "itest-badge-clear" 'ready))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (not (string-prefix-p
                        "P1" (or (zettel-workspace--tab-badge-str
                                  "itest-badge-clear"
                                  (zettel-workspace-status-tab-state "itest-badge-clear"))
                                 ""))))
       nil "the priority badge to clear")
      (should-not (string-prefix-p
                   "P1" (or (zettel-workspace--tab-badge-str
                             "itest-badge-clear"
                             (zettel-workspace-status-tab-state "itest-badge-clear"))
                            ""))))))

;;;; ---- A created workspace reaches the roster, the tab order and the tab bar ----

(defun zettel-workspace-itest-roster--push-created (daemon)
  "Push a roster holding one standing row, then the same plus a created one.
Returns after the created row's tab has opened, as the daemon's roster does
once its CreateWorkspace has minted the workspace."
  (zettel-workspace-itest-roster--push
   daemon (zettel-workspace-itest-roster--roster
           (list (zettel-workspace-itest-roster--row "ws-standing" "ws-standing" 'ready))))
  (zettel-workspace-itest--wait-until
   (lambda () (zettel-workspace--ws-by-ref-id "ws-standing")) nil "the standing tab")
  (zettel-workspace-itest-roster--push
   daemon (zettel-workspace-itest-roster--roster
           (list (zettel-workspace-itest-roster--row "ws-standing" "ws-standing" 'ready)
                 (zettel-workspace-itest-roster--row "ws-created" "ws-created" 'ready))))
  (zettel-workspace-itest--wait-until
   (lambda () (member "ws-created" (zettel-workspace-roster-tab-order)))
   nil "the created workspace's name in the tab order"))

(ert-deftest zettel-workspace-itest-roster-a-created-workspaces-row-reaches-the-row-table ()
  "The daemon-minted row arrives in the roster's row table."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push-created daemon)
      ;; Assert.
      (should (gethash "ws-created" zettel-workspace-roster--rows-by-id)))))

(ert-deftest zettel-workspace-itest-roster-a-created-workspaces-name-joins-the-tab-order ()
  "The created workspace's name joins the roster-ordered tab order."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push-created daemon)
      ;; Assert.
      (should (equal (zettel-workspace-roster-tab-order) '("ws-standing" "ws-created"))))))

(ert-deftest zettel-workspace-itest-roster-a-created-workspace-has-a-tab-in-the-bar ()
  "Every name in the roster's order has a tab in
`zettel-workspace--ws-tabline-names'."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (zettel-workspace-itest-roster--push-created daemon)
      ;; Assert: the perspective layer has caught up with both names.
      (let ((persp-names-cache '("ws-standing" "ws-created")))
        (dolist (name (zettel-workspace-roster-tab-order))
          (should (member name (zettel-workspace--ws-tabline-names))))))))

;;;; ---- A turn walks a running arm to a settled one ----

(defvar zettel-workspace-roster-running-statuses)
(defvar zettel-workspace-roster-settled-statuses)
(declare-function zettel-workspace-roster-row-status "roster")

(defun zettel-workspace-itest-roster--arm-walk (daemon id arms)
  "Push ARMS for workspace ID on DAEMON in order; return the arms Emacs saw.
The arms are collected on `zettel-workspace-roster-update-functions', the
per-push
hook, so a transient running arm cannot be missed."
  (let ((seen nil))
    (zettel-workspace--ws-put id :project-dir (zettel-workspace-itest--fixture-dir id))
    (let ((zettel-workspace-roster-update-functions
           (list (lambda (_roster)
                   (let ((row (gethash id zettel-workspace-roster--rows-by-id)))
                     (when row (push (zettel-workspace-roster-row-status row) seen)))))))
      (dolist (arm arms)
        (let ((before (length seen)))
          (zettel-workspace-itest-roster--push
           daemon (zettel-workspace-itest-roster--roster
                   (list (zettel-workspace-itest-roster--row id id arm))))
          (zettel-workspace-itest--wait-until
           (lambda () (> (length seen) before)) nil
           (format "the %s push to reach the update hook" arm)))))
    (nreverse seen)))

(ert-deftest zettel-workspace-itest-roster-a-turns-pushes-are-seen-in-the-order-they-were-pushed ()
  "The update hook sees each pushed arm once, in push order."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (let ((seen (zettel-workspace-itest-roster--arm-walk
                   daemon "itest-walk" '(ready submitting thinking ready))))
        ;; Assert.
        (should (equal seen '(:ready :submitting :thinking :ready)))))))

(ert-deftest zettel-workspace-itest-roster-a-turn-passes-through-a-running-arm ()
  "Between the opening and the settled arm the walk holds a running arm."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (let ((seen (zettel-workspace-itest-roster--arm-walk
                   daemon "itest-walk-run" '(ready submitting thinking ready))))
        ;; Assert.
        (should (seq-some (lambda (arm) (memq arm zettel-workspace-roster-running-statuses))
                          seen))))))

(ert-deftest zettel-workspace-itest-roster-a-turn-ends-on-a-settled-arm ()
  "The walk's last arm is one the roster counts as settled."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (let ((seen (zettel-workspace-itest-roster--arm-walk
                   daemon "itest-walk-end" '(ready submitting thinking ready))))
        ;; Assert.
        (should (memq (car (last seen)) zettel-workspace-roster-settled-statuses))))))

(ert-deftest zettel-workspace-itest-roster-every-arm-a-turn-walks-is-declared-and-painted ()
  "Each arm a turn walks is a declared arm with a colour the renderer can draw."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-roster--with-subscription daemon
      ;; Act.
      (let ((seen (zettel-workspace-itest-roster--arm-walk
                   daemon "itest-walk-paint" '(ready submitting thinking ready))))
        ;; Assert.
        (dolist (arm seen)
          (should (memq arm zettel-workspace-wire-roster-row-status-keywords))
          (let ((color (cdr (assq arm zettel-workspace-status-color-table))))
            (should color)
            (should (or (equal color "none")
                        (assoc color zettel-workspace--color-by-name)))))))))

(provide 'test-integration-roster)

;;; test-integration-roster.el ends here
