;;; verbs.el --- the workspace and daemon-admin verbs -*- lexical-binding: t; -*-

;;; Commentary:

;; EMACS COMMANDS ARE THIN WRAPPERS.  Send the request, await the daemon's
;; ack, update editor state -- and that is the whole of it.  Every piece of
;; real machinery behind these verbs (git, worktrees, session lifecycle,
;; merge orchestration, naming, priority ordering) is the DAEMON's, and
;; every visible consequence arrives on the roster and host streams rather
;; than in the answer this file reads.  A verb here that started doing work
;; of its own would be re-growing the machinery the overhaul removed.
;;
;; THE VOCABULARY, matching the contract: FINISHING IS THE ONLY WAY A
;; WORKSPACE ENDS, with an outcome (landed, delivered or abandoned).  A
;; finished workspace keeps its branch and transcripts and loses its
;; worktree; the daemon purges it three days later.
;;
;;   FinishWorkspace  delivered or abandoned: the workspace ends now.
;;                    Unfinished work refuses it, in the WEBAPP FOOTER too;
;;                    Emacs then asks y/n, and a yes sends a forced finish.
;;                    The tab goes on the `finished' answer.
;;                    land: success means ENQUEUED.  Emacs holds NO deploy
;;                    state; the workspace finishes once its deploy lands.
;;   KillWorkspace    forced SESSION death.  Never blocks.  The workspace
;;                    stays open and keeps its tab; its next prompt
;;                    resumes the session.
;;   OpenWorkspace    reopens a finished row, checking its worktree out
;;                    again from its branch; any revival is the daemon's.
;;   RestartWorkspace the daemon owns everything the restart entails.
;;   CreateWorkspace  the daemon names and creates everything; the caller
;;                    supplies facts and the workspace appears on the
;;                    roster.
;;
;; THREE ANSWER SHAPES, never collapsed into one another: a SUCCESS arm (do
;; the editor-state update), a daemon-authored ERROR arm (the daemon
;; refused -- report it, change nothing), and a TRANSPORT failure (nobody
;; answered -- report it louder, change nothing).  Treating a refusal as a
;; failure would tell the user the daemon is broken when it is working
;; exactly as designed.
;;
;; SUCCESS IS EMPTY wherever the new state arrives as a push, which is
;; almost everywhere.  Nothing here reads state out of a unary answer; the
;; streams are the authority.
;;
;; DAEMON-ADMIN VERBS (shutdown schedule, merge queue, the two health
;; pulls) are not host-natured at all: this file is merely today's caller
;; for them.  UNHEALTHY IS AN ANSWER -- it arrives inside success carrying
;; typed fault lists, and only a transport failure means no daemon.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(defvar zettel-workspace--color-merging-purple)

(declare-function zettel-workspace-popup-show "popup" (buffer))
(declare-function zettel-workspace--panels-note-arrival-reason "zettel-workspace-panels"
                  (id reason))
(declare-function zettel-workspace--path-canonical "zettel-workspace-core" (path))
(declare-function zettel-workspace-refill-keymap "zettel-workspace-core" (map fill))
(declare-function zettel-workspace--main-worktree-for-dir "zettel-workspace-workspace" (dir))
(declare-function zettel-workspace--now-unix-ms "zettel-workspace-core" ())
(declare-function zettel-workspace--meta-wrap "zettel-workspace-core" (text))
(declare-function zettel-workspace--repo-key-for-dir "zettel-workspace-workspace" (dir))
(declare-function zettel-workspace--global-state-file "zettel-workspace-core" (relative))
(declare-function zettel-workspace--read-sexp-file-if-exists "history" (file))
(declare-function zettel-workspace--write-sexp-file "history" (file data))
(declare-function zettel-workspace-plural-noun "zettel-workspace-core" (n one &optional many))
(declare-function zettel-workspace-count-noun "zettel-workspace-core" (n one &optional many))
(declare-function zettel-workspace--webview-window "zettel-workspace-panels" (ws))
(declare-function zettel-workspace--next-log-request-id "zettel-workspace-core" ())
(declare-function zettel-workspace--with-log-context "zettel-workspace-core"
                  (workspace request-id function))
(defvar zettel-workspace--global-log-scope)
(defvar zettel-workspace--log-context-request-id)
(defvar zettel-workspace--log-context-workspace)
(declare-function zettel-workspace-roster-selection "zettel-workspace-roster" ())
(declare-function zettel-workspace-roster-selected-workspace "zettel-workspace-roster" ())
(declare-function zettel-workspace--ws-current-log-name "zettel-workspace-workspace" ())
(declare-function zettel-workspace--ws-require-known "zettel-workspace-workspace" (ws context))
(declare-function zettel-workspace-refill-keymap "zettel-workspace-core" (map fill))
(declare-function zettel-workspace--live-ws-names "zettel-workspace-workspace" ())
(declare-function zettel-workspace--ws-get "zettel-workspace-workspace" (ws key))
(declare-function zettel-workspace--ws-by-ref-id "zettel-workspace-workspace" (id))
(declare-function zettel-workspace--ws-switch "zettel-workspace-workspace" (ws &rest args))
(declare-function zettel-workspace--when-minibuffer-free "zettel-workspace-workspace" (scope label key fn))
(declare-function zettel-workspace--open-requested-prompt "zettel-workspace-workspace" (scope label key command))
(declare-function zettel-workspace--pseudo-workspace-name-p "zettel-workspace-core" (ws))
(declare-function zettel-workspace--log-note-workspace-departing "zettel-workspace-core" (ws))
(declare-function zettel-workspace--log-forget-workspace-departure "zettel-workspace-core" (ws))
(declare-function zettel-workspace--read-known-workspace "zettel-workspace-keybindings" (prompt))
(declare-function zettel-workspace--kill-one-workspace "zettel-workspace-workspace" (ws &optional preserve))
(declare-function zettel-workspace-host-ref "zettel-workspace-host" (ws))
(declare-function zettel-workspace-host-conn-or-primary "zettel-workspace-host" (ws))
(declare-function zettel-workspace-host-faults "zettel-workspace-host" (ws))
(declare-function zettel-workspace-host-handle-refusal "zettel-workspace-host" (ws arm))
(declare-function zettel-workspace-host-route-handover "zettel-workspace-host" (ws arm slug))
(declare-function zettel-workspace-host-take-restart-hold "zettel-workspace-host" (ws))
(declare-function zettel-workspace-host-release-restart-hold "zettel-workspace-host" (ws reason))
(declare-function zettel-workspace-host-editor-switch-count "zettel-workspace-host" ())
(defvar zettel-workspace-host-automatic-switch)
(declare-function zettel-workspace-switch-to-project "commands" (&optional project))
(declare-function zettel-workspace-link-primary "zettel-workspace-daemon-link" ())
(declare-function zettel-workspace-link-connect "zettel-workspace-daemon-link" ())
(declare-function zettel-workspace-link-successor-at "zettel-workspace-daemon-link" (address))
(declare-function zettel-workspace-link-on-successor-accepted "zettel-workspace-daemon-link" (fn))
(declare-function zettel-workspace--read-input-buffer "zettel-workspace-input" (ws))
(declare-function zettel-workspace--input-rollback-offer "zettel-workspace-input" (ws offer))
(declare-function zettel-workspace--defer-to-main-thread "zettel-workspace-core" (thunk))
(declare-function zettel-workspace--input-string-parts "zettel-workspace-input" (text))
(declare-function zettel-workspace--input-said "zettel-workspace-input" (parts))
(declare-function zettel-workspace--input-parts-text "zettel-workspace-input" (parts))
(declare-function zettel-workspace--input-parts-images "zettel-workspace-input" (parts))
(declare-function zettel-workspace--input-refuse-missing-images "zettel-workspace-input" (ws parts))
(declare-function zettel-workspace--image-prompt-text "clipboard-image" (parts))
(defvar zettel-workspace-image-prompt-map)
(declare-function zettel-workspace--input-rollback-done "zettel-workspace-input" (ws success))
(declare-function zettel-workspace--input-rollback-refusal-text "zettel-workspace-input" (cause))
(declare-function zettel-workspace-rpc-kill-workspace "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-open-workspace "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-finish-workspace "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-restart-workspace "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-interrupt "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-create-workspace "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-validate-workspace-name-sync "zettel-workspace-rpc" (conn request &optional timeout))
(declare-function zettel-workspace-rpc-list-creation-models-sync "zettel-workspace-rpc" (conn request &optional timeout))
(declare-function zettel-workspace-mutation-progress-new-op-id "mutation-progress" ())
(declare-function zettel-workspace-mutation-progress-register "mutation-progress" (op-id &rest callbacks))
(declare-function zettel-workspace-mutation-progress-forget "mutation-progress" (op-id))
(declare-function zettel-workspace-workspace-progress-report "mutation-progress" (kind phase &rest details))
(declare-function zettel-workspace-rpc-register-repository "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-forget-repository "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-set-workspace-priority "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-set-workspace-backlogged "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-swap-workspaces "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-move-workspace "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-deploy "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-update-shutdown-schedule "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-update-merge-queue "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-daemon-health "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-send-backlogged-keepalives "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-update-sidebar-view "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-retry-vendor-error "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-update-remote-control-mode "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-session-health "zettel-workspace-rpc" (conn request &rest keys))

;; Defined by roster.el.  Declared, never defined here.
(declare-function zettel-workspace-roster-repository-of "zettel-workspace-roster" (id &optional roster))
(declare-function zettel-workspace-roster-ws-repository "zettel-workspace-roster" (ws))
(declare-function zettel-workspace-roster-ws-repository-lead "zettel-workspace-roster" (ws))
(declare-function zettel-workspace-roster-walk "zettel-workspace-roster" (roster))
(declare-function zettel-workspace-roster-merged-entries-sync "zettel-workspace-roster"
                  (conn &optional max-pages))
(declare-function zettel-workspace-roster-spaces "zettel-workspace-roster" (&optional roster))
(declare-function zettel-workspace-roster-space-name "zettel-workspace-roster" (open))
(declare-function zettel-workspace-roster-space-repository "zettel-workspace-roster" (lead))
(declare-function zettel-workspace-roster-flatten "zettel-workspace-roster" (rows))
(declare-function zettel-workspace-roster-row-ref "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-name "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-finished-p "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-threads "zettel-workspace-roster" (&optional roster))
(declare-function zettel-workspace-roster-thread-workspace-name "zettel-workspace-roster" (row))
(declare-function zettel-workspace-host-request-switch "zettel-workspace-host" (target trigger &optional name narrow-keys))
(defvar zettel-workspace-roster-view)
(defvar zettel-workspace-metaprompt-file)


;;;; ---- Logging ----------------------------------------------------------
;;
;; A VERB LINE THAT IS ABOUT A WORKSPACE IS OWNED BY IT, and so is passed WS
;; as the record's owner: logging-contract.md routes an owned record into
;; that workspace's own `emacs.log', and failing to resolve a workspace for
;; an owned record is a routing invariant violation rather than permission
;; to write it globally.  The global sink is for the lines that genuinely
;; have no workspace -- the daemon-admin verbs and the health pull.
;;
;; THE SLUG NAMES THE VERB (`elisp.verbs.<op>-refused'), because the reader
;; of a refusal wants every refusal of ONE verb rather than a full-text
;; search over the context of a slug all of them share.

;;;; ---- Resolution -------------------------------------------------------

(defun zettel-workspace-verbs--ref (ws)
  "Return WS's daemon-minted `WorkspaceRef', or refuse.
The ref is an ECHO TOKEN obtained from RegisterWorkspace's success or from
the roster; there is no spelling of it Emacs could construct from a path,
so a workspace without one cannot be addressed at all."
  (zettel-workspace--ws-require-known ws "verb workspace resolution")
  (or (zettel-workspace-host-ref ws)
      ;; A FINISHED WORKSPACE HAS NO TAB, and so no host entry, but it is
      ;; still a roster row carrying the daemon's ref, which reopening it
      ;; names.
      (zettel-workspace-verbs--roster-ref ws)
      (progn
        (zettel-workspace--warn ws "elisp.verbs.no-ref ws={ws}" :ws ws)
        (user-error "zettel: workspace %s has no daemon identity yet" ws))))

(defun zettel-workspace-verbs--roster-ref (ws)
  "Return the ref of the roster row whose directory is WS\='s, or nil.
Matched by DIRECTORY, never by name: names collide across repositories.
THE STREAMS FIRST, THEN THE MERGED PAGES: a merged workspace is in no
roster stream, so a workspace this Emacs once held that has since merged
\(a tombstone, reopened by name) is found only on the merged pages, read
only when the streams hold no row for it
\(`zettel-workspace-verbs--merged-rows')."
  (let ((dir (zettel-workspace--ws-get ws :project-dir)))
    (when dir
      (let ((canonical (zettel-workspace--path-canonical dir)))
        (cl-flet ((ref-in (rows)
                    (cl-some (lambda (row)
                               (let ((ref (zettel-workspace-roster-row-ref row)))
                                 (and (plist-get ref :dir)
                                      (string= canonical (zettel-workspace--path-canonical (plist-get ref :dir)))
                                      ref)))
                             rows)))
          (or (ref-in (zettel-workspace-verbs--all-rows))
              (ref-in (zettel-workspace-verbs--merged-rows))))))))

(defun zettel-workspace-verbs--registered-ws-names ()
  "Return the live registry entries that are really Zettel workspaces.
persp-mode's and Doom's own perspectives (`persp-nil-name', \"main\") can
be live registry entries while intentionally owning no `:project-dir'
(see `zettel-workspace--pseudo-workspace-name-p'), and a verb must never act on
one: it is not a workspace, so there is nothing for the daemon to address."
  (cl-remove-if-not
   (lambda (ws)
     (and (not (zettel-workspace--pseudo-workspace-name-p ws))
          (zettel-workspace--ws-get ws :project-dir)
          t))
   (zettel-workspace--live-ws-names)))

(defun zettel-workspace-verbs--selected-ws (prompt)
  "Return the workspace of THE ONE SELECTION, nil when none is named, or refuse.
`zettel-workspace-roster-selection': the workspace the sidebar highlights and
the
frame shows, so a verb never acts on a workspace other than the one
highlighted.  While a switch is still settling the verb is refused, recorded
at INFO with PROMPT and both workspaces, and the user asks again.  Nil when
no daemon roster names a selection."
  (let ((selection (zettel-workspace-roster-selection)))
    (pcase (plist-get selection :arm)
      (:settled (plist-get selection :ws))
      (:settling
       (zettel-workspace--info '(:zettel-workspace-central "a verb refused while a switch settles acts on no workspace")
                         "elisp.verbs.selection-settling prompt={prompt} selected={selected} shown={shown}"
                         :prompt (prin1-to-string prompt)
                         :selected (or (plist-get selection :selected) "none")
                         :shown (or (plist-get selection :shown) "none"))
       (user-error "zettel: the switch to %s has not settled yet; try again"
                   (or (plist-get selection :selected) "the selected workspace")))
      (:none nil)
      (arm (error "zettel-workspace-verbs: unknown selection arm %S" arm)))))

(defun zettel-workspace-verbs--target-ws (ws prompt)
  "Return the workspace a verb should act on, or refuse.
An explicit WS is taken verbatim.  Otherwise the one selection
\(`zettel-workspace-verbs--selected-ws'), which refuses while a switch settles.
When no daemon roster names a selection the user PICKS from the registered
workspaces with PROMPT, and when nothing is registered at all the verb
refuses with the picker's own message before any wire call is made."
  (or ws
      (zettel-workspace-verbs--selected-ws prompt)
      (let ((known (zettel-workspace-verbs--registered-ws-names)))
        (unless known
          (zettel-workspace--warn '(:zettel-workspace-central "no workspace is registered")
                            "elisp.verbs.no-workspaces-registered prompt={prompt}" :prompt (prin1-to-string prompt))
          (user-error "No Zettel workspaces registered"))
        (zettel-workspace--read-known-workspace prompt))))

(defun zettel-workspace-verbs--conn (&optional ws)
  "Return the connection to address WS on, or the primary link.
A workspace's own connection is preferred because during a blue-green
handover the two daemons own different workspaces, and a per-workspace
call must reach the daemon that owns THAT workspace."
  (or (zettel-workspace-host-conn-or-primary ws)
      ;; A daemon-admin verb can be the FIRST thing that needs the link --
      ;; nothing about `SPC' on a fresh frame guarantees one is already
      ;; standing -- so the link is stood here rather than refused.
      (zettel-workspace-link-connect)
      (progn
        (zettel-workspace--warn ws "elisp.verbs.no-conn ws={ws}" :ws ws)
        (user-error "zettel: no daemon connection"))))


;;;; ---- Oneof plists ------------------------------------------------------
;;
;; THE CALLER SPELLS AN ARM FLAT, the codec takes it NESTED.  A verb's
;; arguments are written by a human at a keybinding -- `(:arm :evict
;; :workspace REF)' -- while the encoders take the representation the whole
;; codec shares, `(:arm KEYWORD :value FIELDS)' with a nil VALUE for an empty
;; arm.  The translation belongs HERE, at the verb boundary, so neither side
;; has to hold the other's convention.

(defun zettel-workspace-verbs--arm (flat)
  "Return the codec oneof plist for FLAT, or nil when FLAT is nil.
FLAT is `(:arm KEYWORD . FIELDS)'; the answer is `(:arm KEYWORD :value
FIELDS)', whose VALUE is nil exactly when the arm carries nothing."
  (when flat
    (let ((fields nil))
      (cl-loop for (key value) on flat by #'cddr
               unless (eq key :arm)
               do (setq fields (append fields (list key value))))
      (list :arm (plist-get flat :arm) :value fields))))

(defun zettel-workspace-verbs--level-arm (level)
  "Return the `WorkspacePriority' oneof for the bare LEVEL keyword, or nil.
The levels carry nothing at all, so the keyword IS the whole priority."
  (when level (list :arm level :value nil)))

;;;; ---- Refusals --------------------------------------------------------
;;
;; EVERY `<Rpc>Error' Emacs calls spells its refusal the same way: a `cause'
;; oneof whose ARM IS THE REASON, with whatever prose only that reason can
;; carry living inside the arm that owns it.  So the handling here is
;; ARM-GENERIC -- the arm keyword and its own fields go into the log context
;; and into the message -- and there is deliberately no per-arm table to
;; keep in step with the contract.  A new refusal arm reaches the user
;; correctly the day the daemon starts sending it.
;;
;; TWO ARMS ARE NOT REFUSALS TO SHOW THE USER.  `transferring_away' and
;; `not_yet_adopted' are the handover's ordering enforced BY REFUSAL: the
;; first says this daemon released the workspace and names the successor,
;; the second says the successor has not finished adopting it.  Both mean a
;; lagging client should self-heal, and both are handed to host.el's
;; handover path.  Reporting them would be telling the user something went
;; wrong during the one rollout that is supposed to be invisible.

(defconst zettel-workspace-verbs--handover-arms '(:transferring-away :not-yet-adopted)
  "Refusal arms that are HANDOVER SIGNALS rather than user-facing failures.
Handed to host.el's handover path; nothing is drawn for either.")

(defun zettel-workspace-verbs--refusal-arm (value)
  "Return VALUE's refusal oneof `(:arm KEYWORD :value FIELDS)'.
Every error message Emacs decodes spells the oneof `cause', so one
accessor serves them all."
  (plist-get value :cause))

(defun zettel-workspace-verbs--refusal-fields (arm)
  "Render ARM's own fields for a log context and a message, or the empty string.
An empty arm renders as nothing: being set is its whole assertion, and
appending an empty pair of parentheses would suggest otherwise."
  (let ((fields (plist-get arm :value)))
    (if fields (format " %S" fields) "")))

(defun zettel-workspace-verbs--lock-holder-how-text (how)
  "Word HOW, a decoded `LockHolderFailure' `how' oneof, as the helper failing.
The arm is the account: each case says what that arm carries, the same
sentence the shim and the daemon word it with."
  (let ((value (plist-get how :value)))
    (pcase (plist-get how :arm)
      (:spawn-failed (format "could not be spawned: %s" (plist-get value :os-error)))
      (:exited (format "exited with code %d before taking the lock%s"
                       (plist-get value :code)
                       (zettel-workspace-verbs--lock-holder-stderr (plist-get value :stderr))))
      (:signaled (format "was killed by %s before taking the lock%s"
                         (plist-get value :signal)
                         (zettel-workspace-verbs--lock-holder-stderr (plist-get value :stderr))))
      (:misanswered (format "answered %S instead of \"locked\" and was killed"
                            (plist-get value :line)))
      (:silent (format "gave no \"locked\" answer within %d ms and was killed"
                       (plist-get value :timeout-ms)))
      (arm (error "zettel-workspace-verbs: LockHolderFailure arm %S has no wording" arm)))))

(defun zettel-workspace-verbs--lock-holder-stderr (stderr)
  "Return STDERR as a parenthesized suffix, or the empty string when empty."
  (if (string-empty-p stderr) "" (format " (%s)" stderr)))

;; A FAMILY STAYS IN ONE LIST OF THE ROSTER (zettel.v1 family.proto): a
;; workspace with open children is not finished or merged
;; (a finish offers to take the children too; a backlog hides them), and no open child is made, re-opened or shown under a parent
;; that is backlogged, finished or finishing.  Both refusals are ANSWERS, not faults,
;; and every verb that can meet one words it here, naming the workspaces in
;; the way, as the sidebar words it (webapp `rpc/family-refusal.ts').

(defun zettel-workspace-verbs--ref-label (ref)
  "Name the `WorkspaceRef' REF in words: its directory's last part, else its id."
  (let ((dir (plist-get ref :dir)))
    (if (and (stringp dir) (not (string-empty-p dir)))
        (file-name-nondirectory (directory-file-name dir))
      (plist-get ref :id))))

(defun zettel-workspace-verbs--ref-labels (refs)
  "Name the `WorkspaceRef's REFS in words, comma-separated, in their order.
THE ONE JOIN every sentence naming several workspaces reads them through
\(`zettel-workspace-verbs--ref-label')."
  (mapconcat #'zettel-workspace-verbs--ref-label refs ", "))

(defun zettel-workspace-verbs-family-sentence (op keyword fields)
  "Word the family refusal KEYWORD of verb OP from its FIELDS, or nil.
KEYWORD `:has-open-children' names the parent's open children and the
open workspaces landing into it, and for a merge (OP \"merge\") asks for
them to be resolved and finished before a one-shot merge;
`:parent-not-open' names the parent and what to do about it;
`:repository-lead' says the repository's lead always stays open and
folding the repository puts it away.  Nil for any other arm, which is
not a family refusal."
  (pcase keyword
    (:has-open-children
     (let* ((open (append (plist-get fields :children) (plist-get fields :landing-into)))
            (names (zettel-workspace-verbs--ref-labels open))
            (one (null (cdr open)))
            (landers (plist-get fields :landing-into))
            (where (if landers "under or landing into this workspace" "under this workspace")))
       (if (equal op "merge")
           (format "%s still has open %s (%s); resolve and finish all of them before a one-shot merge"
                   (zettel-workspace-verbs--ref-label (plist-get fields :parent))
                   (if landers "workspaces under or landing into it" "child workspaces")
                   names)
         (format "%s refused: %s %s still open %s; finish %s first"
                 op names (if one "is" "are") where (if one "it" "them")))))
    (:parent-not-open
     (let ((parent (zettel-workspace-verbs--ref-label (plist-get fields :parent))))
       (pcase (plist-get (plist-get fields :state) :arm)
         (:backlogged (format "%s refused: its parent %s is backlogged; show the parent first" op parent))
         (:finished (format "%s refused: its parent %s is finished; reopen the parent first" op parent))
         (:finishing (format "%s refused: its parent %s finishes once its queued merge lands" op parent))
         (state (error "zettel-workspace-verbs: parent_not_open state %S has no wording" state)))))
    (:repository-lead
     (format "%s refused: this is the repository's lead, which always stays open; fold the repository to put it away" op))))

(defun zettel-workspace-verbs--on-refusal (ws op value)
  "Report a daemon-authored refusal of OP for WS, or route it to the handover.
The two handover arms are silent by design.  `worktree_unrestorable' is an
ordinary answer: logged at INFO and drawn as the daemon's own sentence.
Every other arm is logged at WARNING with its keyword and its own fields in
the context, and drawn to the user as the verb, the word refused, the arm
keyword, and the fields."
  (let* ((arm (zettel-workspace-verbs--refusal-arm value))
         (keyword (plist-get arm :arm)))
    (cond
     ((zettel-workspace-host-route-handover ws arm (format "elisp.verbs.%s-handover-refusal" op)))
     ((eq keyword :worktree-unrestorable)
      ;; NOT A FAULT OF ZETTEL.  The user picked a row whose directory is
      ;; gone with nothing left to restore it from (its branch is gone, none
      ;; was recorded, or its repository is gone); a deleted worktree whose
      ;; branch survives -- a merged workspace's included -- is restored by
      ;; the daemon and never reaches here.  So it is an ordinary answer, recorded at INFO, and the
      ;; daemon's own sentence -- which names the directory, the branch and
      ;; the reason -- is what the user reads, not an arm keyword.
      (let ((fields (plist-get arm :value)))
        (zettel-workspace--info ws "elisp.verbs.{op}-unrestorable ws={ws} dir={dir} branch={branch}" :op op
                          :ws ws :dir (prin1-to-string (plist-get fields :dir)) :branch (prin1-to-string (plist-get fields :branch)))
        (message "%s refused: %s" op (plist-get fields :detail))))
     ((memq keyword '(:has-open-children :parent-not-open :repository-lead))
      ;; A FAMILY RULE ANSWERED: recorded at INFO, said in words.
      (zettel-workspace--info ws "elisp.verbs.{op}-family-refused ws={ws} arm={arm} fields={fields}" :op op
                        :ws ws :arm (prin1-to-string keyword) :fields (prin1-to-string (plist-get arm :value)))
      (message "zettel: %s" (zettel-workspace-verbs-family-sentence op keyword (plist-get arm :value))))
     ((eq keyword :lock-holder-unavailable)
      ;; THE ONE ARM WHOSE KEYWORD WOULD MISLEAD ON ITS OWN.  Nobody owns
      ;; the conversation: the shim's own lock helper failed, and the binary
      ;; plus how it failed are the whole remediation, so they are said in
      ;; words rather than as a raw plist.
      (let* ((fields (plist-get arm :value))
             (failure (plist-get fields :failure)))
        (zettel-workspace--warn ws "elisp.verbs.{op}-refused ws={ws} arm={arm} fields={fields} cause=lock-helper" :op op
                          :ws ws :arm (prin1-to-string keyword) :fields (prin1-to-string fields))
        (message "%s refused: the shim's lock helper %s %s; no other process owns this conversation"
                 op (plist-get failure :binary)
                 (zettel-workspace-verbs--lock-holder-how-text (plist-get failure :how)))))
     (t
      ;; THE SLUG NAMES THE VERB: `elisp.verbs.<op>-refused'.  A refusal
      ;; reader wants every refusal of ONE verb, and a slug shared by all of
      ;; them would make that a full-text search over the context instead.
      (zettel-workspace--warn ws "elisp.verbs.{op}-refused ws={ws} arm={arm} fields={fields}" :op op
                        :ws ws :arm (prin1-to-string keyword) :fields (prin1-to-string (plist-get arm :value)))
      (message "%s refused: %s%s" op
               (if keyword (substring (symbol-name keyword) 1) "unstated")
               (zettel-workspace-verbs--refusal-fields arm))))))

;;;; ---- The one dispatcher ----------------------------------------------

(cl-defun zettel-workspace-verbs--send (rpc conn request &key ws op on-success on-error
                                      on-accepted on-transport-failure timeout)
  "Send REQUEST through RPC on CONN and dispatch the answer shapes.
OP names the verb for the log.  ON-SUCCESS receives the decoded success
value and is the ONLY place editor state changes.  ON-ERROR, when given,
receives the decoded error value and OWNS the reporting for that verb;
without it a daemon-authored refusal is reported generically.  ON-ACCEPTED,
when given, receives the decoded accepted value -- the option-B ack a
mutation returns when its real outcome will arrive on the progress channel
rather than on this rpc; an accepted answer with no ON-ACCEPTED is an
unexpected shape and is logged.  A transport failure never reaches
ON-ERROR: nobody answering and the daemon refusing are different facts.
ON-TRANSPORT-FAILURE, when given, receives the failure detail on that
third path; it is for RETIRING STATE the verb armed before the send (a
registered progress op has no other way to learn nothing is coming) and
never for wording the failure, which this dispatcher owns.
TIMEOUT, when given, overrides `zettel-workspace-connect-unary-timeout-seconds\='
for this send -- for a verb whose work is a SESSION BRING-UP, which
outlasts the default deadline often enough that the default would report
a failure over work that is still running and will succeed."
  (let ((request-id (or (plist-get request :idempotency-key)
                        (zettel-workspace--next-log-request-id)))
        (log-ws (or ws zettel-workspace--global-log-scope)))
    (zettel-workspace--with-log-context
     log-ws request-id
     (lambda ()
       (zettel-workspace--info ws "elisp.verbs.send op={op} ws={ws}" :op op :ws ws)
       (funcall rpc conn request
                :timeout timeout
                :on-response
                (lambda (response)
                  (zettel-workspace--with-log-context
                   log-ws request-id
                   (lambda ()
                     (pcase (plist-get response :arm)
                       (:success
                        (zettel-workspace--info ws "elisp.verbs.ack op={op} ws={ws} outcome=success" :op op :ws ws)
                        (when on-success (funcall on-success (plist-get response :value))))
                       (:error
                        ;; ON-ERROR, when given, may CLAIM the arm (answering
                        ;; non-nil); anything it does not claim falls through to the
                        ;; arm-generic handling, so a verb with a special case for
                        ;; one arm still reports every other arm correctly.
                        (let ((value (plist-get response :value)))
                          (unless (and on-error (funcall on-error value))
                            (zettel-workspace-verbs--on-refusal ws op value))))
                       (:accepted
                        ;; THE OPTION-B ACK: the mutation was accepted and its
                        ;; outcome rides the progress channel, so nothing
                        ;; terminal happens here.
                        (zettel-workspace--info ws "elisp.verbs.ack op={op} ws={ws} outcome=accepted" :op op :ws ws)
                        (if on-accepted
                            (funcall on-accepted (plist-get response :value))
                          (zettel-workspace--error
                           ws "elisp.verbs.unexpected-accepted op={op} ws={ws}" :op op :ws ws)))
                       (arm
                        (zettel-workspace--error
                         ws "elisp.verbs.unknown-response-arm op={op} ws={ws} arm={arm}"
                         :op op :ws ws :arm (prin1-to-string arm)))))))
                :on-failure
                (lambda (detail)
                  (zettel-workspace--with-log-context
                   log-ws request-id
                   (lambda ()
                     (zettel-workspace--error
                      ws "elisp.verbs.transport-failure op={op} ws={ws} detail={detail}"
                      :op op :ws ws :detail (prin1-to-string detail))
                     (when on-transport-failure (funcall on-transport-failure detail))
                     (message "zettel: %s failed -- the daemon did not answer" op)))))))))

(cl-defun zettel-workspace-verbs--send-op (op-id rpc conn request
                                       &rest keys
                                       &key on-success on-error on-transport-failure
                                       &allow-other-keys)
  "`zettel-workspace-verbs--send' for a verb that registered the progress op OP-ID.
EVERY ANSWER THAT ENDS THE OP ON THIS RPC FORGETS IT FIRST: a success, a
refusal and no answer at all each mean no further push will ever arrive
for OP-ID, so the registration is retired before ON-SUCCESS, ON-ERROR or
ON-TRANSPORT-FAILURE runs (an ON-ERROR still claims its arm by answering
non-nil).  Only an `accepted' ack keeps it: that op\='s end is still on its
way.  RPC, CONN, REQUEST and the remaining KEYS pass through unchanged."
  (let ((forget (lambda () (zettel-workspace-mutation-progress-forget op-id)))
        (passed (cl-loop for (key value) on keys by #'cddr
                         unless (memq key '(:on-success :on-error :on-transport-failure))
                         append (list key value))))
    (apply #'zettel-workspace-verbs--send rpc conn request
           :on-success (lambda (value)
                         (funcall forget)
                         (when on-success (funcall on-success value)))
           :on-error (lambda (value)
                       (funcall forget)
                       (and on-error (funcall on-error value)))
           :on-transport-failure (lambda (detail)
                                   (funcall forget)
                                   (when on-transport-failure
                                     (funcall on-transport-failure detail)))
           passed)))

;;;; ---- Editor-state updates ---------------------------------------------

(defun zettel-workspace-verbs--teardown-tab (ws op)
  "Tear WS's tab down after OP succeeded.
Idempotent, and deliberately so: the roster's own reconciliation tears the
same tab down when the finished row arrives, and whichever gets there first
must leave the other a no-op."
  (zettel-workspace--info ws "elisp.verbs.teardown ws={ws} op={op}" :ws ws :op op)
  (zettel-workspace--kill-one-workspace ws))

;;;; ---- Roster reading ---------------------------------------------------
;;
;; The roster is READ-ONLY for Emacs: the daemon authors it wholesale and
;; these helpers only pick values out of the last decoded view.  A row's own
;; fields are read through roster.el's ONE set of row readers
;; (`zettel-workspace-roster-row-ref', `zettel-workspace-roster-row-name',
;; `zettel-workspace-roster-row-finished-p'), never a second spelling here.

(defun zettel-workspace-verbs--roster-or-view (roster)
  "Return ROSTER, or `zettel-workspace-roster-view' when ROSTER is nil.
THE ONE DEFAULTING every roster reader here shares: a nil ROSTER means the
last accepted push, and nil again before roster.el has loaded or pushed."
  (or roster (and (boundp 'zettel-workspace-roster-view) zettel-workspace-roster-view)))

(defun zettel-workspace-verbs--all-rows (&optional roster)
  "Return every row of ROSTER (default `zettel-workspace-roster-view'), in walk
order.
THE ONE WALK is `zettel-workspace-roster-walk' -- the tab bar's own -- so a verb
can never look for a row in fewer sections than the bar draws tabs from.
It holds the streams=' rows only: a merged workspace is in no stream
(`zettel-workspace-verbs--merged-rows')."
  (let ((roster (zettel-workspace-verbs--roster-or-view roster)))
    (mapcar (lambda (entry) (plist-get entry :row))
            (zettel-workspace-roster-walk roster))))

(defun zettel-workspace-verbs--merged-rows ()
  "Return every merged workspace\='s row, most recently merged first.
Read from the daemon\='s merged pages, every one
\(`zettel-workspace-roster-merged-entries-sync'), BLOCKING: only a lookup the
streams could not answer asks.  A page that cannot be read is recorded and
signalled, never answered as no merges."
  (mapcar (lambda (entry) (plist-get entry :row))
          (zettel-workspace-roster-merged-entries-sync (zettel-workspace-verbs--conn))))

(defun zettel-workspace-verbs--finished-rows (&optional roster)
  "Return the FINISHED rows -- exactly what OpenWorkspace can reopen.
ROSTER\='s (default `zettel-workspace-roster-view') finished rows in walk order,
then every merged workspace (`zettel-workspace-verbs--merged-rows'), which is
finished too and reopens the same way."
  (append (cl-remove-if-not #'zettel-workspace-roster-row-finished-p
                            (zettel-workspace-verbs--all-rows roster))
          (zettel-workspace-verbs--merged-rows)))

(defun zettel-workspace-verbs--repo-spaces (&optional roster)
  "Return ROSTER's repository spaces, in the resolver's order.
Each is its lead's open row (`zettel-workspace-roster-spaces')."
  (zettel-workspace-roster-spaces (zettel-workspace-verbs--roster-or-view roster)))

(defun zettel-workspace-verbs--repo-space-ref (lead)
  "Return repository space LEAD's `RepositoryRef'.
The echo token CreateWorkspace takes back."
  (zettel-workspace-roster-space-repository lead))

(defun zettel-workspace-verbs--repo-space-label (lead)
  "Return repository space LEAD's drawn name."
  (zettel-workspace-roster-space-name lead))

(defun zettel-workspace-verbs--repo-space-of-ws (ws &optional roster)
  "Return the repository space WS's row sits in, its lead's open row, or nil.
The default repository for a create started from inside a workspace: the
obvious answer is the repo the user is already working in.  The space's
whole tree is searched, its lead's own row included."
  (let ((ref (zettel-workspace-host-ref ws)))
    (when ref
      (cl-find-if
       (lambda (lead)
         (cl-find-if (lambda (row)
                       (equal (plist-get (zettel-workspace-roster-row-ref row) :id)
                              (plist-get ref :id)))
                     (zettel-workspace-roster-flatten (list lead))))
       (zettel-workspace-verbs--repo-spaces roster)))))

;;;; ---- The workspace verbs ----------------------------------------------

(defconst zettel-workspace-verbs--finish-children-prompt
  "This workspace has children. Cancel (x), Close all (a), Close and de-parent children (c)"
  "The question a finish of a workspace with open children asks, read by one key.")

(defconst zettel-workspace-verbs--finish-children-keys
  '((?x . :cancel) (?a . :all) (?c . :deparent))
  "The keys `zettel-workspace-verbs--finish-children-prompt' reads, each with its
answer.
CANCEL sends nothing.  ALL finishes every open child and every workspace
landing into the workspace, then the workspace.  DEPARENT finishes the
workspace alone: the daemon re-files its open children in their
repository='s own space with no parent, each keeping where it lands.")

(defun zettel-workspace-verbs--read-finish-children-choice ()
  "Read ONE key answering `zettel-workspace-verbs--finish-children-prompt'.
Return the key and its answer as (KEY . ANSWER).  `read-char-choice'
returns on the keystroke itself and refuses any other key in place."
  (assq (read-char-choice zettel-workspace-verbs--finish-children-prompt
                          (mapcar #'car zettel-workspace-verbs--finish-children-keys))
        zettel-workspace-verbs--finish-children-keys))

(defun zettel-workspace-verbs--offer-finish-children-choice (ws fields children verb resend deparent)
  "Ask what WS\='s finish does with its open family, answering that it asked.
FIELDS are a `WorkspaceHasOpenChildren' refusal\='s: the children and the
workspaces landing into WS.  CHILDREN, when `:all', answers in advance
\(a member of a family already being closed); otherwise the user answers
`zettel-workspace-verbs--finish-children-prompt' with one key:
- x sends nothing, and the family stays as it is.
- a takes every member through VERB (called with the member\='s
  `WorkspaceRef', `:all' and a continuation), one after another, the last
  listed first so a child goes before its parent, and RESEND then asks for
  WS\='s own finish again.
- c calls DEPARENT, which asks for WS\='s finish alone, its open children
  de-parented by the daemon in the same write.
The answer is recorded at INFO with its key and the children it concerns."
  (let* ((open (reverse (append (plist-get fields :children) (plist-get fields :landing-into))))
         (names (zettel-workspace-verbs--ref-labels open))
         (choice (if (eq children :all)
                     '(nil . :all)
                   (zettel-workspace-verbs--read-finish-children-choice))))
    (zettel-workspace--info ws "elisp.verbs.finish-children-chosen ws={ws} key={key} choice={choice} children={children}"
                      :ws ws :key (if (car choice) (char-to-string (car choice)) "none, already agreed")
                      :choice (prin1-to-string (cdr choice)) :children names)
    (pcase (cdr choice)
      (:cancel
       (message "zettel: finish of %s cancelled; its children stay open"
                (zettel-workspace-verbs--ref-label (plist-get fields :parent))))
      (:all
       (letrec ((next (lambda (rest)
                        (if rest
                            (funcall verb (car rest) :all
                                     (lambda () (funcall next (cdr rest))))
                          (funcall resend)))))
         (funcall next open)))
      (:deparent (funcall deparent)))
    t))

(defconst zettel-workspace-verbs-finish-outcomes
  '(("delivered" . :delivered) ("abandoned" . :abandoned))
  "The outcomes a user\='s finish names, by the word the user picks.
DELIVERED: the work ended with nothing to land.  ABANDONED: it was given
up, and its uncommitted changes go with the worktree.  A landing is its
own verb (`zettel-workspace-verb-land').")

(defun zettel-workspace-verb-finish (ws outcome &optional children done force)
  "Finish WS now with OUTCOME, `:delivered' or `:abandoned'.
The daemon stops WS\='s session and records the finish, and the tab goes on
its `finished\=' answer; the worktree is removed in the background after it
\(the branch stays).  The finish never asks to stand, so a blocked one is
answered at once.
A workspace with open children asks what to do with them
\(`zettel-workspace-verbs--offer-finish-children-choice') rather than refusing:
cancel, close them all with the same outcome, or close WS alone and
de-parent them.  CHILDREN answers in advance: `:all' closes them all, and
`:deparent' asks the daemon to de-parent them in the finish itself
\(FinishWorkspaceDelivered.deparent_children).  DONE is called once WS is
finished.
A FINISH OVER UNFINISHED WORK (a `blocked' or `uncommitted_changes'
refusal) asks y/n (`zettel-workspace-verbs--confirm-unfinished'), and a yes asks
again with FORCE, which closes WS over that work.  A forced finish still
refused echoes the daemon\='s own sentence, and the tab stays."
  (zettel-workspace-verbs--finish-ref (zettel-workspace-verbs--ref ws) ws outcome children done force))

(defun zettel-workspace-verbs--confirm-unfinished (ws name work resend)
  "Ask whether to close NAME, whose tab is WS, over its unfinished WORK.
A yes calls RESEND, which asks for the forced finish; a no leaves the
workspace open.  Either answer is recorded at INFO."
  (if (y-or-n-p (format "Workspace %s has unfinished work (%s). Close anyway? " name work))
      (progn
        (zettel-workspace--info ws "elisp.verbs.finish-forced ws={ws} work={work}" :ws name :work work)
        (funcall resend))
    (zettel-workspace--info ws "elisp.verbs.finish-force-declined ws={ws} work={work}" :ws name :work work)
    (message "zettel: %s stays open" name)))

(defun zettel-workspace-verbs--finish-ref (ref ws outcome children done &optional force)
  "Finish the workspace REF names, whose tab is WS, as
`zettel-workspace-verb-finish'.
WS is nil for a workspace with no tab here (a child folded away in the
sidebar), which has nothing to tear down.  OUTCOME, CHILDREN, DONE and
FORCE are `zettel-workspace-verb-finish'='s.  A member of a family closed with
WS
is asked about its own unfinished work, so FORCE never passes to it."
  (let ((name (or ws (zettel-workspace-verbs--ref-label ref))))
    ;; The worktree can go before the answer arrives and before the tab
    ;; teardown; records written in between are attributed to a workspace
    ;; whose registered directory has already gone.  The order is what
    ;; explains that, so it is declared at the moment it is given rather than
    ;; when it completes.  It also keeps the page of a workspace on its way
    ;; out from being loaded (`zettel-workspace-page-unload--load-ungated').
    (zettel-workspace--log-note-workspace-departing ws)
    (zettel-workspace-verbs--send
     #'zettel-workspace-rpc-finish-workspace (zettel-workspace-verbs--conn ws)
     (list :workspace ref :requester (list :arm :user)
           :outcome (list :arm outcome
                          :value (append (list :stand nil)
                                         (when (eq children :deparent)
                                           (list :deparent-children t))
                                         (when force
                                           (list :force t)))))
     :ws ws :op "finish"
     :on-success
     (lambda (value)
       (let ((arm (plist-get (plist-get value :outcome) :arm)))
         (if (eq arm :finished)
             (progn
               (when ws (zettel-workspace-verbs--teardown-tab ws "finish"))
               (when done (funcall done)))
           ;; A delivered or abandoned finish is answered `finished' and
           ;; nothing else: a landing\='s arm here is a breach.
           (zettel-workspace--log-forget-workspace-departure ws)
           (zettel-workspace--error ws "elisp.verbs.finish-unexpected-outcome ws={ws} outcome={outcome} arm={arm}"
                              :ws name :outcome (prin1-to-string outcome) :arm (prin1-to-string arm))
           (message "zettel: finish of %s answered %s, not finished; its tab stays" name arm))))
     :on-error
     (lambda (value)
       ;; A REFUSED finish removed nothing, so the order above is withdrawn.
       (zettel-workspace--log-forget-workspace-departure ws)
       ;; `blocked' and `uncommitted_changes' are unfinished work the user may
       ;; close over.  Every arm not claimed here falls through to the generic
       ;; refusal handling.
       (let ((refusal (zettel-workspace-verbs--refusal-arm value))
             (forced-again (lambda (children)
                             (zettel-workspace-verbs--finish-ref ref ws outcome children done t))))
         (pcase (plist-get refusal :arm)
           (:has-open-children
            (if (eq children :deparent)
                ;; A DE-PARENTING FINISH IS REFUSED ONLY FOR A WORKSPACE
                ;; LANDING INTO WS WHOSE MERGE STANDS.  A forced one discards
                ;; it, unless it is already deploying.
                (let ((landing (zettel-workspace-verbs--ref-labels
                                (plist-get (plist-get refusal :value) :landing-into))))
                  (zettel-workspace--info ws "elisp.verbs.finish-deparent-refused ws={ws} landing={landing}"
                                    :ws name :landing landing)
                  (if force
                      (message "finish refused: workspaces landing into %s are deploying (%s); ask again once they land"
                               name landing)
                    (zettel-workspace-verbs--confirm-unfinished
                     ws name (format "merges queued into it by %s are discarded" landing)
                     (lambda () (funcall forced-again children))))
                  t)
              (zettel-workspace-verbs--offer-finish-children-choice
               ws (plist-get refusal :value) children
               (lambda (member children next)
                 (zettel-workspace-verbs--finish-ref member (zettel-workspace--ws-by-ref-id (plist-get member :id))
                                               outcome children next))
               (lambda () (zettel-workspace-verbs--finish-ref ref ws outcome children done force))
               (lambda () (zettel-workspace-verbs--finish-ref ref ws outcome :deparent done force)))))
           (:blocked
            (let* ((blocked (plist-get refusal :value))
                   (summary (plist-get blocked :summary))
                   (why (if (and (stringp summary) (not (string-empty-p summary)))
                            summary
                          "see the workspace footer")))
              (zettel-workspace--info
               ws "elisp.verbs.finish-blocked ws={ws} turn={turn} live={live} merge={merge}"
               :ws name :turn (prin1-to-string (plist-get blocked :turn-in-flight)) :live (prin1-to-string (plist-get blocked :live-work))
               :merge (prin1-to-string (plist-get blocked :merge-queued)))
              (if force
                  (message "finish blocked -- %s" why)
                (zettel-workspace-verbs--confirm-unfinished
                 ws name why (lambda () (funcall forced-again children)))))
            t)
           (:uncommitted-changes
            (let ((fields (plist-get refusal :value)))
              (zettel-workspace--info ws "elisp.verbs.finish-uncommitted ws={ws} dir={dir}"
                                :ws name :dir (prin1-to-string (plist-get fields :dir)))
              (zettel-workspace-verbs--confirm-unfinished
               ws name "uncommitted changes, which are deleted"
               (lambda () (funcall forced-again children))))
            t)))))))

(defun zettel-workspace-verb-kill (ws)
  "Kill WS's session by force.  The workspace stays open with its tab.
The request carries a minted op id, so the daemon answers `accepted\=' the
moment it has refused nothing, and stops the session in the background;
the stop\='s end arrives on the progress channel, where a failure is
recorded at ERROR and echoed.  The tab is never torn down: WS stays open,
and its next prompt resumes the session."
  (let ((ref (zettel-workspace-verbs--ref ws))
        (op-id (zettel-workspace-mutation-progress-new-op-id)))
    (zettel-workspace-mutation-progress-register
     op-id
     :on-succeeded
     (lambda (_)
       (zettel-workspace--info ws "elisp.verbs.kill-finished ws={ws} op-id={op_id}" :ws ws :op_id op-id))
     :on-failed
     (lambda (arm value)
       (zettel-workspace--error ws "elisp.verbs.kill-failed ws={ws} op-id={op_id} arm={arm} value={value}"
                          :ws ws :op_id op-id :arm (prin1-to-string arm) :value (prin1-to-string value))
       (message "zettel: kill of %s FAILED: %s"
                ws (zettel-workspace-verbs--kill-failure-sentence arm value))))
    (zettel-workspace-verbs--send-op
     op-id #'zettel-workspace-rpc-kill-workspace (zettel-workspace-verbs--conn ws)
     (list :workspace ref :op-id op-id)
     :ws ws :op "kill"
     :on-accepted (lambda (_)
                    (zettel-workspace--info ws "elisp.verbs.kill-accepted ws={ws} op-id={op_id}" :ws ws :op_id op-id))
     :on-success (lambda (_)
                   (zettel-workspace--info ws "elisp.verbs.kill-done ws={ws}" :ws ws)))))

(defun zettel-workspace-verbs--kill-failure-sentence (arm value)
  "Word a kill failure ARM with VALUE for the echo area.
`:internal' carries the daemon\='s own sentence, the whole account of a
kill that failed after its ack."
  (pcase arm
    (:internal value)
    (_ (format "%S %S" arm value))))

(defun zettel-workspace-verb-open (ref)
  "Open the finished workspace named by REF.  Any revival is the daemon's.
The tab arrives through the roster push, not through this answer.

THE WAIT IS REPORTED, not only its outcome.  A re-open sits inside the
daemon\='s `Sessions.Start\=' -- a shim spawn plus a vendor resume -- for as
long as a create sits in `git worktree add\=', and for all of it Emacs used
to say one line on the way in and one on the way out.  So the request
carries a minted op id, exactly as a create\='s does, and the daemon pushes
the open\='s stages back on the daemon-level stream keyed on it
\(`workspace_mutation_progress.proto\').

THE OP IS FORGOTTEN ON EVERY TERMINAL PATH, because unlike a create the
open\='s outcome arrives on THIS rpc rather than on the progress channel:
nothing on the stream would ever retire the registration."
  (let ((op-id (zettel-workspace-mutation-progress-new-op-id))
        (name (or (plist-get ref :dir) "the workspace")))
    ;; Registered BEFORE the send, so a stage push cannot outrun its handler.
    (zettel-workspace-mutation-progress-register
     op-id
     :on-stage (lambda (stage) (zettel-workspace-workspace-progress-report :open stage)))
    (zettel-workspace-workspace-progress-report :open :requested name)
    ;; No ON-ERROR: the arm is NOT claimed, so the daemon-authored refusal is
    ;; worded by the shared dispatcher, and the op is retired by
    ;; `zettel-workspace-verbs--send-op' on every path, an unanswered open's included.
    (zettel-workspace-verbs--send-op
     op-id #'zettel-workspace-rpc-open-workspace (zettel-workspace-verbs--conn)
     (list :workspace ref :op-id op-id)
     :op "open"
     :on-success (lambda (_)
                   ;; The tab arrives on the roster push, and when it does it
                   ;; opens its panels as a re-open (owner ruling,
                   ;; 2026-09-13, item 6).
                   (zettel-workspace--panels-note-arrival-reason
                    (plist-get ref :id) "reopened")
                   (zettel-workspace-workspace-progress-report :open :completed name)))))

(defun zettel-workspace-verb-land (ws)
  "Enqueue the deploy of WS\='s work, run in WS: a finish whose outcome is LANDED.
Success means ENQUEUED.  The request is asked by the user and joins the
back of the queue; what the deploy does is WS\='s repository\='s own
`.zettel/lifecycle.yaml\=', and a repository with none refuses it.  WS
finishes once its deploy succeeds.  A failed deploy never finishes it, and
its failure is handed back to WS\='s conversation.

Emacs holds NO deploy state whatsoever: the deploy\='s whole life from the
queue onward is WS\='s own feed bubble, footer and roster row."
  (let ((ref (zettel-workspace-verbs--ref ws)))
    (zettel-workspace--info ws "elisp.verbs.land ws={ws}" :ws ws)
    (zettel-workspace-verbs--send
     #'zettel-workspace-rpc-finish-workspace (zettel-workspace-verbs--conn ws)
     (list :workspace ref
           :requester (list :arm :user)
           :outcome (list :arm :land :value (list :placement (list :arm :back))))
     :ws ws :op "land"
     :on-success (lambda (_) (message "deploy enqueued")))))

(defun zettel-workspace-verb-restart (ws)
  "Restart WS's backend and webapp page, immediately.
There is ONE mode.  The DAEMON owns everything the restart entails: it
interrupts the running turn and stops all detached work with bounded calls,
bounces the workspace's shim (hard-killing whatever did not stop), resumes
the same session with a fresh vendor-start run, releases prompts held
\"after reconnect\", and reloads the workspace's webapp page.

THE COMPOSER CLOSES THE MOMENT THE RESTART IS SENT, rather than waiting for
the `restarting' arm to come back over the host stream.  The send is async
and the bounce is later still, so between the two the gate would otherwise
read the dying generation's `:open' and take a prompt the daemon is about
to refuse (`zettel-workspace-host-take-restart-hold').  A REFUSED restart
bounces nothing, so its arm releases the hold again.

THE ANSWER IS THE OUTCOME (owner ruling, 2026-10-08: \"i expect it to just
restart instantly\").  The daemon answers once the restart happened, so a
success says nothing -- the fresh session and the page reload are what the
user sees -- and a relaunch that FAILED is its `relaunch_failed' arm,
recorded at ERROR and said in the echo area as a failure, never as a
refusal.

THE CALL HAS NO TIMEOUT (owner ruling, 2026-10-10).  A restart over a merge
in the middle of a step waits for that step -- a test run, a repair turn --
to finish before it happens, and the answer waits with it, however long that
takes; a dropped connection still ends the call
(`zettel-workspace-connect-unary')."
  (let ((ref (zettel-workspace-verbs--ref ws)))
    (zettel-workspace-host-take-restart-hold ws)
    (zettel-workspace-verbs--send
     #'zettel-workspace-rpc-restart-workspace (zettel-workspace-verbs--conn ws)
     (list :workspace ref)
     :ws ws :op "restart"
     :timeout :none
     :on-success
     (lambda (_)
       (zettel-workspace--info ws "elisp.verbs.restart-done ws={ws}" :ws ws))
     :on-error
     (lambda (value)
       ;; Every error arm gives back the hold taken for a bounce that did
       ;; not happen.  Only `relaunch_failed' is CLAIMED: it is a failure,
       ;; not a refusal, so it is said as one; every other arm still reports
       ;; itself through the generic refusal path.
       (zettel-workspace-host-release-restart-hold ws "restart-refused")
       (let ((arm (zettel-workspace-verbs--refusal-arm value)))
         (when (eq (plist-get arm :arm) :relaunch-failed)
           (let ((detail (plist-get (plist-get arm :value) :detail)))
             (zettel-workspace--error ws "elisp.verbs.restart-failed ws={ws} detail={detail}" :ws ws :detail (prin1-to-string detail))
             (message "zettel: the restart failed: %s" detail)
             t)))))))

(defun zettel-workspace-verb-interrupt (ws &optional confirm-agents)
  "Interrupt the running TURN of WS through the `Interrupt' verb.
This is the clean turn stop the footer's stop button drives, NOT a forced
restart: the session is not bounced and the agent is not resumed, only the
in-flight vendor query is ended.

EVERY STOP ASKS TO ROLL AN UNANSWERED PROMPT BACK: Emacs holds the composer
the prompt's words return to, so the turn target always carries
`roll_back_unanswered'.  When nothing has answered the running turn's
prompt, the daemon stops the turn by rolling the prompt back and answers
`rolled_back_unanswered': the composer is refilled exactly as after a
rollback, and the feed draws no \"interrupted\" marker.  A HELD prompt
the user sent behind the running turn, with nothing drawn in the feed since
it was queued, is taken back first and the same way: it leaves the held
section, its words refill the composer, and the turn runs on.

THE OUTCOME IS THE ARM, and every arm reaches the user.  `interrupted_turn'
says the turn was stopped, and why its prompt stayed when the rollback it
asked for was refused; `nothing_running' is a SUCCESS arm, not a
failure -- the daemon found the session already quiet -- so it is a calm
message rather than an error.  `merge_queue_offered' is the quiet
workspace whose sync merge is queued: the stop raised the merge-queue
question in the pinned merge bubble, so no rollback is offered and the
keyboard goes to the feed.  `interrupted_revisions' is a stop that found
the workspace rewriting final responses from highlighted words: it stopped
those rewrites and nothing else, so a turn in flight runs on and the next
press stops it.  `no_session' (the workspace never had a
session) is a daemon refusal reported through the generic path, likewise as
a message and never a raised error, so an idle workspace is a no-op with
feedback either way.

CONFIRM-AGENTS answers the `confirm_required' challenge: a turn stop while
detached agents are live is refused once, naming the count, and re-sent
with this set to also end them.  The challenge is surfaced to the user as a
yes/no question here rather than swallowed -- declining leaves the turn
running and says so.  Every other refusal (and the transport failure) is
surfaced loudly by the shared dispatcher."
  (let ((ref (zettel-workspace-verbs--ref ws)))
    (zettel-workspace-verbs--send
     #'zettel-workspace-rpc-interrupt (zettel-workspace-verbs--conn ws)
     (list :workspace ref
           :target (list :arm :turn :value (list :roll-back-unanswered t))
           :confirm-agents (and confirm-agents t))
     :ws ws :op "interrupt"
     :on-success
     (lambda (value)
       (pcase (plist-get value :arm)
         (:interrupted-turn
          (let ((refused (plist-get (plist-get value :value) :not-rolled-back)))
            (if (null refused)
                (progn
                  (zettel-workspace--info ws "elisp.verbs.interrupt-stopped ws={ws}" :ws ws)
                  (message "zettel: turn stopped"))
              ;; THE STOP HAPPENED, THE ROLLBACK DID NOT: the prompt stays in
              ;; the feed, and the reason is said beside the stop.
              (zettel-workspace--info ws "elisp.verbs.interrupt-stopped-not-rolled-back ws={ws} cause={cause}"
                                :ws ws :cause (prin1-to-string (plist-get refused :cause)))
              (message "zettel: turn stopped, prompt kept (%s)"
                       (zettel-workspace--input-rollback-refusal-text (plist-get refused :cause))))))
         (:rolled-back-unanswered
          ;; NOTHING HAD ANSWERED THE PROMPT: the stop rolled it back, and its
          ;; words return to the composer as after any rollback.
          (zettel-workspace--info ws "elisp.verbs.interrupt-rolled-back ws={ws}" :ws ws)
          (zettel-workspace--input-rollback-done ws (plist-get value :value)))
         (:nothing-running
          ;; NOTHING RUNNING IS THE STOP KEY'S SECOND PRESS: the daemon says
          ;; what rolling the latest prompt back offers, and input.el acts
          ;; on it.  No offer means there is no prompt to roll back.
          (let ((offer (plist-get (plist-get value :value) :rollback)))
            (zettel-workspace--info ws "elisp.verbs.interrupt-nothing-running ws={ws} offer={offer}"
                              :ws ws :offer (prin1-to-string (plist-get offer :arm)))
            ;; THE OFFER'S PICKER AND CONFIRMATION ARE READ IN THE COMMAND
            ;; LOOP, never in this response callback: a minibuffer read
            ;; inside a process sentinel turns the reader's escape into
            ;; "error in process sentinel: quit".
            (if offer
                (zettel-workspace--defer-to-main-thread
                 (lambda () (zettel-workspace--input-rollback-offer ws offer)))
              (message "zettel: nothing to interrupt"))))
         (:merge-queue-offered
          ;; THE STOP WAS ABOUT THE QUEUED MERGE: the daemon raised the
          ;; merge-queue question in the pinned merge bubble and touched
          ;; nothing else.  No rollback is offered; the keyboard goes to the
          ;; feed, where the question has taken focus.
          (zettel-workspace-verbs--focus-merge-queue-offer ws))
         (:interrupted-revisions
          ;; THE STOP REACHED THE RESPONSE REWRITES FIRST: each rewritten
          ;; response stands as it was, and a running turn runs on.
          (let ((count (plist-get (plist-get value :value) :count)))
            (zettel-workspace--info ws "elisp.verbs.interrupt-revisions ws={ws} count={count}" :ws ws :count (prin1-to-string count))
            (message "zettel: %s stopped" (zettel-workspace-plural-noun count "response update"))))
         (:interrupted-detached
          ;; A turn stop confirmed with live agents also ends them; the
          ;; daemon may answer with the fan-wide count rather than the bare
          ;; turn arm, so the count is stated when it comes.
          (let ((count (plist-get (plist-get value :value) :count)))
            (zettel-workspace--info ws "elisp.verbs.interrupt-detached ws={ws} count={count}" :ws ws :count (prin1-to-string count))
            (message "zettel: turn stopped, %s also ended"
                     (zettel-workspace-count-noun (or count 0) "agent"))))
         (arm
          (zettel-workspace--error ws "elisp.verbs.interrupt-unknown-outcome ws={ws} arm={arm}" :ws ws :arm (prin1-to-string arm))
          (message "zettel: the interrupt answer could not be read"))))
     :on-error
     (lambda (value)
       ;; `confirm_required' is the ONE arm this verb claims: it is a
       ;; CHALLENGE, not a dead end.  The user is asked whether to also stop
       ;; the live agents and, on yes, the identical request is re-sent with
       ;; `confirm_agents' set.  Declining is a decision, not a failure, so
       ;; it is a message rather than a refusal.  Every other arm is left
       ;; unclaimed (nil) and reported by the generic refusal path.
       (let ((refusal (zettel-workspace-verbs--refusal-arm value)))
         (when (eq (plist-get refusal :arm) :confirm-required)
           (let ((count (plist-get (plist-get refusal :value) :live-agent-count)))
             (zettel-workspace--warn ws "elisp.verbs.interrupt-confirm-required ws={ws} count={count}" :ws ws :count (prin1-to-string count))
             (if (yes-or-no-p
                  (format "Also stop %s the turn started? "
                          (zettel-workspace-count-noun (or count 0) "live agent")))
                 (zettel-workspace-verb-interrupt ws t)
               (zettel-workspace--info ws "elisp.verbs.interrupt-confirm-declined ws={ws}" :ws ws)
               (message "zettel: turn left running")))
           t))))))

(defun zettel-workspace-verbs--focus-merge-queue-offer (ws)
  "Hand the keyboard to WS's feed, where the merge-queue question stands.
The webview's own question takes focus inside the page; selecting the
webview window is what makes the next key reach it.  With no window
showing the webview the question still stands in the bubble, and the
message says where to answer it."
  (let ((win (zettel-workspace--webview-window ws)))
    (zettel-workspace--info ws "elisp.verbs.interrupt-merge-queue-offered ws={ws} webview-window={webview_window}"
                      :ws ws :webview_window (and win t))
    (when win (select-window win))
    (message "zettel: the merge is queued -- Evict, Prioritize or Cancel in its bubble")))

(defun zettel-workspace-verb-set-priority (ws priority)
  "Set WS's PRIORITY, or CLEAR it when PRIORITY is nil.
PRIORITY is the BARE level keyword -- `:p05', `:p1', `:p2' or `:p3' -- and
the level arm is built here.  Clearing is the ABSENCE of the field, never a
sentinel level, so a nil priority omits it from the request entirely."
  (let ((ref (zettel-workspace-verbs--ref ws)))
    (zettel-workspace-verbs--send
     #'zettel-workspace-rpc-set-workspace-priority (zettel-workspace-verbs--conn ws)
     (list :workspace ref :priority (zettel-workspace-verbs--level-arm priority))
     :ws ws :op "set-priority"
     :on-success
     (lambda (_)
       (message "zettel: priority %s" (or priority "cleared"))))))

(defun zettel-workspace-verb-set-backlogged (ws backlogged)
  "Move WS into the sidebar's backlog when BACKLOGGED, else back out.
A backlogged workspace keeps its session and its tab; the roster push that
follows takes the tab off the bar's drawing, numbering and navigation,
exactly as a collapsed repository's tabs are.  A success draws nothing
of its own beyond the echo: the push is the new state."
  (let ((ref (zettel-workspace-verbs--ref ws)))
    (zettel-workspace-verbs--send
     #'zettel-workspace-rpc-set-workspace-backlogged (zettel-workspace-verbs--conn ws)
     (list :workspace ref :visibility (list :arm (if backlogged :hide :show) :value nil))
     :ws ws :op (if backlogged "hide" "show")
     :on-success
     (lambda (_)
       (message "zettel: %s %s" ws (if backlogged "backlogged" "shown"))
       (zettel-workspace-verbs--land-after-visibility ws backlogged)))))

(defun zettel-workspace-verb-show-ref (ref)
  "Show the backlogged workspace REF names again, and land on it.
`zettel-workspace-verb-set-backlogged' showing, for a backlogged workspace this
editor does not hold (frontend.v1.RosterRowVisibility): it has no name
here, so it is addressed by its ref on the primary link.  Once shown it
is drawn, so the roster push marks it held and opens it, and the switch
requested on success lands the frame on it
\(`zettel-workspace-host-request-switch')."
  (zettel-workspace-verbs--send
   #'zettel-workspace-rpc-set-workspace-backlogged (zettel-workspace-verbs--conn)
   (list :workspace ref :visibility (list :arm :show :value nil))
   :op "show"
   :on-success
   (lambda (_)
     (message "zettel: %s shown" (zettel-workspace-verbs--ref-label ref))
     (zettel-workspace-host-request-switch ref 'show))))

(defun zettel-workspace-verbs--retry-outcome-text (outcome)
  "Return the echo for a decoded vendor-error retry OUTCOME, or nil for none.
A retry that was not scheduled says nothing: RET in an empty composer is
the ordinary no-op then, as it always was."
  (let ((v (plist-get outcome :value)))
    (pcase (plist-get outcome :arm)
      (:retried "zettel: retrying now")
      (:nothing-scheduled nil)
      (:busy (format "zettel: the session is busy (%s); the retry follows shortly"
                     (plist-get v :detail)))
      (:ended (format "zettel: the retry could not be made (%s)" (plist-get v :detail)))
      (arm (error "zettel-workspace-verbs: retry outcome arm %S has no wording" arm)))))

(defun zettel-workspace-verb-retry-vendor-error (ws)
  "Retry the turn the vendor failed in WS now, rather than at the countdown.
RET in an empty composer sends it (owner ruling, 2026-10-20): nothing goes
out as content, the shim's own continue prompt is the retry, and the
footer's countdown follows on the footer stream.  The echo says what the
shim did; a retry that was not scheduled is logged and says nothing."
  (zettel-workspace-verbs--send
   #'zettel-workspace-rpc-retry-vendor-error (zettel-workspace-verbs--conn ws)
   (list :workspace (zettel-workspace-verbs--ref ws))
   :ws ws :op "retry-vendor-error"
   :on-success
   (lambda (success)
     (let* ((outcome (plist-get success :outcome))
            (text (zettel-workspace-verbs--retry-outcome-text outcome)))
       (zettel-workspace--info ws "elisp.verbs.retry-vendor-error ws={ws} outcome={outcome}"
                         :ws ws :outcome (prin1-to-string (plist-get outcome :arm)))
       (when text (message "%s" text))))))

;;;; ---- UpdateRemoteControlMode (`SPC j C') -----------------------------
;;
;; REMOTE CONTROL makes a workspace's session reachable from claude.ai and
;; its mobile app through the vendor's Remote Control bridge.  The DAEMON
;; owns the per-workspace mode (unset, it is on for a repository's main
;; worktree and off otherwise) and resolves a toggle from the mode it reads
;; at that moment, so the command sends the `toggle' arm and reports the
;; mode the daemon says the request left.  The webapp's topbar chip is the
;; same request.

(defcustom zettel-workspace-remote-control-timeout-seconds 60
  "Seconds `zettel-workspace-remote-control-toggle' waits for the daemon's answer.
Turning the mode on for a workspace with no shim starts one, and a
session bring-up can outlast an ordinary verb's deadline."
  :type 'number
  :group 'zettel-workspace)

(defun zettel-workspace-verbs--remote-control-refusal-text (ws arm)
  "Word the decoded UpdateRemoteControlMode refusal ARM for WS, or nil.
Nil for the two handover arms, `transferring_away' and `not_yet_adopted',
which are left to the generic refusal path and so to host.el's handover:
they are a rollout's ordering, never a failure to show.  `vendor_refused'
says the mode is recorded although the bridge did not come up."
  (let ((v (plist-get arm :value)))
    (pcase (plist-get arm :arm)
      (:unknown-workspace
       (format "remote control refused: the daemon does not know %s" ws))
      (:workspace-ref-mismatch
       (format "remote control refused: %s's identity is stale; the daemon registers it at %s"
               ws (plist-get v :registry-dir)))
      (:vendor-refused
       (format "remote control for %s is recorded, but claude.ai refused the bridge: %s"
               ws (plist-get v :detail)))
      ((or :transferring-away :not-yet-adopted) nil)
      (other (error "zettel-workspace-verbs: remote control refusal arm %S has no wording" other)))))

(defun zettel-workspace-remote-control-toggle (&optional ws)
  "Turn remote control over for WS, the current workspace by default.
Remote control makes the workspace's session reachable from claude.ai and
its mobile app.  The daemon reads the workspace's mode and turns it; the
echo names the mode the request left, or why it was refused."
  (interactive)
  (let ((ws (or ws (zettel-workspace-verbs--selected-ws "Turn remote control over for: "))))
    (when (or (null ws) (zettel-workspace--pseudo-workspace-name-p ws))
      (zettel-workspace--info '(:zettel-workspace-central "the command found no workspace to address")
                        "elisp.verbs.remote-control-no-workspace ws={ws}" :ws (prin1-to-string ws))
      (user-error "zettel: no current workspace to turn remote control over for"))
    (zettel-workspace-verbs--send
     #'zettel-workspace-rpc-update-remote-control-mode (zettel-workspace-verbs--conn ws)
     (list :workspace (zettel-workspace-verbs--ref ws) :action (list :arm :toggle :value nil))
     :ws ws :op "remote-control"
     :timeout zettel-workspace-remote-control-timeout-seconds
     :on-success
     (lambda (success)
       (let ((on (plist-get success :on)))
         (zettel-workspace--info ws "elisp.verbs.remote-control ws={ws} on={on}" :ws ws :on (prin1-to-string on))
         (message "zettel: remote control %s for %s" (if on "on" "off") ws)))
     :on-error
     (lambda (value)
       (let* ((arm (zettel-workspace-verbs--refusal-arm value))
              (text (zettel-workspace-verbs--remote-control-refusal-text ws arm)))
         (when text
           (zettel-workspace--warn ws "elisp.verbs.remote-control-refused ws={ws} arm={arm} fields={fields}"
                             :ws ws :arm (prin1-to-string (plist-get arm :arm)) :fields (prin1-to-string (plist-get arm :value)))
           (message "zettel: %s" text)
           t))))))

(defun zettel-workspace-verbs--keepalive-outcome-text (outcome)
  "Return the words for one backlogged workspace's decoded keep-alive OUTCOME."
  (let ((v (plist-get outcome :value)))
    (pcase (plist-get outcome :arm)
      (:sent "sent")
      (:not-running "not running")
      (:failed (format "failed (%s)" (plist-get v :detail)))
      (:skipped
       (let* ((reason (plist-get v :reason))
              (rv (plist-get reason :value)))
         (pcase (plist-get reason :arm)
           (:busy (format "skipped: %s" (plist-get rv :detail)))
           (:detached-work-live
            (format "skipped: %d background item(s) running" (plist-get rv :live-items)))
           (:cache-lapsed "skipped: its cache already lapsed")
           (arm (error "zettel-workspace-verbs: keep-alive skip arm %S has no wording" arm)))))
      (arm (error "zettel-workspace-verbs: keep-alive outcome arm %S has no wording" arm)))))

(defun zettel-workspace-verbs-describe-backlogged-keepalives (workspaces)
  "Return the one line reporting the decoded keep-alive WORKSPACES.
Every workspace whose keep-alive was sent is counted; every other one is
named, by its directory's base name, beside what happened to it."
  (if (null workspaces)
      "no backlogged workspaces to keep warm"
    (let ((sent (cl-count-if (lambda (ws) (eq (plist-get (plist-get ws :outcome) :arm) :sent))
                             workspaces))
          (others (cl-remove-if (lambda (ws) (eq (plist-get (plist-get ws :outcome) :arm) :sent))
                                workspaces)))
      (string-join
       (cons (format "keep-alive sent to %d of %d backlogged workspace(s)" sent (length workspaces))
             (mapcar (lambda (ws)
                       (format "%s %s"
                               (file-name-nondirectory
                                (directory-file-name (plist-get (plist-get ws :workspace) :dir)))
                               (zettel-workspace-verbs--keepalive-outcome-text (plist-get ws :outcome))))
                     others))
       " · "))))

(defun zettel-workspace-send-backlogged-keepalives ()
  "Send one keep-alive to every backlogged workspace's session.
Each backlogged workspace's cache is otherwise left to lapse; the keep-alive
moves its lapse later, and the backlog's countdowns follow on the
roster stream.  The echo says how each one went."
  (interactive)
  (zettel-workspace-verbs--send
   #'zettel-workspace-rpc-send-backlogged-keepalives (zettel-workspace-verbs--conn) nil
   :op "send-backlogged-keepalives"
   :on-success
   (lambda (value)
     (let ((workspaces (plist-get value :workspaces)))
       (zettel-workspace--info zettel-workspace--global-log-scope
                         "elisp.verbs.backlogged-keepalives workspaces={workspaces}" :workspaces (prin1-to-string workspaces))
       (message "zettel: %s" (zettel-workspace-verbs-describe-backlogged-keepalives workspaces))))))

(defconst zettel-workspace-verbs-fold-backlog-request
  '(:change (:arm :fold-section
             :value (:section (:arm :backlog) :fold (:arm :collapse))))
  "The UpdateSidebarView request that folds the sidebar's backlog.")

(defun zettel-workspace-verbs-fold-backlog (conn)
  "Fold the sidebar's backlog on CONN.
The editor sends it once per startup (startup.el), so the backlog always opens
folded (owner request, 2026-10-27); unfolding it afterwards is the
sidebar's own ask.  The roster push that follows carries the fold."
  (zettel-workspace-verbs--send
   #'zettel-workspace-rpc-update-sidebar-view conn zettel-workspace-verbs-fold-backlog-request
   :op "fold-backlog"))

(defun zettel-workspace-verbs--land-after-visibility (ws backlogged)
  "Request the switch an accepted visibility change of WS lands on.
A SHOW lands on WS itself, which is what bringing a workspace back is for.

A HIDE REQUESTS NOTHING: the daemon owns its landing.  Hiding the
workspace the user stands on selects the most recently selected
workspace the bar still draws (the daemon's SetWorkspaceBacklogged), and the
frame follows that selection off the roster push
\(`zettel-workspace-roster-apply-current').  A second landing requested here
raced the daemon's and won, so a hide always ended on the first tab --
and hiding a workspace the user did NOT stand on moved them too."
  (if backlogged
      (zettel-workspace--info ws "elisp.verbs.hide-landing ws={ws} owner=daemon" :ws ws)
    (zettel-workspace-host-request-switch ws 'show)))

(defun zettel-workspace-verb-swap (ws target)
  "Exchange the places of WS and TARGET in the registry order.
WS takes TARGET's place and TARGET takes WS's; every other workspace keeps
its own.  The two must be siblings of one repository (both top-level, or
children of one parent); any other tab is refused and said in words
\(`zettel-workspace-verbs--no-tab-to-take').  The tab bar and the sidebar are
both views of the registry, and the new order arrives on the roster
stream, so success changes no editor state."
  (zettel-workspace-verbs--send
   #'zettel-workspace-rpc-swap-workspaces (zettel-workspace-verbs--conn ws)
   (list :workspace (zettel-workspace-verbs--ref ws) :target (zettel-workspace-verbs--ref target))
   :ws ws :op "swap"
   :on-success
   (lambda (_)
     (message "zettel: swapped %s with %s" ws target))
   :on-error
   (lambda (value) (zettel-workspace-verbs--no-tab-to-take "swap" ws target value))))

(defun zettel-workspace-verbs--no-tab-to-take (op ws target value)
  "Claim refusal VALUE of tab-slot gesture OP when it says no tab can be taken.
NO TAB TO TAKE IS AN ANSWER, NOT A FAULT: the user pressed the tab of a
workspace of another repository (`:other-repository') or another family
\(`:not-siblings', a child's tab always following its parent's), and the
daemon said why WS cannot take TARGET's tab.
Recorded at INFO and said in words, answering non-nil; every other arm is
left to the arm-generic report."
  (let ((arm (plist-get (zettel-workspace-verbs--refusal-arm value) :arm)))
    (when (memq arm '(:other-repository :not-siblings))
      (zettel-workspace--info ws "elisp.verbs.{op}-no-tab ws={ws} target={target} arm={arm}" :op op :ws ws :target target :arm (prin1-to-string arm))
      (if (eq arm :other-repository)
          (message "zettel: %s and %s are in different repositories, so %s cannot take that tab"
                   ws target ws)
        (message "zettel: %s and %s are not siblings, so %s cannot take that tab"
                 ws target ws))
      t)))

(defun zettel-workspace-verb-move (ws target)
  "Move WS onto TARGET's tab, the tabs between shifting over.
The daemon places WS just before TARGET when it comes from a later tab and
just after TARGET's family when it comes from an earlier one; the two must
be siblings in the sidebar's arrangement, and any other pair is refused.
The new order arrives on the roster stream, so success changes no editor
state."
  (zettel-workspace-verbs--send
   #'zettel-workspace-rpc-move-workspace (zettel-workspace-verbs--conn ws)
   (list :workspace (zettel-workspace-verbs--ref ws) :target (zettel-workspace-verbs--ref target))
   :ws ws :op "move"
   :on-success
   (lambda (_)
     (message "zettel: moved %s onto %s's tab" ws target))
   :on-error
   (lambda (value) (zettel-workspace-verbs--no-tab-to-take "move" ws target value))))

(cl-defun zettel-workspace-verb-create (repository form
                                             &rest keys
                                             &key initial-prompt name
                                             prompt context
                                             owner fork-of model priority
                                             allow-ungated conn resent)
  "Create a workspace in REPOSITORY under FORM.
FORM is the creation form's BARE ARM KEYWORD -- `:standard' or
`:one-shot' -- and that arm's own fields ride as keyword arguments beside
it, because a caller at a keybinding writes facts, not nested oneofs.

  `:standard' takes INITIAL-PROMPT (plain text, wrapped as `UserSaid'),
    and NAME; both are optional, and each absence is the statement the
    proto asks for -- an empty workspace, a daemon-minted name.  The
    editor names no deploy hooks: the workspace deploys by its
    repository='s own config.
  `:one-shot' takes PROMPT (required -- a one-shot IS its prompt) and
    CONTEXT, the optional `WorkspaceRef' of the workspace the commission
    is about, which the daemon names in a note opening the commission.
    THERE IS NO FINISH CHOICE: on completion the agent finishes the
    workspace (the daemon='s completion directive, appended to the
    commission), and what that does is the repository='s deploy config.

NOTHING IS IMPLIED: the request names its requester, its relationship
and its context origin, and this function spells each from what the user
did.  The requester is always the user, because every editor create is
one.  OWNER is the `WorkspaceRef' of the parent a CHILD is made under,
which by default it is cut from and lands into; without it the workspace
is a PEER, cut from and landing on the primary branch.
FORK-OF is the `WorkspaceRef' whose conversation the new workspace
copies; without it the context is fresh.  The editor makes a child only
as a fork of its owner, which lands itself and so carries no owner
notice.  MODEL, PRIORITY (a bare level keyword) and ALLOW-UNGATED are the
remaining creation facts and are omitted when nil.

A DAEMON HANDING OVER CREATES NOTHING NEW (creategate): it refuses with
`transferring_away' naming its successor, and the same create is sent
there once that successor is accepted
(`zettel-workspace-verbs--create-handed-over').
CONN is the connection the create is sent on, the primary link when nil;
RESENT marks the one resend, which is never resent again.

CREATING A WORKSPACE NEVER MOVES THE USER (owner ruling, 2026-10-16).
No creation -- standard, named fork or one-shot -- selects what it
made: the user may be typing in a minibuffer, or simply working where they
stand, and the new tab appearing on the bar is the whole of the news.

Nothing else happens on success: THE DAEMON names and creates everything,
and the new workspace's tab arrives through the roster push."
  ;; OPTION B.  The create is ACKED at once and worked in the daemon's
  ;; background, detached from this request so a client deadline can never kill
  ;; `git worktree add' mid-run.  Its staged progress and terminal outcome
  ;; arrive on the daemon-level WatchDaemon stream keyed on OP-ID -- the one
  ;; channel open before this workspace exists.  The callbacks that render them
  ;; are registered BEFORE the send, so a progress event never outruns them.
  (let ((op-id (zettel-workspace-mutation-progress-new-op-id))
        (arrival-reason (if fork-of "forked" "created"))
        ;; THE ACK AND THE PROGRESS STREAM ARE TWO CHANNELS, so the daemon's
        ;; first stage push can overtake the rpc's own ack.  Once anything
        ;; later in the sequence has been shown, the ack has nothing left to
        ;; say and would only put an older line over a newer one.
        (progressed nil))
    (zettel-workspace-verbs-register-create-progress
     op-id arrival-reason (lambda () (setq progressed t)))
    ;; THE ACK UX IS IMMEDIATE: the minibuffer reflects the create the instant
    ;; the command runs, not when the slow work finishes -- the owner's rule
    ;; that phases are messages, not only a mode line.
    (zettel-workspace-workspace-progress-report :create :requested)
    (zettel-workspace-verbs--send-op
     op-id #'zettel-workspace-rpc-create-workspace (or conn (zettel-workspace-verbs--conn))
     (list :repository repository
           :form (zettel-workspace-verbs--create-form
                  form :initial-prompt initial-prompt :name name
                  :prompt prompt :context context
                  :relationship (zettel-workspace-verbs--relationship owner))
           :requester (list :arm :user)
           :context-origin (if fork-of
                               (list :arm :fork :value fork-of)
                             (list :arm :fresh))
           :model model
           :priority (zettel-workspace-verbs--level-arm priority)
           :allow-ungated allow-ungated
           :op-id op-id)
     :op "create"
     :on-accepted
     (lambda (accepted)
       (zettel-workspace--info '(:zettel-workspace-central "workspace creation and daemon administration can precede workspace ownership")
                         "elisp.verbs.create-accepted op-id={op_id} joined={joined}" :op_id op-id :joined (prin1-to-string (plist-get accepted :joined)))
       ;; THE WHOLE SEQUENCE IS SHOWN (owner ruling, 2026-09-27): accepted,
       ;; then every stage the daemon pushes, then created or FAILED.  An ack
       ;; that JOINED an identical pending create says so instead.
       (unless progressed
         (zettel-workspace-workspace-progress-report
          :create (if (plist-get accepted :joined) :joined :accepted))))
     :on-success
     ;; A daemon that answered success synchronously (an op_id it did not
     ;; honor) still landed the workspace: run the terminal and drop the op.
     ;; Its completion is said exactly as the stream's is; the answer carries
     ;; the minted ref and no name, so the line names the minted directory.
     (lambda (success)
       (zettel-workspace-workspace-progress-report
        :create :completed (plist-get (plist-get success :workspace) :dir))
       (zettel-workspace--panels-note-arrival-reason
        (plist-get (plist-get success :workspace) :id) arrival-reason))
     :on-error
     ;; A SYNCHRONOUS refusal (validation, an unknown repository) is answered
     ;; on the rpc before the work detaches, so no progress will follow: the
     ;; op is retired (`zettel-workspace-verbs--send-op') and the refusal worded,
     ;; falling through for arms it does not claim.  A handover's refusal is
     ;; the one answered by sending the create on instead.
     (lambda (value)
       (or (and (not resent)
                (zettel-workspace-verbs--create-handed-over
                 value
                 (lambda (successor)
                   (apply #'zettel-workspace-verb-create repository form
                          :conn successor :resent t keys))))
           (zettel-workspace-verbs--create-refusal value))))))

(defun zettel-workspace-verbs--create-handed-over (value resend)
  "Send on a create the daemon refused, from VALUE, because it is handing over.
Answers non-nil when VALUE is the `transferring_away' arm, which it claims:
RESEND is called with the successor\='s connection at once when that
successor is already accepted, and otherwise at its acceptance
\(`zettel-workspace-link-on-successor-accepted'), so nothing is ever sent to an
unproven daemon.  The arm is an ordinary answer during a handover, so it is
INFO; one naming no address is a contract breach, said as the create\='s
failure."
  (let ((refusal (zettel-workspace-verbs--refusal-arm value))
        (scope '(:zettel-workspace-central "workspace creation and daemon administration can precede workspace ownership")))
    (when (eq (plist-get refusal :arm) :transferring-away)
      (let ((address (plist-get (plist-get refusal :value) :address)))
        (if (or (null address) (string-empty-p address))
            (progn
              (zettel-workspace--error scope "elisp.verbs.create-handed-over-without-address address={address}" :address (prin1-to-string address))
              (zettel-workspace-workspace-progress-report
               :create :failed "the daemon refused it as handing over but named no successor"))
          (zettel-workspace--info scope "elisp.verbs.create-handed-over address={address}" :address (prin1-to-string address))
          (let ((successor (zettel-workspace-link-successor-at address)))
            (if successor
                (funcall resend successor)
              (zettel-workspace--info scope "elisp.verbs.create-awaiting-successor address={address}" :address (prin1-to-string address))
              (zettel-workspace-link-on-successor-accepted resend)))))
      t)))

(defun zettel-workspace-verbs-register-create-progress (op-id arrival-reason &optional on-progress)
  "Register the editor\='s create callbacks for the create reporting on OP-ID.
THE ONE WAY A CREATE\='S PROGRESS IS SHOWN, whoever started it: every
stage, a wait for the network, the completion and a failure are said in
the minibuffer, and the created workspace\='s ARRIVAL-REASON (\"created\"
or \"forked\") is claimed so it opens its panels when its tab arrives,
never being selected.  ON-PROGRESS, when given, is called before each of
them, so a caller can tell its own ack line apart from later news.  Call
it BEFORE the request that starts the create is sent, so no progress
event can outrun it."
  (cl-flet ((progressed () (when on-progress (funcall on-progress))))
    (zettel-workspace-mutation-progress-register
     op-id
     :on-stage
     (lambda (stage)
       (progressed)
       (zettel-workspace-verbs--create-stage-message stage))
     ;; A CREATE HELD FOR THE NETWORK IS WAITING, NOT FAILED: it is said as a
     ;; wait, and its creation arrives later on this same op.
     :on-waiting-for-network
     (lambda (_waiting)
       (progressed)
       (zettel-workspace-workspace-progress-report :create :waiting-for-network))
     :on-succeeded
     (lambda (value)
       (progressed)
       (let ((ref (plist-get value :workspace))
             (name (plist-get value :name)))
         (zettel-workspace-workspace-progress-report :create :completed name)
         ;; The minted ref is the FIRST place this workspace has an identity;
         ;; the arrival reason is claimed here so the workspace, which is
         ;; never selected, still opens its panels when its tab arrives.
         (zettel-workspace--panels-note-arrival-reason (plist-get ref :id) arrival-reason)))
     :on-failed
     (lambda (arm detail)
       (progressed)
       (zettel-workspace-verbs--create-failure arm detail)))))

(defun zettel-workspace-verbs--create-stage-message (stage)
  "Echo the minibuffer line for a create STAGE keyword.
The wording lives in `zettel-workspace-workspace-progress-phases\=' with every
other phase of every other way of making a workspace, so the create\='s
stages and the open\='s cannot drift into two vocabularies.  A stage with
no template is reported as the contract breach it is, never invented."
  (zettel-workspace-workspace-progress-report :create stage))

(defun zettel-workspace-verbs--create-failure (arm detail)
  "Surface a background create's failure LOUDLY, never silently.
ARM is the failure kind -- `:refusal' with a typed CreateWorkspaceError
value, or `:internal' with the daemon's own sentence (the full cause is in
the daemon log)."
  (pcase arm
    (:refusal
     ;; The SAME wording a synchronous refusal gets: the create-specific
     ;; refusals Emacs words itself, and every other arm falls through.
     (unless (zettel-workspace-verbs--create-refusal detail)
       (zettel-workspace-verbs--on-refusal nil "create" detail)))
    (:internal
     (zettel-workspace--error '(:zettel-workspace-central "workspace creation and daemon administration can precede workspace ownership")
                        "elisp.verbs.create-failed-internal detail={detail}" :detail (prin1-to-string detail))
     (zettel-workspace-workspace-progress-report :create :failed detail))
    (_
     (zettel-workspace--error '(:zettel-workspace-central "workspace creation and daemon administration can precede workspace ownership")
                        "elisp.verbs.create-failed-unknown arm={arm} detail={detail}" :arm (prin1-to-string arm) :detail (prin1-to-string detail))
     (zettel-workspace-workspace-progress-report :create :failed "the daemon named no cause"))))

(defun zettel-workspace-verbs--create-refusal (value)
  "Surface a daemon refusal of a create, from VALUE, as the create\='s FAILURE.
Answers non-nil when it claimed the arm.  It claims every arm except
`not_yet_adopted\=', which is the rollout\='s ordering rather than a failure
and falls through to the generic refusal handling that routes it to the
handover.  `transferring_away\=' reaches here only from the one resend
\(`zettel-workspace-verbs--create-handed-over\='), and is a failure then.

A REFUSED CREATE IS A FAILED CREATE, AND IT IS SAID AS ONE (owner ruling,
2026-09-27).  A synchronous refusal and one that arrives later on the
progress stream both reach the user through the SAME
`zettel-workspace-workspace-progress-report\=' `:failed\=' phase every other
create failure uses: an ERROR record and the minibuffer line
\"zettel: workspace creation FAILED: ...\".  A refusal drawn only as a
WARNING in *Messages* arrived after the user had moved on and read as
nothing having happened."
  (when-let ((sentence (zettel-workspace-verbs--create-refusal-sentence value)))
    (zettel-workspace-workspace-progress-report :create :failed sentence)
    t))

(defun zettel-workspace-verbs--create-refusal-sentence (value)
  "Word the refusal VALUE of a create, or answer nil for `not_yet_adopted\='.
The create-specific arms are worded by their own functions; every other
arm is named by its keyword and its own fields."
  (let* ((refusal (zettel-workspace-verbs--refusal-arm value))
         (keyword (plist-get refusal :arm)))
    (cond
     ;; Reached only by the one resend (`zettel-workspace-verbs--create-handed-over'):
     ;; the successor was handing over too.
     ((eq keyword :transferring-away)
      "the daemon's successor was itself handing over, so nothing was created; create it again")
     ((memq keyword zettel-workspace-verbs--handover-arms) nil)
     ((eq keyword :standing-down)
      "the daemon is standing down and created nothing; create it again once it is back")
     ((eq keyword :naming-failed)
      (zettel-workspace-verbs--create-naming-refusal-sentence (plist-get refusal :value)))
     ((eq keyword :one-shot-policy-missing)
      (zettel-workspace-verbs--create-policy-refusal-sentence (plist-get refusal :value)))
     ((eq keyword :inside-temporary-directory)
      (zettel-workspace-verbs-temporary-directory-sentence (plist-get refusal :value)))
     ((eq keyword :invalid-name)
      (zettel-workspace-verbs--create-invalid-name-sentence (plist-get refusal :value)))
     ((eq keyword :model-not-in-catalog)
      (zettel-workspace-verbs--create-model-not-in-catalog-sentence (plist-get refusal :value)))
     ((eq keyword :model-catalog-unknown)
      (let ((unknown (plist-get refusal :value)))
        (format "no models are known yet for the login %s, so the model %S could not be checked; create without a model"
                (abbreviate-file-name (plist-get unknown :config-dir)) (plist-get unknown :model))))
     (t
      (format "the daemon refused it: %s%s"
              (if keyword (substring (symbol-name keyword) 1) "unstated")
              (zettel-workspace-verbs--refusal-fields refusal))))))

;; A TEMPORARY FOLDER IS NEVER REGISTERED (owner ruling, 2026-10-06): the
;; daemon refuses a repository or workspace whose directory lies inside a
;; temporary root, on the `inside_temporary_directory' arm of
;; RegisterWorkspaceError, RegisterRepositoryError and CreateWorkspaceError.
;; All three carry the same two fields, and all three are worded HERE.

(defun zettel-workspace-verbs-temporary-directory-sentence (fields)
  "Word an `inside_temporary_directory\=' refusal whose fields are FIELDS.
FIELDS is the decoded (:dir DIR :temporary-root ROOT); the sentence names
both, because the directory and why it was refused are the whole answer."
  (format "%s is inside the temporary directory %s; Zettel does not register temporary folders"
          (plist-get fields :dir) (plist-get fields :temporary-root)))

(defun zettel-workspace-verbs-register-refusal-sentence (dir value)
  "Word the daemon\='s refusal VALUE of registering DIR as a workspace.
VALUE is a decoded `RegisterWorkspaceError\='.  Every arm the contract
declares has its own sentence; an arm this function has not been taught
is named by its keyword and fields rather than dropped."
  (let* ((arm (zettel-workspace-verbs--refusal-arm value))
         (keyword (plist-get arm :arm)))
    (pcase keyword
      (:inside-temporary-directory
       (zettel-workspace-verbs-temporary-directory-sentence (plist-get arm :value)))
      (:not-a-worktree (format "%s is not a git worktree" dir))
      (:parent-not-open (zettel-workspace-verbs-family-sentence "register" keyword (plist-get arm :value)))
      (:transferring-away
       (format "%s is being handed over to the successor daemon at %s; add it again once the handover ends"
               dir (plist-get (plist-get arm :value) :address)))
      (_ (format "the daemon refused %s: %s%s" dir
                 (if keyword (substring (symbol-name keyword) 1) "unstated")
                 (zettel-workspace-verbs--refusal-fields arm))))))

(defun zettel-workspace-verbs--create-naming-refusal-sentence (failed)
  "Word a `naming_failed\=' refusal whose fields are FAILED.

EVERY DYNAMICALLY CREATED WORKSPACE IS NAMED BY THE MODEL, and this one
could not be: there is no truncation fallback, so the create is refused
rather than given a name nobody chose.  The sentence names the cause and
what the model last said, because those are what say whether to retry or
to supply a name by hand."
  (let ((cause (plist-get failed :cause))
        (answer (plist-get failed :answer))
        (attempts (plist-get failed :attempts)))
    (format "the workspace could not be named (%s, %s)%s"
            cause (zettel-workspace-count-noun attempts "attempt")
            (if (and answer (not (string-empty-p answer)))
                (format " -- the model answered %S" answer)
              ""))))

(defun zettel-workspace-verbs--create-model-not-in-catalog-sentence (refused)
  "Word a `model_not_in_catalog\=' refusal whose fields are REFUSED.
The sentence names the model, the login, and the models that login does
offer, because the user\='s next move is to name one of them."
  (format "the login %s does not offer the model %S; it offers %s"
          (abbreviate-file-name (plist-get refused :config-dir))
          (plist-get refused :model)
          (string-join (zettel-workspace-verbs--model-names (plist-get refused :options)) ", ")))

(defun zettel-workspace-verbs--create-invalid-name-sentence (invalid)
  "Word an `invalid_name\=' refusal whose fields are INVALID.
A SUPPLIED NAME IS THE BRANCH, THE WORKTREE DIRECTORY AND THE TAB LABEL,
so the daemon refuses one that breaks the naming rule before building
anything.  The sentence quotes the name and the part that broke the
rule, and states the rule, because the user\='s next move is to type a
name that keeps it."
  (let ((name (plist-get invalid :name))
        (component (plist-get invalid :component)))
    (format "the name %S is not a workspace name: %s"
            name
            (pcase (plist-get invalid :rule)
              (:slug (format "its last part %S must be lowercase words joined by single hyphens, like fix-login"
                             component))
              (:prefix (if (string-empty-p component)
                           "it has an empty part between slashes"
                         (format "its prefix %S must be letters and digits joined by single . _ or -"
                                 component)))
              (:reserved (format "%S is the name Zettel keeps for its own standing workspace"
                                 component))))))

(defun zettel-workspace-verbs--create-policy-refusal-sentence (missing)
  "Word a `one_shot_policy_missing\=' refusal whose fields are MISSING.

A ONE-SHOT RUNS ITS REPOSITORY\='S OWN POLICY, and the daemon detects a
repository that states none -- Emacs never looks at the filesystem for
this.  The sentence names the directory the user must write and the
files it needs, because the user\='s next move is to write exactly those."
  (let ((dir (plist-get missing :policy-dir))
        (files (plist-get missing :missing-files)))
    (format "%s states no one-shot policy -- write %s"
            (plist-get missing :repository-root)
            (if files
                (format "%s in %s" (string-join files ", ") dir)
              dir))))

(defun zettel-workspace-verbs-select-minted (ref dispatched-at &optional lander)
  "Stand on the workspace REF names, once the daemon has minted it.

DISPATCHED-AT is `zettel-workspace-host-editor-switch-count\=' when the user
made the gesture that minted REF.  THE LANDING IS WITHDRAWN once the user
has switched workspaces IN EMACS since then, whether before the answer or
while the landing waits for its tab: the user has moved on, and dragging
them back to the new workspace takes them off their own choice.  A
sidebar row\='s click is such a switch, relayed to Emacs; a switch an
agent made is not the user\='s move and withdraws nothing
\(`zettel-workspace-host--editor-switches\=').

LANDER is HOW the landing is made, and defaults to
`zettel-workspace-verbs--land-on\=' -- a projectile switch to the minted
WORKTREE, which is right for every verb whose workspace is a worktree
Doom has never seen.  A verb whose workspace is a repository\='s MAIN
worktree passes `zettel-workspace-verbs--land-on-tab\=' instead; see that
function for why landing by DIRECTORY cannot be used there.

THE ANSWER IS WHEN THE WORKSPACE EXISTS.  A minted `WorkspaceRef\' is the
one place the identity is known before the roster push carries it, so
every verb that stands on a workspace it just asked for stands on it HERE
-- `RegisterWorkspace\''s ref for onboarding a directory, the open of a
finished workspace from the switcher.  A CREATE never comes here: no
creation moves the user (`zettel-workspace-verb-create\=').  Standing on the
directory any earlier is standing on a dir that is not a workspace yet:
`zettel-workspace-switch-to-project\' finds nothing to arm and Doom\'s
empty-project fallback lands the user on magit status instead of the
workspace\'s own panel.

The ref\'s `dir\' is the minted worktree, which is exactly what
`zettel-workspace-switch-to-project\' takes -- its argument is documented as a
PROJECT ROOT PATH.  A ref carrying no dir is REPORTED, never silently
skipped: the decoder already refuses a success without the ref, so a
missing dir is a contract breach and the user is owed the reason their
new workspace did not come up."
  (let ((dir (plist-get ref :dir))
        (id (plist-get ref :id))
        (land (or lander #'zettel-workspace-verbs--land-on)))
    (if (and dir (not (string-empty-p dir)))
        (let ((ws (zettel-workspace--ws-by-ref-id id)))
          (zettel-workspace--info
           (if ws
               ws
             '(:zettel-workspace-central
               "a minted workspace awaiting its roster row has no sink"))
           "elisp.verbs.select-minted dir={dir}" :dir dir)
          ;; Owner ruling 2026-10-11: a registered or reopened workspace is
          ;; landed on when it becomes available, unless the user switched
          ;; in Emacs meanwhile.
          (cond
           ((zettel-workspace-verbs--landing-withdrawn-p ref dispatched-at "answered"))
           (ws
            (zettel-workspace-verbs--land ref "already-a-tab" ws land))
           (t
            ;; THE TAB IS NOT HERE YET.  The minted ref is the daemon's
            ;; ANSWER, and the workspace itself reaches Emacs on the ROSTER
            ;; stream -- `zettel-workspace-roster--open-tab' is the whole of its
            ;; editor-side birth.  The answer beats that push, so landing
            ;; here found no workspace at the directory, armed no panels
            ;; (`zettel-workspace--switch-project-arm-panels' logged
            ;; branch=not-a-workspace) and Doom's empty-project fallback put
            ;; MAGIT STATUS in the main area instead of the new workspace's
            ;; own panel.  Whether the push won that race decided whether a
            ;; freshly made workspace came up on itself at all.
            ;;
            ;; So the landing WAITS FOR THE TAB, exactly the way
            ;; `zettel-workspace--ffw-pending-fire' waits for one: the arrival of
            ;; the tab fires it. Nothing here polls, retries or schedules --
            ;; a tab that never arrives simply leaves the landing pending.
            (zettel-workspace-verbs--pending-landing-register ref dispatched-at land))))
      (zettel-workspace--error '(:zettel-workspace-central
                           "a malformed minted reference owns no workspace sink")
                         "elisp.verbs.select-minted-no-dir ref={ref}" :ref (prin1-to-string ref))
      (message "zettel: the new workspace carries no directory to switch to"))))

(defun zettel-workspace-verbs-project-created (ref)
  "Stand on the workspace REF names: the sidebar='s new-project form made it.
The daemon made the project -- its directory, its repository and first
commit -- and registered the repository exactly as
`zettel-workspace-add-project='
does, so REF is the repository='s MAIN worktree, and the landing is the
one a registered workspace takes (`zettel-workspace-verbs-select-minted=').
The lander is `zettel-workspace-verbs--land-on-tab=': a main worktree='s tab
carries the daemon='s name, not its directory='s basename.

The gesture was made in a page, so the switch count is taken as the push
arrives: a switch the user makes in Emacs from then on withdraws the
landing.  An event, never replayed, so a reconnect never lands."
  (zettel-workspace--info '(:zettel-workspace-central
                      "a minted workspace awaiting its roster row has no sink")
                    "elisp.verbs.project-created id={id} dir={dir}"
                    :id (plist-get ref :id) :dir (plist-get ref :dir))
  (zettel-workspace--panels-note-arrival-reason (plist-get ref :id) "registered")
  (zettel-workspace-verbs-select-minted ref (zettel-workspace-host-editor-switch-count)
                                  #'zettel-workspace-verbs--land-on-tab))

(defvar zettel-workspace-verbs--pending-landing nil
  "The `WorkspaceRef' of a minted workspace whose tab has not arrived yet.
LATEST WINS, and there is only ever one: a landing moves the user, and
the user stands in one place -- so a second mint supersedes a first that
is still waiting rather than queueing behind it.  Cleared the moment it
fires, so nothing here outlives the arrival it waits on.")

(defun zettel-workspace-verbs--landing-withdrawn-p (ref dispatched-at edge)
  "Return non-nil when the landing on REF is withdrawn at EDGE.
It is withdrawn when the user has switched workspaces in Emacs since
DISPATCHED-AT (`zettel-workspace-verbs-select-minted\='); the withdrawal is
recorded at INFO, since an automatic move that did not happen must not
be invisible.  EDGE names where the landing was judged, for the record."
  (let ((now (zettel-workspace-host-editor-switch-count)))
    (unless (= now dispatched-at)
      (zettel-workspace--info '(:zettel-workspace-central
                          "a withdrawn landing moves the user to no workspace")
                        "elisp.verbs.landing-withdrawn id={id} dir={dir} edge={edge} reason=user-switched dispatched-at={dispatched_at} now={now}"
                        :id (plist-get ref :id) :dir (plist-get ref :dir) :edge edge :dispatched_at dispatched-at :now now)
      t)))

(defun zettel-workspace-verbs--land (ref why ws land)
  "Stand on WS named by REF through LAND, recording WHY.
The move is Emacs\='s own, not a switch the user made
(`zettel-workspace-host-automatic-switch\=').

A MINIBUFFER HOLDS THE LANDING (`zettel-workspace--when-minibuffer-free\='): it
arrives on a roster push, whenever that is, and moving the frame then
would take the user out of the prompt they are typing in.  A landing
released after its workspace left the roster has nowhere to stand, and
is recorded rather than made."
  (zettel-workspace--when-minibuffer-free
   ws (format "landing why=%s" why) 'landing
   (lambda (released)
     (if (and released (not (equal (zettel-workspace--ws-by-ref-id (plist-get ref :id)) ws)))
         (zettel-workspace--info '(:zettel-workspace-central "a landing whose workspace left owns no sink")
                           "elisp.verbs.landing-dropped ws={ws} id={id} reason=workspace-gone"
                           :ws ws :id (plist-get ref :id))
       (let ((zettel-workspace-host-automatic-switch t))
         (funcall land ref why ws))))))

(defun zettel-workspace-verbs--land-on (ref why ws)
  "Stand on workspace WS named by REF, recording WHY the landing ran now."
  (let ((dir (plist-get ref :dir)))
    (zettel-workspace--info ws "elisp.verbs.land-on ws={ws} dir={dir} why={why}" :ws ws :dir dir :why why)
    (zettel-workspace-switch-to-project dir)))

(defvar zettel-workspace-verbs--pending-landing-dispatched-at nil
  "The switch count `zettel-workspace-verbs--pending-landing\=' was dispatched at.
Set and cleared with the ref it belongs to; see
`zettel-workspace-verbs-select-minted\='.")

(defvar zettel-workspace-verbs--pending-landing-lander nil
  "The lander `zettel-workspace-verbs--pending-landing=' is waiting to be made
with.
Kept beside the ref rather than inside it because the ref is a decoded
`WorkspaceRef=' -- a wire value -- and an editor-local choice about HOW
to stand on it is not part of that contract.  Set and cleared with the
ref it belongs to, so the two can never disagree.")

(defun zettel-workspace-verbs--land-on-tab (ref why ws)
  "Stand on workspace WS by switching to ITS OWN TAB, recording WHY.

A LANDING BY DIRECTORY IS NOT A LANDING BY IDENTITY, and for a
repository\='s MAIN worktree the difference is the whole bug.
`zettel-workspace-verbs--land-on\=' stands on the workspace through
`zettel-workspace-switch-to-project\=', i.e. through projectile, and Doom\='s
`+workspaces-switch-to-project-h\=' then picks the perspective by the
project directory\='s BASENAME.  A minted worktree\='s perspective is
named after its own directory, so for create, fork and register that
lookup finds the workspace\='s own tab.  The main worktree\='s workspace
carries the DAEMON\='S name, which is not that basename, so the lookup
missed, Doom minted a perspective of its own from the window
configuration of the perspective the user was standing in, and the
origin workspace\='s frame came up as the repository that had just been
registered (`SPC j .\=' from iterm-2 turned iterm-2 into
explanation-engine).

So the landing switches to the tab the ROSTER opened for this
workspace -- `zettel-workspace--ws-switch\=', which can only ever activate a
perspective that already exists and so cannot rename, recycle or
re-point the one being left.  The tab is guaranteed to be there: this
lander is only ever reached with WS resolved from the ref id, which is
the roster row itself."
  (zettel-workspace--info ws "elisp.verbs.land-on-tab ws={ws} dir={dir} why={why}"
                    :ws ws :dir (plist-get ref :dir) :why why)
  (zettel-workspace--ws-switch ws))

(defun zettel-workspace-verbs--pending-landing-register (ref dispatched-at &optional lander)
  "Record REF as the landing waiting for its tab to reach the roster.
DISPATCHED-AT and LANDER are as `zettel-workspace-verbs-select-minted\='
documents."
  (zettel-workspace--info '(:zettel-workspace-central "workspace creation and daemon administration can precede workspace ownership") "elisp.verbs.pending-landing-registered dir={dir} id={id}"
                    :dir (plist-get ref :dir) :id (plist-get ref :id))
  (setq zettel-workspace-verbs--pending-landing-lander
        (or lander #'zettel-workspace-verbs--land-on))
  (setq zettel-workspace-verbs--pending-landing-dispatched-at dispatched-at)
  (setq zettel-workspace-verbs--pending-landing ref))

(defun zettel-workspace-verbs--pending-landing-fire (&rest _)
  "Land on the pending minted workspace once its tab exists.
Installed on `zettel-workspace-roster-update-functions', the hook the roster
runs after it has reconciled a push into tabs, so the ARRIVAL of the tab
is what lands the user, unless the user has switched in Emacs since the
dispatch (`zettel-workspace-verbs-select-minted\=').  Fires exactly once: the
pending ref is cleared before the landing runs or is withdrawn."
  (when-let* ((ref zettel-workspace-verbs--pending-landing)
              (id (plist-get ref :id)))
    (let ((ws (zettel-workspace--ws-by-ref-id id)))
      (if ws
          (let ((land (or zettel-workspace-verbs--pending-landing-lander
                          #'zettel-workspace-verbs--land-on))
                (dispatched-at zettel-workspace-verbs--pending-landing-dispatched-at))
            (setq zettel-workspace-verbs--pending-landing nil
                  zettel-workspace-verbs--pending-landing-dispatched-at nil
                  zettel-workspace-verbs--pending-landing-lander nil)
            (zettel-workspace--info ws "elisp.verbs.pending-landing-arrived ws={ws} id={id}" :ws ws :id id)
            (unless (zettel-workspace-verbs--landing-withdrawn-p ref dispatched-at "tab-arrived")
              (zettel-workspace-verbs--land ref "tab-arrived" ws land)))
        ;; A LANDING THAT IS STILL WAITING SAYS SO.  Nothing here polls or
        ;; times out -- a tab that never arrives simply leaves the landing
        ;; pending -- and for as long as that lasted the log went silent
        ;; between `pending-landing-registered\=' and nothing at all: a
        ;; register whose row came back FINISHED drew no tab, and three minutes
        ;; of waiting left no record saying what was being waited for.  Once
        ;; per push, which is why it is DEBUG.
        (zettel-workspace--log '(:zettel-workspace-central
                           "a landing whose tab has not arrived owns no workspace sink")
                         "elisp.verbs.pending-landing-waiting id={id} dir={dir}"
                         :id id :dir (plist-get ref :dir))))))

;; `zettel-workspace-roster-update-functions' is roster.el's, and roster.el loads
;; AFTER this file (config.el); `add-hook' binds the symbol itself, and a
;; later `defvar' leaves an already-bound variable alone, so the
;; registration holds either way.
(defvar zettel-workspace-roster-update-functions)
(add-hook 'zettel-workspace-roster-update-functions #'zettel-workspace-verbs--pending-landing-fire)

(defun zettel-workspace-verbs--relationship (owner)
  "Return the `WorkspaceRelationship\' oneof for OWNER, a `WorkspaceRef\' or nil.
An owner makes a CHILD of it, and no owner a PEER."
  (if owner
      (list :arm :child :value (list :parent owner))
    (list :arm :peer)))

(cl-defun zettel-workspace-verbs--create-form (form &key initial-prompt name
                                              prompt context relationship)
  "Return the creation-form oneof for the bare arm keyword FORM.
The two forms take disjoint facts, so each arm reads only its own, and
both carry RELATIONSHIP."
  (pcase form
    (:standard
     (list :arm :standard
           :value (list :initial-prompt (and initial-prompt
                                             (zettel-workspace-verbs--said initial-prompt))
                        :name name
                        :relationship relationship)))
    (:one-shot
     (list :arm :one-shot
           :value (list :prompt (and prompt (zettel-workspace-verbs--said prompt))
                        :context context
                        :relationship relationship)))
    (_ (user-error "zettel: unknown creation form %S" form))))

;;;; ---- The daemon-admin verbs -------------------------------------------

(defun zettel-workspace-verbs--shutdown-action (action)
  "Return the codec action oneof for the FLAT shutdown ACTION.
The `DrainReason' nested inside `schedule' and `now' is spelled flat too,
so it is translated on the way past rather than left half-converted."
  (let* ((oneof (zettel-workspace-verbs--arm action))
         (fields (plist-get oneof :value)))
    (if (plist-get fields :reason)
        (list :arm (plist-get oneof :arm)
              :value (plist-put (copy-sequence fields) :reason
                                (zettel-workspace-verbs--arm (plist-get fields :reason))))
      oneof)))

(defun zettel-workspace-verb-shutdown-schedule (action)
  "Send ACTION to UpdateShutdownSchedule.
ACTION is the request's action spelled FLAT: `(:arm :schedule :at-ms N
:reason REASON)', `(:arm :cancel)' or `(:arm :now :reason REASON)', where
REASON is itself a flat `DrainReason' arm.  The reason is REQUIRED on both
schedule and now: every client's restart line names it."
  (zettel-workspace-verbs--send
   #'zettel-workspace-rpc-update-shutdown-schedule (zettel-workspace-verbs--conn)
   (list :action (zettel-workspace-verbs--shutdown-action action))
   :op "shutdown-schedule"
   :on-success
   (lambda (_) (message "zettel: shutdown %s" (plist-get action :arm)))))

(defun zettel-workspace-verbs--merge-queue-on-error (action value)
  "Claim UpdateMergeQueue's `unknown_repository' refusal of ACTION, else nil.
The arm is EMPTY -- the echoed ref is the only identity involved -- so the
repository it names is the one this verb sent, and that is what the log
context and the message carry.  Every other arm falls through to the
arm-generic reporting by answering nil."
  (let* ((arm (zettel-workspace-verbs--refusal-arm value))
         (keyword (plist-get arm :arm)))
    (when (eq keyword :unknown-repository)
      (zettel-workspace--warn '(:zettel-workspace-central "workspace creation and daemon administration can precede workspace ownership") "elisp.verbs.merge-queue-unknown-repository action={action} repository={repository}"
                        :action (prin1-to-string (plist-get action :arm)) :repository (prin1-to-string (plist-get action :repository)))
      (message "merge-queue refused: the daemon's registry does not hold repository %S"
               (plist-get action :repository))
      t)))

(defun zettel-workspace-verb-merge-queue (action)
  "Send ACTION to UpdateMergeQueue.
ACTION is spelled FLAT: `(:arm :pause :repository REF)', `(:arm :resume
:repository REF)' or `(:arm :evict :workspace REF)'.  A nil `repository'
is the daemon-wide switch and is omitted from the encoding.  The user
asks: Emacs acts on the queue for nobody else."
  (zettel-workspace-verbs--send
   #'zettel-workspace-rpc-update-merge-queue (zettel-workspace-verbs--conn)
   (list :action (zettel-workspace-verbs--arm action) :requester '(:arm :user))
   :op "merge-queue"
   :on-success
   (lambda (_) (message "zettel: merge queue %s" (plist-get action :arm)))
   :on-error
   (lambda (value) (zettel-workspace-verbs--merge-queue-on-error action value))))

;;;; ---- Deploy -----------------------------------------------------------
;;
;; THE DAEMON OWNS DEPLOYS.  Emacs only ASKS: the daemon builds every
;; component, decides what is out of date by content hash and restarts or
;; reloads exactly that.  The answer is the deploy's DECISIONS, one outcome
;; per component; what follows arrives on the surfaces that already carry it
;; (a handover's announcement, a shim bounce, this Emacs's own
;; `reload_elisp').

(defcustom zettel-workspace-deploy-timeout-seconds 900
  "Seconds `zettel-workspace-deploy' waits for the daemon's answer.
The answer comes after the daemon has BUILT every component, which is the
whole stack's build, so it is far longer than an ordinary verb's deadline."
  :type 'number
  :group 'zettel-workspace)

(defun zettel-workspace-verbs--deploy-component-name (component)
  "Return the DeployComponent keyword COMPONENT as its bare name."
  (substring (symbol-name component) 1))

(defun zettel-workspace-verbs--deploy-outcome-phrase (outcome)
  "Return the decision OUTCOME, a (:arm ARM :value V), as a short phrase."
  (let ((value (plist-get outcome :value)))
    (pcase (plist-get outcome :arm)
      (:up-to-date "up to date")
      (:restarted "restarted")
      (:handing-over
       (format "handing over %s (%d busy%s)"
               (zettel-workspace-count-noun (plist-get value :workspaces) "workspace")
               (plist-get value :busy)
               (if (plist-get value :forced) ", forced" "")))
      (:restarting
       (format "restarting for state layout %d→%d, %s (%d busy%s)"
               (plist-get value :running-state-layout)
               (plist-get value :fresh-state-layout)
               (zettel-workspace-count-noun (plist-get value :workspaces) "workspace")
               (plist-get value :busy)
               (if (plist-get value :forced) ", forced" "")))
      (:shims
       (let ((bounces (plist-get value :bounces)))
         (format "%d bounced now, %d registered"
                 (cl-count :bounced-now bounces
                           :key (lambda (b) (plist-get (plist-get b :when) :arm)))
                 (cl-count :registered bounces
                           :key (lambda (b) (plist-get (plist-get b :when) :arm))))))
      (:reload-pushed
       (format "reload pushed to %d" (plist-get value :recipients)))
      (:deferred-to-successor "deferred to the successor")
      (arm (format "%S" arm)))))

(defun zettel-workspace-verbs--deploy-on-success (force value)
  "Report the DeploySuccess VALUE of a deploy sent with FORCE.
One log record per component outcome, then one echo-area line naming every
component's decision."
  (let ((components (plist-get value :components)))
    (dolist (outcome components)
      (zettel-workspace--info '(:zettel-workspace-central "a deploy is daemon administration spanning every workspace") "elisp.verbs.deploy-component component={component} build={build} decision={decision} detail={detail}"
                        :component (zettel-workspace-verbs--deploy-component-name (plist-get outcome :component))
                        :build (plist-get outcome :build)
                        :decision (prin1-to-string (plist-get (plist-get outcome :outcome) :arm))
                        :detail (prin1-to-string (plist-get (plist-get outcome :outcome) :value))))
    (message "zettel: deploy%s: %s"
             (if force " (forced)" "")
             (if components
                 (mapconcat
                  (lambda (outcome)
                    (format "%s %s"
                            (zettel-workspace-verbs--deploy-component-name (plist-get outcome :component))
                            (zettel-workspace-verbs--deploy-outcome-phrase (plist-get outcome :outcome))))
                  components "; ")
               "no component was listed"))))

(defun zettel-workspace-verbs--deploy-refusal-sentence (cause)
  "Return the DeployError CAUSE, a (:arm ARM :value V), as its sentence."
  (let ((value (plist-get cause :value)))
    (pcase (plist-get cause :arm)
      (:build-failed
       (format "the %s build failed, so nothing was deployed: %s%s"
               (plist-get value :step) (plist-get value :detail)
               (if (string-empty-p (or (plist-get value :log) ""))
                   ""
                 (format " (log: %s)" (plist-get value :log)))))
      (:already-deploying "a deploy is already running; ask again when it ends")
      (:already-rolling-out
       (format "a handover is already in flight, waiting on %s"
               (or (and (plist-get value :waiting-on)
                        (mapconcat #'identity (plist-get value :waiting-on) ", "))
                   "no workspace")))
      (:joining "this daemon is a successor still joining a handover")
      (:service-restart-failed
       (format "%s did not come back onto the fresh build: %s"
               (zettel-workspace-verbs--deploy-component-name (plist-get value :component))
               (plist-get value :detail)))
      (:install-failed
       (format "the %s artifact could not be installed, so nothing was restarted: %s"
               (zettel-workspace-verbs--deploy-component-name (plist-get value :component))
               (plist-get value :detail)))
      (arm (format "the daemon refused with %S" arm)))))

(defconst zettel-workspace-verbs--deploy-fault-arms
  '(:build-failed :install-failed :service-restart-failed)
  "The DeployError arms the daemon ALSO stands as a `deploy_failed' fault.
A build, an install or a service restart that did not go through opens
the daemon-scoped fault, which WatchDaemon tells this Emacs as a standing
loud fault and daemon-link.el echoes (`zettel-workspace-link--faults-standing')
-- whoever started the deploy.  So for these arms THE PUSHED LINE IS THE
ONE ECHO: the verb records its refusal and leaves the minibuffer to it,
rather than saying one failure twice.")

(defun zettel-workspace-verbs--deploy-on-error (value)
  "Report the DeployError VALUE loudly, and claim it.
Every arm is an ERROR record carrying its fields.  An arm the daemon also
stands as a `deploy_failed' fault (`zettel-workspace-verbs--deploy-fault-arms')
is echoed by that fault's push; every other arm is echoed here, with its
detail."
  (let* ((cause (plist-get value :cause))
         (arm (plist-get cause :arm))
         (central '(:zettel-workspace-central "a deploy is daemon administration spanning every workspace")))
    (zettel-workspace--error central "elisp.verbs.deploy-refused arm={arm} fields={fields}"
                       :arm (prin1-to-string arm) :fields (prin1-to-string (plist-get cause :value)))
    (if (memq arm zettel-workspace-verbs--deploy-fault-arms)
        (zettel-workspace--log central "elisp.verbs.deploy-refusal-echoed-by-its-fault arm={arm} sentence={sentence}"
                         :arm (prin1-to-string arm) :sentence (prin1-to-string (zettel-workspace-verbs--deploy-refusal-sentence cause)))
      (message "zettel: deploy refused: %s"
               (zettel-workspace-verbs--deploy-refusal-sentence cause)))
    t))

(defun zettel-workspace-deploy (&optional force)
  "Ask the daemon to deploy the checkout's current source.
The daemon builds every component and restarts or reloads exactly what is
out of date; an unforced deploy ENDS NO TURN.  With a prefix argument the
deploy is FORCED: every out-of-date shim is bounced at once and an
out-of-date daemon hands over at once, ending running turns, so it asks
first.  The answer is reported in one echo-area line plus a log record per
component; every refusal is reported loudly with its detail."
  (interactive "P")
  (let ((force (and force t)))
    (when (and force
               (not (yes-or-no-p
                     "A forced deploy ends every running turn in an out-of-date workspace.  Deploy anyway? ")))
      (zettel-workspace--info '(:zettel-workspace-central "a deploy is daemon administration spanning every workspace") "elisp.verbs.deploy-force-declined")
      (user-error "zettel: forced deploy cancelled"))
    (zettel-workspace--info '(:zettel-workspace-central "a deploy is daemon administration spanning every workspace") "elisp.verbs.deploy-requested force={force}" :force force)
    (zettel-workspace-verbs--send
     #'zettel-workspace-rpc-deploy (zettel-workspace-verbs--conn)
     (list :force force)
     :op "deploy"
     :timeout zettel-workspace-deploy-timeout-seconds
     :on-success (lambda (value) (zettel-workspace-verbs--deploy-on-success force value))
     :on-error #'zettel-workspace-verbs--deploy-on-error)))

;;;; ---- Health -----------------------------------------------------------

(defconst zettel-workspace-verbs-health-buffer "*zettel-workspace-health*"
  "Buffer every health pull renders into.")

(defun zettel-workspace-verbs--health-insert (lines)
  "Append LINES to the health buffer and show it in the shared popup."
  (with-current-buffer (get-buffer-create zettel-workspace-verbs-health-buffer)
    (goto-char (point-max))
    (dolist (line lines) (insert line "\n")))
  (zettel-workspace-popup-show (get-buffer zettel-workspace-verbs-health-buffer)))

(defun zettel-workspace-verbs--fault-line (fault indent)
  "Render FAULT as one line, prefixed by INDENT.
THE KIND IS THE FAULT CLASS; the detail SUPPLEMENTS it, never replaces it
(HostFault, DaemonFault and SessionFault all say so), so both are
printed.  Every family renders through this ONE formatter so a doctor
reads the same shape whichever stream the fault came from.  A fault with
no kind arm is a contract breach the decoder refuses, so reaching here
without one is loud rather than silently detail-only."
  (let ((kind (plist-get (plist-get fault :kind) :arm))
        (detail (plist-get fault :detail)))
    (if kind
        (format "%s- %s: %s" indent (substring (symbol-name kind) 1) detail)
      (zettel-workspace--error '(:zettel-workspace-context "daemon health has no workspace while session health inherits its request workspace") "elisp.verbs.fault-without-kind detail={detail}" :detail (prin1-to-string detail))
      (format "%s- unknown-kind: %s" indent detail))))

(defun zettel-workspace-verbs--fault-lines (faults)
  "Return one rendered line per fault in FAULTS."
  (mapcar (lambda (fault) (zettel-workspace-verbs--fault-line fault "  ")) faults))

(defun zettel-workspace-verbs--render-verdict (title verdict extra)
  "Render VERDICT under TITLE into the health buffer, followed by EXTRA lines.
UNHEALTHY IS AN ANSWER: it arrives inside success carrying its faults, so
both arms render the same way and neither is treated as a failure."
  (pcase (plist-get verdict :arm)
    (:healthy
     (zettel-workspace--info '(:zettel-workspace-context "daemon health has no workspace while session health inherits its request workspace") "elisp.verbs.health title={title} verdict=healthy" :title title)
     (zettel-workspace-verbs--health-insert (append (list "" (format "%s: HEALTHY" title)) extra)))
    (:unhealthy
     (let ((faults (plist-get (plist-get verdict :value) :faults)))
       (zettel-workspace--warn '(:zettel-workspace-context "daemon health has no workspace while session health inherits its request workspace") "elisp.verbs.health title={title} verdict=unhealthy faults={faults}"
                         :title title :faults (length faults))
       (zettel-workspace-verbs--health-insert
        (append (list "" (format "%s: UNHEALTHY (%d fault(s))" title (length faults)))
                (zettel-workspace-verbs--fault-lines faults)
                extra))))
    (arm
     (zettel-workspace--error '(:zettel-workspace-context "daemon health has no workspace while session health inherits its request workspace") "elisp.verbs.health-unknown-arm title={title} arm={arm}" :title title :arm (prin1-to-string arm)))))

(defun zettel-workspace-daemon-health ()
  "Pull the daemon's own health verdict into `*zettel-workspace-health*'."
  (interactive)
  (zettel-workspace-verbs--send
   #'zettel-workspace-rpc-daemon-health (zettel-workspace-verbs--conn) nil
   :op "daemon-health"
   :on-success
   (lambda (verdict) (zettel-workspace-verbs--render-verdict "daemon" verdict nil))))

(defun zettel-workspace-session-health (&optional ws)
  "Pull WS's session health verdict into `*zettel-workspace-health*'.
The host stream's STANDING faults for WS are printed beside the pulled
ones: they are generation-scoped windows the daemon has already pushed,
and a doctor reading only the pull would miss them."
  (interactive)
  (let* ((ws (zettel-workspace-verbs--target-ws ws "Session health of: "))
         (ref (zettel-workspace-verbs--ref ws))
         (standing (zettel-workspace-host-faults ws))
         (extra (when standing
                  (cons (format "  standing host faults (%d):" (length standing))
                        (mapcar (lambda (f) (zettel-workspace-verbs--fault-line f "    "))
                                standing)))))
    (zettel-workspace-verbs--send
     #'zettel-workspace-rpc-session-health (zettel-workspace-verbs--conn ws)
     (list :workspace ref)
     :ws ws :op "session-health"
     :on-success
     (lambda (verdict)
       (zettel-workspace-verbs--render-verdict (format "session %s" ws) verdict extra)))))

;;;; ---- Interactive commands ---------------------------------------------

(defun zettel-workspace-verbs--read-finish-outcome (ws)
  "Ask how WS\='s work ended: `:delivered' or `:abandoned'.
The question has no default, so no keypress finishes a workspace without
saying how its work ended."
  (let ((choice (completing-read (format "Finish %s -- was the work delivered or abandoned? " ws)
                                 (mapcar #'car zettel-workspace-verbs-finish-outcomes) nil t)))
    (or (cdr (assoc choice zettel-workspace-verbs-finish-outcomes))
        (user-error "zettel: finish %s: choose delivered or abandoned" ws))))

(defun zettel-workspace-finish-workspace (&optional ws outcome)
  "Finish the current workspace, delivered or abandoned (`SPC j d\=', `SPC TAB d\=').
Asks whether the work was delivered (nothing to land) or abandoned (given
up); OUTCOME, `:delivered' or `:abandoned', answers that in advance.  The
workspace\='s session stops, its worktree is removed (the branch stays),
and the daemon purges it three days later.  Unfinished work never blocks
it for good: it asks y/n and then closes over it.  A landing is
`zettel-workspace-land-workspace\='."
  (interactive)
  (let* ((ws (zettel-workspace-verbs--target-ws ws "Finish workspace: "))
         (repository (zettel-workspace-verbs--repository-led-by ws)))
    (if repository
        (zettel-workspace-forget-repository ws repository)
      (let ((outcome (or outcome (zettel-workspace-verbs--read-finish-outcome ws))))
        (zettel-workspace--info ws "elisp.verbs.finish-chosen ws={ws} outcome={outcome}"
                          :ws ws :outcome (prin1-to-string outcome))
        (zettel-workspace-verb-finish ws outcome)))))

(defun zettel-workspace-verbs--repository-led-by (ws)
  "Return the `RepositoryRef\=' of the repository WS leads, or nil.
WS leads a repository when it is the open row leading that repository\='s
space (`zettel-workspace-roster-ws-repository-lead').  A lead is never finished:
the daemon refuses it (`repository_lead\='), so the delete key forgets the
whole repository instead."
  (let ((lead (zettel-workspace-roster-ws-repository-lead ws))
        (ref (zettel-workspace-host-ref ws)))
    (when (and lead ref (equal (plist-get lead :id) (plist-get ref :id)))
      (zettel-workspace-roster-ws-repository ws))))

(defun zettel-workspace-forget-repository (ws repository)
  "Make Zettel stop tracking REPOSITORY, the project WS leads.
Bound through `zettel-workspace-finish-workspace\=' (`SPC TAB d\=') when the
workspace is a repository\='s lead.  Asks y/n first, since every workspace
of the repository, open ones included, is stood down and its record
deleted.  NO FILE IS TOUCHED: the repository, its worktrees and its
branches stay on disk (`ForgetRepository\=')."
  (let ((dir (plist-get repository :dir)))
    (if (y-or-n-p (format "Stop tracking %s in Zettel, standing down all its workspaces? (no file is touched) " dir))
        (zettel-workspace-verb-forget-repository ws repository)
      (zettel-workspace--info ws "elisp.verbs.forget-repository-declined ws={ws} dir={dir}"
                        :ws ws :dir dir))))

(defun zettel-workspace-verb-forget-repository (ws repository)
  "Ask the daemon to forget REPOSITORY, sent from the lead workspace WS.
The editor drops the tabs when the roster that no longer holds them
arrives, so success only reports.  The two handover arms name a daemon
that is not the one asked: nothing was forgotten, so they are reported as
the failure they are rather than routed as a workspace\='s handover."
  (let ((dir (plist-get repository :dir)))
    (zettel-workspace-workspace-progress-report :forget-repository :requested dir)
    (zettel-workspace-verbs--send
     #'zettel-workspace-rpc-forget-repository (zettel-workspace-verbs--conn ws)
     (list :path dir)
     :ws ws :op "forget-repository"
     :on-success
     (lambda (value)
       (let ((forgotten (plist-get value :forgotten)))
         (zettel-workspace-workspace-progress-report
          :forget-repository :completed dir
          (apply #'+ (mapcar (lambda (entry) (length (plist-get entry :workspaces)))
                             forgotten)))))
     :on-error
     (lambda (value)
       (let ((arm (zettel-workspace-verbs--refusal-arm value)))
         (when (memq (plist-get arm :arm) '(:transferring-away :not-yet-adopted))
           (zettel-workspace--warn ws "elisp.verbs.forget-repository-handover ws={ws} dir={dir} arm={arm} fields={fields}"
                             :ws ws :dir dir :arm (prin1-to-string (plist-get arm :arm))
                             :fields (prin1-to-string (plist-get arm :value)))
           (zettel-workspace-workspace-progress-report
            :forget-repository :failed
            (format "a daemon handover is in progress (%s); ask again once it settles"
                    (substring (symbol-name (plist-get arm :arm)) 1)))
           t))))))

(defun zettel-workspace-kill-workspace (&optional ws)
  "Kill the current workspace's session by force (`SPC j x', `SPC TAB x').
Confirms first with a y/n question (owner ruling, 2026-09-27): the kill
ends the session mid-turn, so a stray keypress must not do it.  The
workspace stays open and keeps its tab."
  (interactive)
  (let ((ws (zettel-workspace-verbs--target-ws ws "Kill workspace session: ")))
    (if (y-or-n-p (format "Kill the session of workspace %s? " ws))
        (zettel-workspace-verb-kill ws)
      (zettel-workspace--info ws "elisp.verbs.kill-declined ws={ws}" :ws ws))))

(defun zettel-workspace-open-workspace ()
  "Re-open a finished workspace, chosen from the roster's finished rows."
  (interactive)
  (let* ((rows (zettel-workspace-verbs--finished-rows))
         (candidates (mapcar (lambda (row)
                               (cons (zettel-workspace-roster-row-name row)
                                     (zettel-workspace-roster-row-ref row)))
                             rows)))
    (unless candidates
      (user-error "zettel: the roster lists no finished workspaces"))
    (let* ((choice (completing-read "Open workspace: " (mapcar #'car candidates) nil t))
           (ref (cdr (assoc choice candidates))))
      (zettel-workspace--info '(:zettel-workspace-central "workspace creation and daemon administration can precede workspace ownership") "elisp.verbs.open-chosen name={name}" :name choice)
      (zettel-workspace-verb-open ref))))

(defun zettel-workspace-land-workspace (&optional ws)
  "Land the current workspace: enqueue its deploy (`SPC TAB M\=').
The workspace finishes, as landed, once its deploy succeeds."
  (interactive)
  (zettel-workspace-verb-land (zettel-workspace-verbs--target-ws ws "Land workspace: ")))

(defun zettel-workspace-restart-workspace (&optional ws)
  "Restart the current workspace's backend and webapp page (`SPC o C-c').
IMMEDIATE, with no graceful mode and no prefix argument: the running turn
and all detached work are hard-stopped, the workspace's shim is relaunched
(rebuilt first when stale) with the same session resumed, and the
workspace's webapp page reloads.  Prompts sent meanwhile are held \"after
reconnect\".  The daemon, the store and the sidecar are never touched.

For a STUCK workspace: a turn that never ends, a Claude SDK that does not
respond or failed to start, a stale shim build, a page out of sync.  Not
for a page-only reload (`SPC o l') and not when the daemon itself is down.
NOT A ROUTINE ACTION: a fresh shim or page may speak an API the older
running daemon does not."
  (interactive)
  (zettel-workspace-verb-restart (zettel-workspace-verbs--target-ws ws "Restart workspace: ")))

(defun zettel-workspace-interrupt-turn (&optional ws)
  "Interrupt the running turn of the current workspace (`C-c C-k').
The clean turn stop the footer's stop button drives: the in-flight vendor
query is ended, the session is left standing and the agent is not resumed.
When the stop would also end live detached agents the user is asked first.

WHEN NOTHING HAS ANSWERED THE RUNNING TURN'S PROMPT, the first press rolls
that prompt back as it stops the turn: its words land in the composer and
the feed shows no \"interrupted\" marker.  A prompt that cannot be rolled
back (the first of its conversation, say) is kept, the turn stopped, and
the reason said.

PRESSED AGAIN, with no turn in flight, it rolls the latest prompt back:
at once, the prompt landing in the composer, when nothing has answered it
in the feed yet; otherwise it lists the prompts a rollback can reach,
newest first with the time since each was sent and the context size
before it, and rolls back to the one picked after confirming.  With no
prompt to roll back it says there is nothing to interrupt.

With no turn in flight while the workspace's own sync merge is queued, it
rolls nothing back: it asks about the merge instead, in the pinned merge
bubble (Evict, Prioritize or Cancel), and hands the keyboard to the feed.
The press itself changes nothing on the queue."
  (interactive)
  (zettel-workspace-verb-interrupt (zettel-workspace-verbs--target-ws ws "Interrupt turn in workspace: ")))

;;;; ---- Priority ---------------------------------------------------------

(defconst zettel-workspace-verbs-priority-levels
  '(("P0.5" . :p05) ("P1" . :p1) ("P2" . :p2) ("P3" . :p3))
  "The `WorkspacePriority' level arms, highest first, by their drawn label.")

(defconst zettel-workspace-verbs-priority-clear-label "*clear*"
  "The completion entry that CLEARS a priority.
Clearing is the absence of the field, which no level label can spell.")

(defun zettel-workspace-verbs--read-priority ()
  "Read a `WorkspacePriority' LEVEL keyword, or nil to clear."
  (let* ((labels (append (mapcar #'car zettel-workspace-verbs-priority-levels)
                         (list zettel-workspace-verbs-priority-clear-label)))
         (choice (completing-read "Priority: " labels nil t)))
    (unless (equal choice zettel-workspace-verbs-priority-clear-label)
      (cdr (assoc choice zettel-workspace-verbs-priority-levels)))))

(defun zettel-workspace-hide-workspace (&optional ws)
  "Hide the current workspace (`SPC TAB h').
It moves to the sidebar's BACKLOG and off the tab bar,
so the tab numbers close up over it; its session runs on untouched,
and the frame lands on the first tab the bar still draws.  Clicking its
row in that section, or picking it from `SPC TAB H', shows it again."
  (interactive)
  (zettel-workspace-verb-set-backlogged (zettel-workspace-verbs--target-ws ws "Hide workspace: ") t))

(defun zettel-workspace-verbs--backlog-rows (&optional roster)
  "Return the rows of ROSTER's backlog, in walk order.
ROSTER defaults to `zettel-workspace-roster-view'.  The backlog holds open
workspaces only (a finished one is in the finished list), so every row is one
to switch back to."
  (let ((roster (zettel-workspace-verbs--roster-or-view roster)))
    (zettel-workspace-roster-flatten
     (plist-get (plist-get (plist-get roster :backlog) :backlog-rows) :rows))))

(defun zettel-workspace-show-backlogged-workspace ()
  "Show a backlogged workspace again and switch to it (`SPC TAB H').
Completes over the workspaces the sidebar's BACKLOG
holds, by their roster names: a backlogged workspace the user is not looking
at has no tab here (frontend.v1.RosterRowVisibility), so it is shown by its ref
\(`zettel-workspace-verb-show-ref').  The chosen one comes back onto the tab bar,
and the frame lands on it once the daemon accepts."
  (interactive)
  (let ((choices (mapcar (lambda (row)
                           (cons (zettel-workspace-roster-row-name row) (zettel-workspace-roster-row-ref row)))
                         (zettel-workspace-verbs--backlog-rows))))
    (unless choices
      (zettel-workspace--info '(:zettel-workspace-central "the backlogged-workspace picker spans every workspace")
                        "elisp.verbs.show-backlogged-none")
      (user-error "zettel: no backlogged workspaces"))
    (let* ((choice (completing-read "Show backlogged workspace: " (mapcar #'car choices) nil t))
           (ref (cdr (assoc choice choices))))
      (zettel-workspace--info '(:zettel-workspace-central "the backlogged-workspace picker spans every workspace")
                        "elisp.verbs.show-backlogged-chosen name={name} id={id}" :name choice :id (plist-get ref :id))
      (zettel-workspace-verb-show-ref ref))))

(defun zettel-workspace-set-priority (&optional ws)
  "Set or clear the current workspace's priority."
  (interactive)
  (zettel-workspace-verb-set-priority (zettel-workspace-verbs--target-ws ws "Set priority of: ")
                                (zettel-workspace-verbs--read-priority)))

;;;; ---- Create -----------------------------------------------------------

(defun zettel-workspace-verbs--said (text)
  "Return the `UserSaid' for creation-prompt TEXT, words and images in order.
TEXT is what `zettel-workspace-verbs--read-prompt' answered: its image markers
\=(pasted into the minibuffer) become `ImageBlock's in their places, read
by the composer\='s own reader (`zettel-workspace--input-string-parts')."
  (zettel-workspace--input-said (zettel-workspace--input-string-parts text)))

(defun zettel-workspace-verbs--dynamic-repository (command)
  "Return the `RepositoryRef' a DYNAMIC create targets, refusing without one.
Owner ruling, 2026-09-12: there are four creation modes, and each asks
only its own questions.  The three DYNAMIC modes -- a one-shot, a normal
workspace, and a fork -- ask for a prompt and nothing else: the repository
is the repository the CURRENT workspace sits in, taken off that repo's
MAIN (default) branch, and the daemon mints the name.  So the repository
is READ from the roster's repository space the current workspace's row
sits in, and
never picked.  The exceptions are the creations bound to FIXED
repositories: `SPC TAB n\=' and `SPC TAB o\=' always land in doom\='s own
repository, `SPC TAB N\=' and `SPC TAB O\=' in mousecat\='s, and
`SPC TAB C-n\=' picks one by hand; `SPC TAB M-o\=' derives.

COMMAND names the mode in the refusal, which is raised when the current
buffer has no workspace to derive from -- a dynamic create has nothing to
derive from then, and `SPC TAB C-n\=' is where a repository is named
by hand."
  (let* ((lead (zettel-workspace-verbs--repo-space-of-ws (zettel-workspace-roster-selected-workspace)))
         (repository (and lead (zettel-workspace-verbs--repo-space-ref lead))))
    (unless repository
      (user-error
       "zettel: %s needs a current workspace to take its repository from; use `zettel-workspace-create-workspace-in-repository' to pick one"
       command))
    repository))

(defun zettel-workspace-verbs--read-repository ()
  "Read a repository from the roster's spaces, defaulting to the current one.
The STATIC create is the one mode that asks this; every dynamic mode
derives its repository through `zettel-workspace-verbs--dynamic-repository'."
  (let* ((leads (zettel-workspace-verbs--repo-spaces))
         (default (zettel-workspace-verbs--repo-space-of-ws (zettel-workspace-roster-selected-workspace)))
         (candidates (mapcar (lambda (s)
                               (cons (zettel-workspace-verbs--repo-space-label s)
                                     (zettel-workspace-verbs--repo-space-ref s)))
                             leads)))
    (unless candidates
      (user-error "zettel: the roster lists no repositories"))
    (let ((choice (completing-read
                   "Repository: " (mapcar #'car candidates) nil t nil nil
                   (and default (zettel-workspace-verbs--repo-space-label default)))))
      (cdr (assoc choice candidates)))))

(defconst zettel-workspace-verbs--register-repository-sentences
  '((:not-in-a-repository . "that path is not inside a git repository")
    (:unreadable-path . "that path cannot be read"))
  "The sentence each `RegisterRepositoryError' arm is reported with.
Both arms are EMPTY -- the path the verb sent is the only fact involved --
so the sentence is the whole of what the daemon can be quoted as saying,
and the path is added by the caller that knows it.")

(defun zettel-workspace-verbs--register-repository-on-error (path value)
  "Claim a `RegisterRepositoryError' refusal of PATH from VALUE, else nil.
An arm this command has a sentence for is reported as that sentence; any
other arm answers nil and falls through to the arm-generic reporting, so a
refusal the daemon adds later still reaches the user correctly.

A REFUSAL IS AN ANSWER, NOT A FAULT, so it is recorded at INFO: the daemon
did what it was asked and said no, and the user is told why.  The failure
the user reads is the progress report's own."
  (let* ((arm (zettel-workspace-verbs--refusal-arm value))
         (keyword (plist-get arm :arm))
         (sentence
          (if (eq keyword :inside-temporary-directory)
              ;; THE ARM NAMES ITS OWN DIRECTORY: the main worktree the
              ;; path resolved to, which is what was refused.
              (zettel-workspace-verbs-temporary-directory-sentence (plist-get arm :value))
            (when-let ((said (cdr (assq keyword zettel-workspace-verbs--register-repository-sentences))))
              (format "%s: %s" said path)))))
    (when sentence
      (zettel-workspace--info zettel-workspace--global-log-scope
                        "elisp.verbs.register-repository-refused path={path} arm={arm}"
                        :path (prin1-to-string path) :arm (prin1-to-string keyword))
      (zettel-workspace-workspace-progress-report :register-repository :failed sentence)
      t)))

(defun zettel-workspace-verbs--workspace-display-name (ref)
  "Return the name a `WorkspaceRef\=' REF is reported to the user under.
A `WorkspaceRef\=' carries only an id and a dir, and the id is an opaque
echo token nobody reads aloud, so the name is the directory\='s last
segment -- the SAME derivation the daemon makes when a registration
supplies no name of its own, so the ack names the workspace the roster
will draw."
  (let ((dir (plist-get ref :dir)))
    (if (and (stringp dir) (not (string-empty-p dir)))
        (file-name-nondirectory (directory-file-name dir))
      "")))

(defun zettel-workspace-verbs--register-repository-read-path ()
  "Read the file the repository is registered FROM.
The default is the current buffer\='s own file, because the buffer you are
looking at is almost always in the repository you mean; a buffer visiting
no file falls back to `default-directory\=', which `read-file-name\=' opens
there."
  (let ((default (or (buffer-file-name) default-directory)))
    (read-file-name "Register repository from file: "
                    (file-name-directory default) default)))

(defun zettel-workspace-register-repository ()
  "Register the repository the picked FILE is inside (`SPC j .\=').
A repository used to enter the roster only as a SIDE EFFECT of registering
a workspace in it, so a checkout nobody had worked in yet could not be
named at all -- and the create that picks a repository by hand
\(`zettel-workspace-create-workspace-in-repository\='), could offer only
repositories some workspace had already minted.

THE GESTURE IS PICKING A FILE, not naming a repository root: the daemon
resolves the repository from any path inside it, so the file you happen to
be looking at is a complete answer.  Registering one already known is
success and says so.

THE REPOSITORY\='S MAIN WORKTREE COMES WITH IT, as an open workspace (owner
ruling, 2026-09-14).  The first landing registered the repository ALONE,
and a repository with no workspace is not selectable: `SPC p p\='
(`zettel-workspace-switch-to-project\=') completes over LIVE WORKSPACES, so
registering the repository you were standing in still left you unable to
switch to it.  The daemon registers the main worktree through the same
registration `SPC TAB p\=' runs, so the row is an ordinary workspace row
in every respect.

AND THIS COMMAND SWITCHES TO IT (owner ruling, 2026-09-18).  \"Register
the repository I am standing in\" is a request to be ATTACHED TO its main
worktree, not merely told it now exists in a roster the user must still
find and click into -- a version of this command that only messaged left
the owner where they started, which read as \"nothing happened\" even
though the row was there.

THE SWITCH IS ONTO THE ROSTER\='S OWN TAB, and it leaves the workspace the
command was run FROM exactly as it was.  The arrival is claimed as
`registered\=' so the roster materializes the new workspace the same way
it materializes a created one -- tab and panels -- and the landing is
`zettel-workspace-verbs--land-on-tab\=', which activates that tab by identity.
An earlier attempt landed by DIRECTORY instead and re-pointed the origin
workspace at the registered repository; that function\='s docstring holds
the whole of why.

The ack still names both facts because the two halves are independently
new: the repository may be already known while the workspace is freshly
opened."
  (interactive)
  (zettel-workspace-verbs--register-repository-path
   (zettel-workspace-verbs--register-repository-read-path)))

(defun zettel-workspace-add-existing-repository (dir)
  "Register the existing repository DIR, picked as a directory.
The new-project popup\='s \"Add existing\" button in the sidebar opens this
picker (`zettel-workspace-verbs-add-repository-requested\='), since a page cannot
pick a directory on disk.  DIR is read by `read-directory-name\=', so the
pick completes through the same interface `SPC .\=' finds files with.  It
registers exactly as `zettel-workspace-register-repository\=' does: the main
worktree opens as a workspace and this editor stands on it."
  (interactive (list (read-directory-name "Add existing repository: " nil nil t)))
  (zettel-workspace-verbs--register-repository-path (expand-file-name dir)))

(defun zettel-workspace-verbs-add-repository-requested ()
  "Open the repository picker the daemon asked for (the sidebar\='s button)."
  (zettel-workspace--open-requested-prompt
   '(:zettel-workspace-central "a repository not yet registered has no workspace sink")
   "repository picker" 'add-repository
   #'zettel-workspace-add-existing-repository))

(defun zettel-workspace-verbs--register-repository-path (path)
  "Register the repository PATH is inside, and stand on its main worktree.
The one RegisterRepository send every picker shares
(`zettel-workspace-register-repository=',
`zettel-workspace-add-existing-repository=')."
  (let ((dispatched-at (zettel-workspace-host-editor-switch-count)))
    ;; The gesture leaves a mark the instant it is made, exactly as every
    ;; other way of putting a workspace on the roster now does.
    (zettel-workspace-workspace-progress-report :register-repository :requested path)
    (zettel-workspace-verbs--send
     #'zettel-workspace-rpc-register-repository (zettel-workspace-verbs--conn)
     (list :path path)
     :op "register-repository"
     :on-success
     (lambda (value)
       (let ((dir (plist-get (plist-get value :repository) :dir))
             (workspace (plist-get value :workspace)))
         (zettel-workspace-workspace-progress-report
          :register-repository :completed
          (if (plist-get value :already-known) "already known" "registered")
          dir
          (zettel-workspace-verbs--workspace-display-name workspace)
          (if (plist-get value :workspace-already-known)
              "already known" "opened"))
         ;; The roster is where the workspace is actually born in this
         ;; editor, and it only opens panels for an arrival some verb
         ;; claimed -- so this one claims it before standing on it, exactly
         ;; as `SPC TAB p\=' does.  `already known\=' is an answer about
         ;; MINTING and never a reason to leave the user where they were.
         (zettel-workspace--panels-note-arrival-reason
          (plist-get workspace :id) "registered")
         (zettel-workspace-verbs-select-minted
          workspace dispatched-at #'zettel-workspace-verbs--land-on-tab)))
     :on-error
     (lambda (value) (zettel-workspace-verbs--register-repository-on-error path value)))))

(defun zettel-workspace-verbs--read-prompt (prompt-text &optional history-file images)
  "Read the creation prompt, starting empty.
The composer's draft belongs to the current workspace rather than to the
workspace being created, so it is never read or offered.

With HISTORY-FILE, the prompt's history lives in that file and the text
being typed is saved there on every edit
\(`zettel-workspace-verbs--read-string-persisted').  Without it, the read uses
the ordinary minibuffer history.

Either way `C-r' searches that history backward
\(`zettel-workspace-verbs--prompt-history-map').

With IMAGES, the prompt TAKES PASTED IMAGES: its paste keys paste the
clipboard's image as `[pasted image]' (`zettel-workspace-image-prompt-map'),
and the text answered carries each one as its image marker, which
`zettel-workspace-verbs--said' sends as an `ImageBlock'
\(`zettel-workspace-verbs--read-image-prompt')."
  (if images
      (zettel-workspace-verbs--read-image-prompt prompt-text history-file)
    (minibuffer-with-setup-hook #'zettel-workspace-verbs--install-prompt-history-map
      (zettel-workspace-verbs--read-prompt-string prompt-text history-file))))

(defun zettel-workspace-verbs--read-prompt-string (prompt-text history-file)
  "Read PROMPT-TEXT\='s answer, its history in HISTORY-FILE when given.
The prompt text is drawn in `zettel-workspace--color-merging-purple\=', the one
purple (`zettel-workspace-verbs--purple-prompt\=')."
  (let ((prompt-text (zettel-workspace-verbs--purple-prompt prompt-text)))
    (if history-file
        (zettel-workspace-verbs--read-string-persisted prompt-text nil history-file)
      (read-string prompt-text nil))))

(defun zettel-workspace-verbs--purple-prompt (prompt-text)
  "Return PROMPT-TEXT with its foreground the one purple."
  (propertize prompt-text 'face
              (list :inherit 'minibuffer-prompt
                    :foreground zettel-workspace--color-merging-purple)))

(defconst zettel-workspace-verbs--create-log-scope
  '(:zettel-workspace-central "workspace creation and daemon administration can precede workspace ownership")
  "The central log scope every creation command records under.
A create runs before the workspace it makes exists, so it can own no
workspace log of its own.")

(defun zettel-workspace-verbs--read-image-prompt (prompt-text history-file)
  "Read a creation prompt that takes pasted images.
See `zettel-workspace-verbs--read-prompt'.
The minibuffer keeps the markers' properties
\(`minibuffer-allow-text-properties'), so the answer reads back as words
and images (`zettel-workspace--input-string-parts').  An answer of images
without words is refused, because the daemon names the workspace from
the words and an image rides them; one whose image file is gone (a
recalled draft) is refused naming it.  Both are refused before any
request is built."
  (let* ((text (let ((minibuffer-allow-text-properties t))
                 (minibuffer-with-setup-hook #'zettel-workspace-verbs--install-image-prompt-maps
                   (zettel-workspace-verbs--read-prompt-string prompt-text history-file))))
         (parts (zettel-workspace--input-string-parts text))
         (images (zettel-workspace--input-parts-images parts)))
    (when (and images (string-blank-p (zettel-workspace--input-parts-text parts)))
      (zettel-workspace--info zettel-workspace-verbs--create-log-scope
                        "elisp.verbs.read-prompt-refused cause=images-without-words images={images}"
                        :images (length images))
      (user-error "zettel: a pasted image rides the words of the prompt, and it has none"))
    (zettel-workspace--input-refuse-missing-images zettel-workspace-verbs--create-log-scope parts)
    (zettel-workspace--info zettel-workspace-verbs--create-log-scope
                      "elisp.verbs.read-prompt images={images}" :images (length images))
    (zettel-workspace--image-prompt-text parts)))

(defun zettel-workspace-verbs--install-image-prompt-maps ()
  "Put the history map and `zettel-workspace-image-prompt-map' over the minibuffer
map.
Run from `minibuffer-setup-hook' by `zettel-workspace-verbs--read-image-prompt',
so only an image-taking prompt='s own minibuffer pastes images."
  (zettel-workspace-verbs--install-prompt-history-map)
  (use-local-map (make-composed-keymap zettel-workspace-image-prompt-map (current-local-map))))

(defvar zettel-workspace-verbs--prompt-history-map (make-sparse-keymap)
  "Keys a creation prompt's minibuffer adds over its own local map.
`C-r' searches the prompt's history backward, as a shell's `C-r' does:
the minibuffer's isearch walks past the text being typed into the history
entries (`minibuffer-history-isearch-setup').  Doom's evil bindings put
`evil-paste-from-register' on `C-r' in every minibuffer map, so without
this map the search is unreachable.")

(zettel-workspace-refill-keymap
 zettel-workspace-verbs--prompt-history-map
 (lambda (map) (define-key map (kbd "C-r") #'isearch-backward)))

(defun zettel-workspace-verbs--install-prompt-history-map ()
  "Put `zettel-workspace-verbs--prompt-history-map' over the minibuffer's local
map.
Run from `minibuffer-setup-hook' by `zettel-workspace-verbs--read-prompt', so
only the creation prompt's own minibuffer carries it."
  (use-local-map (make-composed-keymap zettel-workspace-verbs--prompt-history-map
                                       (current-local-map))))

(defun zettel-workspace-verbs--read-required-prompt (prompt-text refusal &optional history-file images)
  "Read a creation prompt with PROMPT-TEXT that must not be blank.
The text is returned as read.  A blank or whitespace-only answer is
refused with REFUSAL, before any request is built.  HISTORY-FILE and
IMAGES are passed to `zettel-workspace-verbs--read-prompt'."
  (let ((text (zettel-workspace-verbs--read-prompt prompt-text history-file images)))
    (when (string-empty-p (string-trim text))
      (user-error "zettel: %s" refusal))
    text))

;;;; ---- Persisted prompt history ------------------------------------------
;;
;; A prompt read with a HISTORY FILE keeps its minibuffer history on disk,
;; and keeps the text being typed there too: every edit rewrites the file
;; with the live text at the head of the history.  A crash mid-typing
;; therefore loses nothing -- the next read of the same prompt offers the
;; text, in full, one `M-p' / up-arrow away.  The text stays a history
;; entry however the read ends: submitted, quit, or never ended at all.
;;
;; The file is the only store.  Each read loads it afresh and every write
;; is atomic (`zettel-workspace--write-sexp-file'), so no Emacs-side copy can go
;; stale and no torn write can leave a file that does not read.

(defvar zettel-workspace-verbs--persisted-history nil
  "The history list of the persisted read in progress.
Let-bound around each read by `zettel-workspace-verbs--read-string-persisted',
from the history file, and handed to `read-string' as its HIST.")

(defun zettel-workspace-verbs--persisted-history-load (file)
  "Return the list of strings saved in history FILE, or nil when it is absent.
FILE is written only by `zettel-workspace-verbs--persisted-history-save', so a
value that is not a list of strings is a broken invariant: it is logged
with the file and the value, and signalled."
  (let ((entries (zettel-workspace--read-sexp-file-if-exists file)))
    (unless (and (listp entries) (cl-every #'stringp entries))
      (zettel-workspace--error zettel-workspace-verbs--create-log-scope
                         "elisp.verbs.persisted-history-invalid file={file} value={value}"
                         :file file :value (prin1-to-string entries))
      (error "zettel: prompt history %s holds %S, not a list of strings"
             file entries))
    entries))

(defun zettel-workspace-verbs--persisted-history-entries (text base)
  "Return history BASE with TEXT at its head.
A blank TEXT adds nothing and BASE is returned as is.  An earlier entry
equal to TEXT is dropped, so a resubmitted prompt appears once, and the
list is cut to `history-length' when that is a number."
  (if (or (null text) (string-empty-p (string-trim text)))
      base
    (let ((entries (cons text (remove text base))))
      (if (integerp history-length)
          (seq-take entries history-length)
        entries))))

(defun zettel-workspace-verbs--persisted-history-save (file text base)
  "Write history BASE with TEXT at its head to FILE.
A failed write is logged by `zettel-workspace--write-sexp-file' and
re-signalled."
  (zettel-workspace--write-sexp-file
   file (zettel-workspace-verbs--persisted-history-entries text base)))

(defun zettel-workspace-verbs--read-string-persisted (prompt-text initial file)
  "Read a string with PROMPT-TEXT and INITIAL input, its history kept in FILE.
FILE's history is what `M-p' and the up arrow walk.  Every edit of the
minibuffer saves FILE with the live text at its head, and the read saves
it once more as it ends, so the text is never lost to a crash.

Text that is blank, or already one of FILE\='s entries, is not a new
draft, so it leaves the saved draft in place rather than displacing it.
That is what `M-p' shows while the user browses: it empties the
minibuffer, then inserts an entry.  A failed
save aborts the read loudly rather than letting the user type on
believing the text is kept."
  (let* ((base (zettel-workspace-verbs--persisted-history-load file))
         (zettel-workspace-verbs--persisted-history base)
         (text initial))
    (unwind-protect
        (setq text
              (minibuffer-with-setup-hook
                  (lambda ()
                    (add-hook 'after-change-functions
                              (lambda (&rest _)
                                (let ((live (zettel-workspace-verbs--prompt-history-text
                                             (minibuffer-contents))))
                                  (unless (or (string-empty-p (string-trim live))
                                              (member live base))
                                    (setq text live)
                                    (zettel-workspace-verbs--persisted-history-save file text base))))
                              nil t))
                (read-string prompt-text initial 'zettel-workspace-verbs--persisted-history)))
      (zettel-workspace-verbs--persisted-history-save
       file (and text (zettel-workspace-verbs--prompt-history-text text)) base))))

(defun zettel-workspace-verbs--prompt-history-text (text)
  "Return TEXT as a prompt\='s persisted history keeps it.
Its words, and each pasted image as its prompt marker
\(`zettel-workspace--image-prompt-text'), with no other property of the
minibuffer\='s: so a recalled draft carries its images, and the file
holds nothing that will not read back."
  (zettel-workspace--image-prompt-text (zettel-workspace--input-string-parts text)))

(defun zettel-workspace-verbs--create-invoked (command)
  "Record that the creation COMMAND was invoked, before it asks anything.
A create used to log nothing until its questions were answered, so a
prompt that was abandoned, hidden or never shown left no trace at all and
was indistinguishable from the command never running."
  (zettel-workspace--info zettel-workspace-verbs--create-log-scope
                    "elisp.verbs.create-invoked command={command}" :command command))

(defun zettel-workspace-verbs--read-for (command read reader)
  "Answer COMMAND's READ question by calling READER, recording a failed read.
READ names the question (`repository\=', `name\=', `prompt\=').  A quit
out of the minibuffer, or a `user-error\' refusing the read, is recorded
with the signal and its message and then RE-SIGNALLED unchanged: the log
says where the create stopped, and the caller still sees it stop."
  (condition-case err
      (funcall reader)
    ((quit user-error)
     (zettel-workspace--info zettel-workspace-verbs--create-log-scope
                       "elisp.verbs.create-read-abandoned command={command} read={read} signal={signal} detail={detail}"
                       :command command :read read :signal (car err) :detail (prin1-to-string (error-message-string err)))
     (signal (car err) (cdr err)))))

(defconst zettel-workspace-verbs--oneshot-default-model "sonnet"
  "The model a model-picking one-shot answers on a blank.
Those one-shots are `SPC TAB C-o\=' and `SPC TAB C-O\='.")

(defvar zettel-workspace-verbs--model-default nil
  "When non-nil, the model `zettel-workspace-verbs--read-model=' answers on a
blank.
Bound by the model-picking one-shots; nil leaves a blank to the daemon.")

(defconst zettel-workspace-verbs--name-question "Workspace name (%s) (slug, no prompt): "
  "The format of the question a named fork reads its REQUIRED name with.
Its argument is the repository the workspace lands in.  It says what it
wants because a prompt typed here is no name: the daemon refuses it, and
the question is the one place to say so before the user types.")

(defvar-local zettel-workspace-verbs--name-blank-refusal nil
  "The sentence the name minibuffer refuses a blank name with.")

(defvar zettel-workspace-verbs--name-exit-map (make-sparse-keymap)
  "Keymap the name minibuffer layers over its own: leaving it is a check.")

(zettel-workspace-refill-keymap
 zettel-workspace-verbs--name-exit-map
 (lambda (map)
   (define-key map [remap exit-minibuffer] #'zettel-workspace-verbs-name-minibuffer-exit)))

(defun zettel-workspace-verbs--ask-sync (rpc request event subject failed-ask failed-answer)
  "Ask the daemon REQUEST through RPC, a `-sync\=' verb, and answer its success.
THE ONE SHAPE OF A SYNCHRONOUS QUESTION a creation asks before it sends
anything: the answer is the success arm\='s value, and every other
outcome is recorded at ERROR and SIGNALLED, so a question nobody
answered is never passed on as an answer.

EVENT names the failure record, and SUBJECT is (KEY . VALUE), the fact
the question is about, rendered into it as KEY=VALUE.  A failed ask --
the transport or an undecodable answer -- signals FAILED-ASK followed by
the cause; the daemon\='s error arm signals FAILED-ANSWER."
  (let ((response
         (condition-case err
             (funcall rpc (zettel-workspace-verbs--conn) request)
           ((zettel-workspace-connect-error zettel-workspace-wire-error)
            (zettel-workspace--error zettel-workspace-verbs--create-log-scope
                               "{event} {subject}={subject_2} cause={cause} detail={detail}"
                               :event event :subject (car subject) :subject_2 (prin1-to-string (cdr subject)) :cause (car err) :detail (prin1-to-string (cdr err)))
            (error "zettel: %s: %s" failed-ask (error-message-string err))))))
    (pcase response
      (`(:arm :success :value ,success) success)
      (_
       (zettel-workspace--error zettel-workspace-verbs--create-log-scope
                          "{event} {subject}={subject_2} cause=error-arm response={response}"
                          :event event :subject (car subject) :subject_2 (prin1-to-string (cdr subject)) :response (prin1-to-string response))
       (error "zettel: %s" failed-answer)))))

(defun zettel-workspace-verbs--name-refusal (name)
  "Answer the sentence refusing NAME as a workspace name, or nil if it is one.
THE NAMING RULE LIVES IN THE DAEMON ALONE, so this asks it
\(ValidateWorkspaceName) rather than holding a copy that could drift.  A
refusal is worded as the create\='s own `invalid_name\=' refusal is
\(`zettel-workspace-verbs--create-invalid-name-sentence\=').

An ask that fails -- the transport, an undecodable answer, or the
daemon\='s error arm -- is recorded at ERROR and SIGNALLED
\(`zettel-workspace-verbs--ask-sync\='): a name nobody checked is never passed
on as a legal one."
  (pcase (plist-get (zettel-workspace-verbs--ask-sync
                     #'zettel-workspace-rpc-validate-workspace-name-sync (list :name name)
                     "elisp.verbs.name-validation-failed" (cons "name" name)
                     "could not check the name with the daemon"
                     (format "the daemon could not check the name %S" name))
                    :verdict)
    (`(:arm :legal . ,_)
     (zettel-workspace--log zettel-workspace-verbs--create-log-scope
                      "elisp.verbs.name-validated name={name} verdict=legal" :name (prin1-to-string name))
     nil)
    (`(:arm :invalid :value ,invalid)
     (zettel-workspace--info zettel-workspace-verbs--create-log-scope
                       "elisp.verbs.name-validated name={name} verdict=invalid component={component} rule={rule}"
                       :name (prin1-to-string name) :component (prin1-to-string (plist-get invalid :component)) :rule (plist-get invalid :rule))
     (zettel-workspace-verbs--create-invalid-name-sentence invalid))))

(defun zettel-workspace-verbs-name-minibuffer-exit ()
  "Leave the name minibuffer only with a name the daemon accepts.
A blank name, or one breaking the naming rule, keeps the minibuffer OPEN
with the reason, the user\='s text intact and editable: refusing it after
the minibuffer closed lost whatever was typed."
  (interactive)
  (let* ((name (string-trim (minibuffer-contents-no-properties)))
         (refusal (if (string-empty-p name)
                      zettel-workspace-verbs--name-blank-refusal
                    (zettel-workspace-verbs--name-refusal name))))
    (if refusal
        (minibuffer-message "zettel: %s" refusal)
      (exit-minibuffer))))

(defun zettel-workspace-verbs--read-name (repository refusal)
  "Read a REQUIRED name for a workspace in REPOSITORY.
A blank one is refused with REFUSAL.
The daemon judges the name before the minibuffer closes
\(`zettel-workspace-verbs-name-minibuffer-exit\=')."
  (let ((name (string-trim
               (minibuffer-with-setup-hook
                   (lambda ()
                     (setq-local zettel-workspace-verbs--name-blank-refusal refusal)
                     (use-local-map (make-composed-keymap zettel-workspace-verbs--name-exit-map
                                                          (current-local-map))))
                 (read-string (format zettel-workspace-verbs--name-question
                                      (zettel-workspace-verbs--repository-name repository)))))))
    (when (string-empty-p name)
      (user-error "zettel: %s" refusal))
    name))

(defun zettel-workspace-verbs--learn-chat-preamble ()
  "Return the preliminary prompt a creation from a learn chat opens with, or nil.
When the current workspace is a learn chat thread, the user creating a
workspace or one-shot almost certainly saw something about learn chats
they want changed, so the request is prefixed with a note saying its
context is learn chats and naming the selected chat.  Nil from any
other workspace."
  (let* ((ws (zettel-workspace-roster-selected-workspace))
         (row (and ws
                   (cl-find ws (zettel-workspace-roster-threads)
                            :key #'zettel-workspace-roster-thread-workspace-name
                            :test #'equal))))
    (when row
      (format "Context: this request is about learn chats, made from the learn chat named %S. What follows is a change the user wants to learn chats.\n\n"
              (plist-get row :name)))))

(defun zettel-workspace-verbs--with-learn-chat-preamble (prompt)
  "Return PROMPT opened with the learn chat preamble when one applies.
A blank PROMPT stays as it is, so a blank initial prompt still sends none."
  (let ((preamble (zettel-workspace-verbs--learn-chat-preamble)))
    (if (or (null preamble) (string-empty-p (string-trim prompt)))
        prompt
      (concat preamble prompt))))

(defun zettel-workspace-verbs--create-standard (command repository-fn pick-model)
  "Create a standard TOP-LEVEL workspace for COMMAND from a prompt.
The repository is what REPOSITORY-FN answers, the model is asked for next
only when PICK-MODEL, and the initial prompt is read last (the
repository named in its question), so the prompt is
written knowing where and by which model it runs.  A blank prompt sends
none.

It is cut from the repository\='s primary branch and merges into it; a
workspace that merges into another one is a CHILD FORK
\(`zettel-workspace-verbs--create-fork\=').

THE NEW WORKSPACE IS NOT SELECTED: no creation moves the user
\(`zettel-workspace-verb-create\=').

COMMAND is the interactive command running this body; its invocation is
recorded before any question is asked, and a question it abandons is
recorded before the abandonment propagates."
  (zettel-workspace-verbs--create-invoked command)
  (let* ((repository (zettel-workspace-verbs--read-for command 'repository repository-fn))
         (model (and pick-model
                     (zettel-workspace-verbs--read-for
                      command 'model (lambda () (zettel-workspace-verbs--read-model repository)))))
         (prompt (zettel-workspace-verbs--read-for
                  command 'prompt
                  (lambda () (zettel-workspace-verbs--read-prompt
                                  (format "Initial prompt (%s): "
                                          (zettel-workspace-verbs--repository-name repository))
                                  nil t)))))
    (zettel-workspace--info zettel-workspace-verbs--create-log-scope
                      "elisp.verbs.create-standard command={command} model={model}" :command command :model (prin1-to-string model))
    (zettel-workspace-verb-create
     repository :standard
     :initial-prompt (unless (string-empty-p (string-trim prompt))
                       (zettel-workspace-verbs--with-learn-chat-preamble prompt))
     :model model)))

(defun zettel-workspace-create-workspace ()
  "Create a workspace in the doom repository from a prompt (`SPC TAB n\=').
The repository is ALWAYS doom\='s own
\(`zettel-workspace-verbs--zettel-repository\='), whichever workspace
\(or none) this runs from, off its main branch; the daemon mints the
name.  The only question is the prompt, which defaults to
the composer\='s text.  `SPC TAB N\=' is the mousecat counterpart
and `SPC TAB C-n\=' picks the repository and the model.

It never makes a child: the child fork (`zettel-workspace-fork-workspace\=') is
the one way to make a workspace that merges into another.

THE NEW WORKSPACE IS NOT SELECTED: its tab arrives and the user stays put."
  (interactive)
  (zettel-workspace-verbs--create-standard
   'zettel-workspace-create-workspace #'zettel-workspace-verbs--zettel-repository nil))

(defun zettel-workspace-create-workspace-mousecat ()
  "Create a workspace in mousecat from a prompt (`SPC TAB N\=').
Exactly `zettel-workspace-create-workspace\=', except the repository is always
the mousecat checkout (`zettel-workspace-verbs--mousecat-repository\=')."
  (interactive)
  (zettel-workspace-verbs--create-standard
   'zettel-workspace-create-workspace-mousecat
   #'zettel-workspace-verbs--mousecat-repository nil))

(defun zettel-workspace-create-workspace-in-repository ()
  "Create a workspace in a picked repository with a prompt and model.
Bound to `SPC TAB C-n='.
The one creation that asks for the repository
(`zettel-workspace-verbs--read-repository=', defaulting to the current
workspace='s), then the model (`zettel-workspace-verbs--read-model=', blank
for the daemon='s default), then the initial prompt.

THE NEW WORKSPACE IS NOT SELECTED, exactly as
`zettel-workspace-create-workspace='s
is not."
  (interactive)
  (zettel-workspace-verbs--create-standard
   'zettel-workspace-create-workspace-in-repository #'zettel-workspace-verbs--read-repository t))

(defun zettel-workspace-fork-workspace ()
  "Create a CHILD workspace forking the current one's conversation (`SPC TAB c').
The child is cut from the current workspace's tip and merges back into
it, so the roster nests it there; `zettel-workspace-fork-workspace-into-primary'
is the fork that merges into the primary branch instead.

It is a DYNAMIC mode (owner ruling, 2026-09-12), so it asks for the
prompt alone: the repository is the current workspace's, and the daemon
mints the name.

THE FORK IS NOT SELECTED, exactly as a plain create is not: no creation
moves the user (`zettel-workspace-verb-create\=').

`zettel-workspace-fork-workspace-static\=' is the NAMED variant."
  (interactive)
  (zettel-workspace-verbs--create-fork 'zettel-workspace-fork-workspace 'dynamic))

(defun zettel-workspace-fork-workspace-static ()
  "Fork the current workspace into a NAMED child (`SPC TAB C\='), no prompt.
Exactly `zettel-workspace-fork-workspace\=' -- the repository is the current
workspace\='s, the parent is the current workspace, the conversation is
forked, the fork is NOT selected -- except it asks for a REQUIRED name instead
of a prompt and sends NO initial prompt, so the fork comes up idle on the
forked conversation.  It never asks for a repository: a fork\='s repository is
its parent\='s by construction."
  (interactive)
  (zettel-workspace-verbs--create-fork 'zettel-workspace-fork-workspace-static 'static))

(defun zettel-workspace-verbs--create-fork (command mode &optional into-primary)
  "Fork the current workspace\='s conversation into a new workspace, in MODE.
MODE is `dynamic\=' -- a prompt, and the daemon mints the name -- or
`static\=', a REQUIRED name and no prompt at all.

Without INTO-PRIMARY the fork is a CHILD: the current workspace is its
parent, it is cut from the parent\='s tip and merges back into it.  With
INTO-PRIMARY it is a TOP-LEVEL workspace cut from the primary branch that
merges into it, carrying only the conversation (`context_origin.fork\='); the
daemon opens its first message with a note naming the workspace the
conversation came from.

Everything else is the fork\='s: the repository is the current
workspace\='s, and the fork is selected.  All four fork commands share this
body so their spellings cannot drift apart.

COMMAND is the interactive command running this body; its invocation is
recorded before any question is asked, and a question it abandons is
recorded before the abandonment propagates."
  (zettel-workspace-verbs--create-invoked command)
  (let* ((static (eq mode 'static))
         (repository (zettel-workspace-verbs--read-for
                      command 'repository
                      (lambda ()
                        (zettel-workspace-verbs--dynamic-repository
                         (if static "a named fork" "a fork")))))
         (name (when static
                 (zettel-workspace-verbs--read-for
                  command 'name
                  (lambda () (zettel-workspace-verbs--read-name repository "a named fork IS its name")))))
         (prompt (unless static
                   (zettel-workspace-verbs--read-for
                    command 'prompt
                    (lambda () (zettel-workspace-verbs--read-prompt
                                    (format "Initial prompt (%s): "
                                            (zettel-workspace-verbs--repository-name repository))
                                    nil t)))))
         (source (zettel-workspace-verbs--ref (zettel-workspace-verbs--target-ws nil "Fork workspace: "))))
    (zettel-workspace--info zettel-workspace-verbs--create-log-scope "elisp.verbs.create-fork mode={mode} into-primary={into_primary}"
                      :mode mode :into_primary (and into-primary t))
    (apply #'zettel-workspace-verb-create
           repository :standard
           (append
            (if into-primary
                (list :fork-of source)
              (list :owner source :fork-of source))
            (if static
                (list :name name)
              (list :initial-prompt
                    (unless (string-empty-p (string-trim prompt)) prompt)))))))

(defun zettel-workspace-fork-workspace-into-primary ()
  "Fork the current conversation into a TOP-LEVEL workspace (`SPC TAB f\=').
The worktree is cut from the primary branch and merges into it; only the
conversation is copied.  Asks for the prompt alone, and the daemon mints
the name.  `zettel-workspace-fork-workspace-into-primary-static\=' is the NAMED
variant, and `zettel-workspace-fork-workspace\=' the CHILD fork.

THE FORK IS NOT SELECTED."
  (interactive)
  (zettel-workspace-verbs--create-fork 'zettel-workspace-fork-workspace-into-primary 'dynamic t))

(defun zettel-workspace-fork-workspace-into-primary-static ()
  "Fork the current conversation into a NAMED top-level workspace (`SPC TAB F\=').
Exactly `zettel-workspace-fork-workspace-into-primary\=', except it asks for a
name and sends no prompt, so the workspace starts idle.

THE FORK IS NOT SELECTED."
  (interactive)
  (zettel-workspace-verbs--create-fork 'zettel-workspace-fork-workspace-into-primary-static 'static t))

;;;; ---- One-shots --------------------------------------------------------
;;
;; ONE-SHOTS RIDE THE WIRE.  Emacs supplies the prompt, the model and the
;; parentage; the DAEMON owns naming, the worktree and prompt decoration.
;; Everything the old doom / explanation-engine one-shot commands did by
;; hand is now one CreateWorkspace request whose form arm says one_shot.
;;
;; THERE IS ONE ONE-SHOT COMMAND PER REPOSITORY, because there is no finish
;; to choose between (owner ruling, 2026-09-12): the repository states in
;; one file what is to be done on completion, and the agent carries it out.
;; The repository is FIXED, not the current workspace's (owner ruling,
;; 2026-10-19): `SPC TAB o' lands in zettel's own repository and
;; `SPC TAB O' in explanation-engine's.  Only `SPC TAB M-o', a one-shot
;; ABOUT the current workspace, takes the current workspace's repository.

(defconst zettel-workspace-verbs--oneshot-history-basename "oneshot-commission-history.el"
  "The file, under the global state directory, holding one-shot commissions.")

(defun zettel-workspace-verbs--oneshot-history-file ()
  "Return the file the one-shot commission prompt keeps its history in.
It is process-wide, under `zettel-workspace--global-state-dir', because a
one-shot is commissioned from any workspace or none."
  (zettel-workspace--global-state-file zettel-workspace-verbs--oneshot-history-basename))

(defun zettel-workspace-verbs--creation-models (repository)
  "Answer what the daemon knows of the models a create in REPOSITORY may name.
The answer is ListCreationModels\=' success: (:config-dir D :catalog C),
where D is the login the new workspace would spend as and C is
\(:arm :known :value (:options OPTIONS)) or (:arm :unknown).

THE LIST IS THE DAEMON\='S, read from the login\='s stored catalog by the
very verb CreateWorkspace refuses an unknown model with, so the picker
never offers a model the create refuses.

An ask that fails -- the transport, an undecodable answer, or the
daemon\='s error arm -- is recorded at ERROR and SIGNALLED
\(`zettel-workspace-verbs--ask-sync\='): a picker with no list to offer is
never opened on a guessed one."
  (let ((success (zettel-workspace-verbs--ask-sync
                  #'zettel-workspace-rpc-list-creation-models-sync (list :repository repository)
                  "elisp.verbs.creation-models-failed" (cons "repository" repository)
                  "could not ask the daemon which models it may create with"
                  (format "the daemon could not say which models %s may create with"
                          (zettel-workspace-verbs--repository-name repository)))))
    (zettel-workspace--log zettel-workspace-verbs--create-log-scope
                     "elisp.verbs.creation-models repository={repository} config-dir={config_dir} catalog={catalog}"
                     :repository (prin1-to-string repository) :config_dir (plist-get success :config-dir)
                     :catalog (plist-get (plist-get success :catalog) :arm))
    success))

(defun zettel-workspace-verbs--model-names (options)
  "Answer the model names of OPTIONS, decoded `conversation.v1.ModelOption\='s.
A name is what a create names, so every list of offered models is read
through here."
  (mapcar (lambda (option) (plist-get option :name)) options))

(defun zettel-workspace-verbs--model-completion-table (options)
  "Return a completion table over the model names of OPTIONS.
OPTIONS are decoded `conversation.v1.ModelOption\=' plists; each
candidate is annotated with its display name and description, so the
picker says what each model id is."
  (let ((names (zettel-workspace-verbs--model-names options)))
    (lambda (string predicate action)
      (if (eq action 'metadata)
          `(metadata
            (category . zettel-workspace-model)
            (annotation-function
             . ,(lambda (name)
                  (when-let* ((option (cl-find name options
                                               :key (lambda (o) (plist-get o :name))
                                               :test #'equal)))
                    (concat "  " (plist-get option :display-name)
                            (let ((description (plist-get option :description)))
                              (if (string-empty-p description) ""
                                (concat " -- " description))))))))
        (complete-with-action action names string predicate)))))

(defun zettel-workspace-verbs--read-model (repository)
  "Read a model for a create in REPOSITORY, or nil for the daemon\='s default.
ONLY A MODEL THE CREATING LOGIN KNOWS IS OFFERED OR ACCEPTED: the
candidates are the catalog the daemon serves for the login the new
workspace would spend as (`zettel-workspace-verbs--creation-models\='), and the
picker requires a match, so text naming any other model is refused in
the minibuffer.  A blank answer is still accepted and asks the daemon
to choose.

The prompt opens BLANK, so a bare RET asks the daemon
to choose and every model is picked on purpose.

When `zettel-workspace-verbs--model-default\=' names a model the catalog offers,
a blank answer returns that model instead and the prompt says so.

A login no session has served a catalog for has no models to offer: the
picker still opens, says so in its question, and accepts only a blank
answer, the daemon\='s default, which every login can run.  Every model
question opens with \"Model\", whatever the catalog holds."
  (let* ((answer (zettel-workspace-verbs--creation-models repository))
         (config-dir (abbreviate-file-name (plist-get answer :config-dir)))
         (catalog (plist-get answer :catalog))
         (known (eq (plist-get catalog :arm) :known))
         (options (and known (plist-get (plist-get catalog :value) :options))))
    (unless known
      (zettel-workspace--info zettel-workspace-verbs--create-log-scope
                        "elisp.verbs.read-model-offers-nothing config-dir={config_dir} cause=catalog-unknown"
                        :config_dir config-dir))
    (let* ((default (and zettel-workspace-verbs--model-default
                         (member zettel-workspace-verbs--model-default
                                 (zettel-workspace-verbs--model-names options))
                         zettel-workspace-verbs--model-default))
           (blank (or default "daemon default"))
           (value (string-trim
                   (completing-read
                    (if known
                        (format "Model for %s (blank = %s): " config-dir blank)
                      (format "Model for %s (none known yet; blank = %s): " config-dir blank))
                    (zettel-workspace-verbs--model-completion-table options)
                    nil t))))
      (if (string-empty-p value) default value))))

(defun zettel-workspace-create-oneshot (&optional pick-model)
  "Create a ONE-SHOT workspace for a commission read from the minibuffer.
A one-shot asks for its commission and nothing else: the repository is
ALWAYS zettel\='s own (`zettel-workspace-verbs--zettel-repository\='),
whichever workspace (or none) this runs from, off its main branch, and the
daemon mints the name.  `SPC TAB O\=' is the mousecat
counterpart.  The commission prompt starts EMPTY.

There is no finish to choose.  The repository states, in one plain-English
file of its own policy directory, what is to be done when the work is
done; the daemon appends that to the commission and the agent carries it
out itself.

A prefix argument PICK-MODEL asks for the model."
  (interactive "P")
  (zettel-workspace-verbs--create-oneshot
   'zettel-workspace-create-oneshot pick-model nil #'zettel-workspace-verbs--zettel-repository))

(defun zettel-workspace-create-oneshot-with-model ()
  "Create a ONE-SHOT in zettel\='s own repository, asking for the model.
Bound to `SPC TAB C-o\='.  Exactly `zettel-workspace-create-oneshot\=' under a
prefix argument: the model is asked for too."
  (interactive)
  (zettel-workspace-create-oneshot t))

(defun zettel-workspace-create-oneshot-for-current-workspace (&optional pick-model)
  "Create a ONE-SHOT that fixes something wrong with the CURRENT workspace.
Bound to `SPC TAB M-o\='.  Exactly `zettel-workspace-create-oneshot\=', except
the commission is ABOUT the workspace this runs from: the request names it
as the one-shot\='s context (`CreateWorkspaceOneShot.context\='), and the
daemon opens the commission with a note saying the issue it cites -- a bug
in \"the feed\", say -- is that workspace\='s, by name, worktree and
branch.  When that workspace\='s feed has a bubble selected, the daemon
quotes it after the note, kind, row and text: the daemon holds the
selection, so nothing more is sent.  The one-shot is still top-level,
cut from and merging into the primary branch; nothing of the current
workspace\='s conversation or worktree is carried over.  Unlike
`SPC TAB o\=', its repository is the current workspace\='s
\(`zettel-workspace-verbs--oneshot-repository\=').

A prefix argument PICK-MODEL asks for the model."
  (interactive "P")
  (zettel-workspace-verbs--create-oneshot
   'zettel-workspace-create-oneshot-for-current-workspace pick-model t
   #'zettel-workspace-verbs--oneshot-repository))

(defun zettel-workspace-verbs--oneshot-repository ()
  "Return the current workspace\='s repository, the one `SPC TAB M-o\=' is cut in."
  (zettel-workspace-verbs--dynamic-repository "a one-shot"))

;; THE MOUSECAT ONE-SHOT (`SPC TAB O') is the one-shot whose repository is
;; mousecat's: it is commissioned from any workspace, doom's included, and
;; always lands in the mousecat checkout.  What it does on completion is
;; that repository's own policy.  Emacs chooses no finish.

(defconst zettel-workspace-verbs--mousecat-directory "~/workspace/MouseCat"
  "The mousecat checkout\='s main directory.")

(defconst zettel-workspace-verbs--explanation-engine-basename "explanation-engine"
  "The explanation-engine checkout\='s directory name under `MULTI_REPO_ROOT\='.
The Setup section of `docs/USER-GUIDE.md\=' documents `MULTI_REPO_ROOT\=' as
the directory holding this checkout.")

(defvar zettel-workspace-daemon-multi-repo-root)
(defvar zettel-workspace-chesscom-features)

(declare-function zettel-workspace-rpc-report-unconfigured-feature "rpc")

(defun zettel-workspace-verbs--report-unconfigured (arm key refused)
  "Tell the daemon the current workspace met the unconfigured feature ARM.
ARM is the `UnconfiguredFeature\=' arm (`:multi-repo-root\='), KEY its
name in the log (`multi_repo_root\='), and REFUSED what was refused for
want of it.  The daemon\='s Configuration Monitor tells that workspace
once: a red-bordered notice in its feed that its agent reads too.  With
no current workspace there is nothing to tell, and the refusal alone says
so."
  (let ((ws (zettel-workspace-roster-selected-workspace)))
    (if (null ws)
        (zettel-workspace--info zettel-workspace-verbs--create-log-scope
                          "elisp.verbs.report-unconfigured-feature-skipped feature={feature} cause=no-current-workspace"
                          :feature key)
      (zettel-workspace-verbs--send
       #'zettel-workspace-rpc-report-unconfigured-feature (zettel-workspace-verbs--conn)
       (list :workspace (zettel-workspace-verbs--ref ws)
             :feature (list :arm arm :value (list :refused refused)))
       :ws ws
       :op "report-unconfigured-feature"
       :on-success #'ignore))))

(defun zettel-workspace-verbs--report-multi-repo-root-unset (refused)
  "Tell the daemon the current workspace met `MULTI_REPO_ROOT\=' unset.
REFUSED says what was refused for want of it
\(`zettel-workspace-verbs--report-unconfigured\=')."
  (zettel-workspace-verbs--report-unconfigured :multi-repo-root "multi_repo_root" refused))

(defun zettel-workspace-verbs--explanation-engine-repository ()
  "Return the `RepositoryRef=' of the explanation-engine checkout.
The checkout is `zettel-workspace-verbs--explanation-engine-basename=' under
`zettel-workspace-daemon-multi-repo-root=' (`MULTI_REPO_ROOT='), matched against
the roster='s repository spaces by canonical directory.

Refuses while the Chess.com features are off
(`zettel-workspace-chesscom-features='),
when `MULTI_REPO_ROOT=' is unset, and when the checkout is not on the
roster -- registering it (`SPC TAB p=') is the user='s act.  Each refusal
that is missing configuration is told to the current workspace too."
  (unless zettel-workspace-chesscom-features
    (zettel-workspace--warn zettel-workspace-verbs--create-log-scope
                      "elisp.verbs.explanation-engine-repository-unresolved cause=chesscom-features-off")
    (zettel-workspace-verbs--report-unconfigured
     :chesscom-features "chesscom_features"
     "creating a workspace or a one-shot in the explanation-engine checkout (SPC TAB C-S-o)")
    (user-error "zettel: the Chess.com features are off, so there is no explanation-engine checkout to work in; set ZETTEL_CHESSCOM=on (see the Setup section of docs/USER-GUIDE.md)"))
  (let ((root zettel-workspace-daemon-multi-repo-root))
    (unless root
      (zettel-workspace--error zettel-workspace-verbs--create-log-scope
                         "elisp.verbs.explanation-engine-repository-unresolved cause=multi-repo-root-unset")
      (zettel-workspace-verbs--report-multi-repo-root-unset
       "creating a workspace or a one-shot in the explanation-engine checkout (SPC TAB C-S-o)")
      (user-error "zettel: MULTI_REPO_ROOT is unset, so the explanation-engine checkout has no known directory; see the Setup section of docs/USER-GUIDE.md"))
    (let ((main (zettel-workspace--path-canonical
                 (expand-file-name zettel-workspace-verbs--explanation-engine-basename root))))
      (or (zettel-workspace-verbs--roster-repository-at main)
          (progn
            (zettel-workspace--warn zettel-workspace-verbs--create-log-scope
                              "elisp.verbs.explanation-engine-repository-unregistered root={root} main={main}"
                              :root root :main main)
            (user-error "zettel: the explanation-engine repository %s is not on the roster; register it with SPC TAB p"
                        main))))))

(defun zettel-workspace-verbs--mousecat-repository ()
  "Return the `RepositoryRef\=' of the mousecat checkout.
The checkout is `zettel-workspace-verbs--mousecat-directory\=', matched against
the roster\='s repository spaces by canonical directory.

Refuses when the checkout is not on the roster -- registering it
\(`SPC TAB p\=') is the user\='s act."
  (let ((main (zettel-workspace--path-canonical
               (expand-file-name zettel-workspace-verbs--mousecat-directory))))
    (or (zettel-workspace-verbs--roster-repository-at main)
        (progn
          (zettel-workspace--warn zettel-workspace-verbs--create-log-scope
                            "elisp.verbs.mousecat-repository-unregistered main={main}"
                            :main main)
          (user-error "zettel: the mousecat repository %s is not on the roster; register it with SPC TAB p"
                      main)))))

(defun zettel-workspace-create-mousecat-oneshot (&optional pick-model)
  "Create a ONE-SHOT in the mousecat repository (`SPC TAB O\=').
Exactly `zettel-workspace-create-oneshot\=', except the repository is always
the mousecat checkout (`zettel-workspace-verbs--mousecat-repository\='),
whichever workspace (or none) this runs from.  The repository\='s own
policy finishes it.

A prefix argument PICK-MODEL asks for the model."
  (interactive "P")
  (zettel-workspace-verbs--create-oneshot
   'zettel-workspace-create-mousecat-oneshot pick-model nil
   #'zettel-workspace-verbs--mousecat-repository))

(defun zettel-workspace-create-explanation-engine-oneshot (&optional pick-model)
  "Create a ONE-SHOT in the explanation-engine repository.
Exactly `zettel-workspace-create-oneshot\=', except the repository is always
the explanation-engine checkout
\(`zettel-workspace-verbs--explanation-engine-repository\='), whichever workspace
\(or none) this runs from.  The repository\='s own policy finishes it.

A prefix argument PICK-MODEL asks for the model."
  (interactive "P")
  (zettel-workspace-verbs--create-oneshot
   'zettel-workspace-create-explanation-engine-oneshot pick-model nil
   #'zettel-workspace-verbs--explanation-engine-repository))

(defun zettel-workspace-create-explanation-engine-oneshot-with-model ()
  "Create a ONE-SHOT in explanation-engine, asking for the model.
Bound to `SPC TAB C-S-o\='.  Exactly
`zettel-workspace-create-explanation-engine-oneshot\=' under a prefix argument:
the model is asked for too."
  (interactive)
  (zettel-workspace-create-explanation-engine-oneshot t))

(defun zettel-workspace-verbs--create-oneshot (command pick-model about-current repository-fn)
  "Create a one-shot for COMMAND, asking for the model when PICK-MODEL.
The one composition every one-shot command shares: the repository is what
REPOSITORY-FN answers, the commission is read into the one-shot
history, and the model is asked for only under a prefix argument, BEFORE
the commission so the commission is written knowing which model reads it.

ABOUT-CURRENT names the current workspace as the one-shot\='s context, the
workspace the commission is about; its prompt names that workspace so the
user knows which one the commission will be read against.  Every prompt
names the repository the one-shot lands in
\(`zettel-workspace-verbs--repository-name\='), so a one-shot fixed to another
repository says so before the commission is typed."
  (zettel-workspace-verbs--create-invoked command)
  (let* ((repository (zettel-workspace-verbs--read-for
                      command 'repository
                      repository-fn))
         (repository-name (zettel-workspace-verbs--repository-name repository))
         (about (and about-current (zettel-workspace-verbs--target-ws nil "One-shot about workspace: ")))
         (model (and pick-model
                     (zettel-workspace-verbs--read-for
                      command 'model
                      (lambda ()
                        (let ((zettel-workspace-verbs--model-default
                               zettel-workspace-verbs--oneshot-default-model))
                          (zettel-workspace-verbs--read-model repository))))))
         (prompt (zettel-workspace-verbs--read-for
                  command 'prompt
                  (lambda ()
                    (zettel-workspace-verbs--read-required-prompt
                     (if about
                         (format "One-shot fix for %s (%s): " about repository-name)
                       (format "One-shot (%s): " repository-name))
                     "a one-shot IS its prompt"
                     (zettel-workspace-verbs--oneshot-history-file)
                     t))))
         (context (and about (zettel-workspace-verbs--ref about))))
    (zettel-workspace--info zettel-workspace-verbs--create-log-scope
                      "elisp.verbs.create-one-shot mode=dynamic model={model} context={context}"
                      :model (prin1-to-string model) :context (prin1-to-string about))
    (zettel-workspace-verb-create
     repository :one-shot
     :prompt (zettel-workspace-verbs--with-learn-chat-preamble prompt)
     :context context
     :model model)))

;;;; ---- A fixed repository on the roster ---------------------------------

(defun zettel-workspace-verbs--repository-name (repository)
  "Return the name of REPOSITORY, a `RepositoryRef\='.
The name is its main checkout\='s basename.
Every `RepositoryRef\=' the roster hands out carries its directory, so a
ref without one is a bug: it is recorded through the canonical error log
and fails hard."
  (let ((dir (plist-get repository :dir)))
    (unless (and (stringp dir) (not (string-empty-p dir)))
      (zettel-workspace--error zettel-workspace-verbs--create-log-scope
                         "elisp.verbs.repository-name repository={repository} cause=no-directory"
                         :repository (prin1-to-string repository))
      (error "zettel: RepositoryRef %S has no directory" repository))
    (file-name-nondirectory (directory-file-name dir))))

(defun zettel-workspace-verbs--roster-repository-at (main)
  "Return the `RepositoryRef' of the roster repository space at directory MAIN.
MAIN is a canonical main worktree; each space\='s directory is
canonicalized before the comparison.  Answers nil when no space matches,
because what a missing repository means -- and how it is refused -- is the
caller\='s: every creation that targets a FIXED repository rather than the
current workspace\='s finds it here."
  (when-let* ((lead (cl-find-if
                     (lambda (lead)
                       (let ((dir (plist-get (zettel-workspace-verbs--repo-space-ref lead) :dir)))
                         (and dir (equal (zettel-workspace--path-canonical dir) main))))
                     (zettel-workspace-verbs--repo-spaces))))
    (zettel-workspace-verbs--repo-space-ref lead)))

(defun zettel-workspace-verbs--zettel-repository ()
  "Return the `RepositoryRef' of the repository zettel\='s source lives in.
The repository is found by its main worktree: the parent of the git
common-dir of the module root (the directory holding
`zettel-workspace-metaprompt-file'), so a module loaded from a linked worktree
still names its main checkout.  It is matched against the roster\='s
repository spaces by canonical directory.  Every creation FIXED to
zettel\='s own repository finds it here.

Refuses when the module root is not in a git repository, or when that
repository is not on the roster -- a creation fixed to it has nowhere
else to go, and registering the repository (`SPC TAB p') is the
user\='s act."
  (let* ((module-root (file-name-directory zettel-workspace-metaprompt-file))
         (main (zettel-workspace--main-worktree-for-dir module-root)))
    (unless main
      (zettel-workspace--error zettel-workspace-verbs--create-log-scope
                         "elisp.verbs.zettel-workspace-repository-unresolved module-root={module_root} cause=not-a-git-repository"
                         :module_root module-root)
      (user-error "zettel: Zettel's source at %s is in no git repository" module-root))
    (or (zettel-workspace-verbs--roster-repository-at main)
        (progn
          (zettel-workspace--warn zettel-workspace-verbs--create-log-scope
                            "elisp.verbs.zettel-workspace-repository-unregistered module-root={module_root} main={main}"
                            :module_root module-root :main main)
          (user-error "zettel: Zettel's repository %s is not on the roster; register it with SPC TAB p"
                      main)))))

;;;; ---- Shutdown and merge-queue commands --------------------------------

(defconst zettel-workspace-verbs-drain-reason-kinds
  '(("deploy" . :deploy) ("maintenance" . :maintenance) ("operator" . :operator))
  "The `DrainReason' arms by their prompt label.
THE ARM IS THE REASON -- never a bare string; the note lives inside the one
arm that owns it.")

(defun zettel-workspace-verbs--read-drain-reason ()
  "Read a FLAT `DrainReason'.  The operator arm's note is REQUIRED non-blank."
  (let* ((choice (completing-read "Reason: "
                                  (mapcar #'car zettel-workspace-verbs-drain-reason-kinds)
                                  nil t))
         (arm (cdr (assoc choice zettel-workspace-verbs-drain-reason-kinds))))
    (if (eq arm :operator)
        (let ((note (string-trim (read-string "Operator note: "))))
          (when (string-empty-p note)
            (user-error "zettel: an operator reason requires a note"))
          (list :arm :operator :note note))
      (list :arm arm))))

(defun zettel-workspace-daemon-shutdown-schedule (minutes)
  "Schedule the daemon to drain and exit MINUTES from now.
The reason is REQUIRED: the drain_scheduled push carries it verbatim and
every client's standing banner names it."
  (interactive "nDrain in how many minutes: ")
  (let ((at-ms (+ (zettel-workspace--now-unix-ms) (* minutes 60 1000)))
        (reason (zettel-workspace-verbs--read-drain-reason)))
    (zettel-workspace-verb-shutdown-schedule
     (list :arm :schedule :at-ms at-ms :reason reason))))

(defun zettel-workspace-daemon-shutdown-cancel ()
  "Drop the daemon's standing shutdown schedule and resume normal intake."
  (interactive)
  (zettel-workspace-verb-shutdown-schedule (list :arm :cancel)))

(defun zettel-workspace-daemon-shutdown-now ()
  "Stop the daemon now.  The reason rides the shutdown announcement."
  (interactive)
  (zettel-workspace-verb-shutdown-schedule
   (list :arm :now :reason (zettel-workspace-verbs--read-drain-reason))))

(defun zettel-workspace-verbs--merge-queue-repository (&optional ws)
  "Return the repository ref scoping a queue change for WS, or refuse.
THE QUEUE IS PER REPOSITORY, so a caller that means one names it: the ref
is the roster repository space's own key for the workspace's space, which
is the only place Emacs holds one.  Errors when the roster has no space for WS
— sending the daemon-wide switch instead would pause every repository on
a caller who asked about one."
  (let* ((ws (zettel-workspace-verbs--target-ws ws "Merge queue of workspace: "))
         (ref (zettel-workspace-verbs--ref ws))
         (repository (zettel-workspace-roster-repository-of (plist-get ref :id))))
    (or repository
        (progn
          (zettel-workspace--warn ws "elisp.verbs.no-repository ws={ws}" :ws ws)
          (user-error "zettel: no roster repository for workspace %s" ws)))))

(defun zettel-workspace-merge-queue-pause (&optional daemon-wide)
  "Stop admitting merges to the front of THIS workspace's repository queue.
With a prefix argument DAEMON-WIDE the repository is omitted, which is the
contract's spelling of every repository that has a queue."
  (interactive "P")
  (zettel-workspace-verb-merge-queue
   (list :arm :pause
         :repository (unless daemon-wide (zettel-workspace-verbs--merge-queue-repository)))))

(defun zettel-workspace-merge-queue-resume (&optional daemon-wide)
  "Resume admitting merges on THIS workspace's repository queue.
With a prefix argument DAEMON-WIDE the repository is omitted, resuming
every repository that has a queue."
  (interactive "P")
  (zettel-workspace-verb-merge-queue
   (list :arm :resume
         :repository (unless daemon-wide (zettel-workspace-verbs--merge-queue-repository)))))

(defun zettel-workspace-merge-queue-evict (&optional ws)
  "Take the current workspace's merge off the queue."
  (interactive)
  (let ((ws (zettel-workspace-verbs--target-ws ws "Evict the merge of workspace: ")))
    (zettel-workspace-verb-merge-queue
     (list :arm :evict :workspace (zettel-workspace-verbs--ref ws)))))

(provide 'verbs)

;;; verbs.el ends here
