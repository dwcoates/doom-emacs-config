;;; open-tabs.el --- Workspaces opened by the daemon before their tabs show -*- lexical-binding: t; -*-

;;; Commentary:

;; THE EDITOR ASKS, THE DAEMON OPENS, THE EDITOR SHOWS (owner rulings
;; 2026-10-12, docs/protobuf-design/open-tabs.md).  A workspace's tab is
;; drawn only once the daemon has answered it `opened': its session served
;; by Zettel's services and, when this Emacs loads a web page for it,
;; that page drawn.  This file is the editor's half:
;;
;;   - every roster row that has no open answered for it is asked for with
;;     ONE `OpenTabs' call per roster walk, its web page loaded at that same
;;     moment (`zettel-workspace-open-tabs-reconcile');
;;   - its tab stays out of the bar until its `opened' frame arrives
;;     (`zettel-workspace-open-tabs-holds-p'), and is then drawn at its place in
;;     the registry's tab order, never waiting on any other workspace;
;;   - every step the daemon reports is one minibuffer line;
;;   - a WITHHELD workspace (backlogged by the user, or in a collapsed repository
;;     section) is asked for too, and answered at once without starting
;;     anything; when it is shown again it is asked for again, and when an
;;     open one is backlogged by the user its page is dropped (the daemon leaves
;;     its cache to lapse, then stands its session down);
;;   - A FOLD CLOSES WHAT IT MAKES NOT VISIBLE (owner ruling, 2026-11-21,
;;     which supersedes the request of 2026-10-30 that a fold unloaded its
;;     pages and kept their slots).  A workspace the daemon stops calling
;;     visible is torn down whole, perspective, stream and page
;;     (frontend.v1.RosterRowVisibility);
;;   - A DAEMON-ONLY RESTART NEVER CLOSES A TAB.  What is open is this
;;     process's own record, so a daemon that restarts finds every open tab
;;     still standing; only an open still in flight when its stream ends is
;;     asked for again, on the next link-up or roster push.
;;
;; THE STARTUP is this process's FIRST open: from process start until it
;; finishes, the frame has no workspace of the user's yet.  It lands on the
;; workspace the user had selected before the restart -- the roster's
;; `current', which the daemon keeps durably -- once that tab is drawn
;; (owner ruling, 2026-10-22: a restart, a deploy or a landed merge never
;; changes the selection).  Only when the roster names no workspace the
;; startup can draw does it land on the first drawn tab it opens.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace--ws-by-ref-id "workspace" (id))
(declare-function zettel-workspace--ws-get "workspace" (ws key))
(declare-function zettel-workspace-roster-refresh-order "roster" ())
(declare-function zettel-workspace-roster-apply-current "roster" ())
(declare-function zettel-workspace-roster-drawn-tab-order "roster" ())
(declare-function zettel-workspace-roster-note-row "roster" (row revision))
(declare-function zettel-workspace-host-request-switch "host" (target trigger &optional name narrow-keys))
(declare-function zettel-workspace--ensure-input-buffer "panels" (ws))
(declare-function zettel-workspace--frontend-precreate-webview "frontend" (ws))
(declare-function zettel-workspace--frontend-detach-webview "frontend" (ws buf))
(declare-function zettel-workspace-webhost-has-page-p "webhost" (ws))
(declare-function zettel-workspace-webhost-load-for-open "webhost" (ws))
(declare-function zettel-workspace-page-drop-announced "page-unload" (ws still-p drop on-kept))
(declare-function zettel-workspace-open-progress-note-loaded "open-progress" (ws))
(declare-function zettel-workspace-rpc-open-tabs "rpc" (conn workspaces on-push on-close))
(declare-function zettel-workspace-connect-stream-cancel "connect" (stream))
(declare-function zettel-workspace-link-primary "daemon-link" ())
(declare-function zettel-workspace-host-view-where-served "host" (ws address trigger))
(declare-function zettel-workspace-host-conn "host" (ws))
(declare-function zettel-workspace-host-serving-address "host" (arm-plist))
(declare-function zettel-workspace-connect-connection-address "connect" (conn))
(declare-function zettel-workspace-connect-connection-alive-p "connect" (conn))
(declare-function zettel-workspace-connect-stream-conn "connect" (stream))
(declare-function zettel-workspace-startup-first-hooks-arm "startup" ())
(declare-function zettel-workspace-startup-reach "startup" (milestone))
(declare-function zettel-workspace-startup-ended "startup" ())
(declare-function zettel-workspace--pseudo-workspace-name-p "core" (ws))
(declare-function zettel-workspace--ws-current-name "workspace" ())

(declare-function zettel-workspace-roster--current-id "roster" (roster))

(defvar zettel-workspace-roster-view)
(defvar zettel-workspace-roster--stream)
(defvar zettel-workspace-roster--walking)
(defvar zettel-workspace-link-up-functions)
(defvar zettel-workspace-host-reattached-functions)

(defconst zettel-workspace-open-tabs--handover-causes '(:transferring-away :not-yet-adopted)
  "The refusal causes that are a rollout's handover, not a failure.
The workspace is moving between daemons: the one asked has handed it on,
or has not taken it over yet.  Its tab is held, and asked for again once
the workspace is re-attached to the daemon that serves it.")

(defconst zettel-workspace-open-tabs--central
  '(:zettel-workspace-central "opening tabs spans every workspace")
  "The log scope of every record that names no one workspace.")

;;;; ---- State --------------------------------------------------------------

(defvar zettel-workspace-open-tabs--state (make-hash-table :test 'equal)
  "Ref id -> where its open stands.
`in-flight' while an `OpenTabs' names it and has not answered it; `open'
once answered ready or failed while visible (its tab is drawn); `dormant'
while it is hidden, or was answered hidden (asked for again when shown);
`refused' once the daemon refused to open it for good; `handover' once it
refused because the workspace is moving between daemons (asked for again
when the workspace is re-attached, `zettel-workspace-open-tabs--on-reattached').
An id with no entry has never been asked for, or its open's stream ended
unanswered.  A defvar, so a hot reload keeps every open tab.")

(defvar zettel-workspace-open-tabs--reattached-while-asked (make-hash-table :test 'equal)
  "Ref ids re-attached to a daemon while their open was in flight.
A handover refusal that arrives AFTER its workspace's reattach finished
has no reattach left to wait for, so it is asked for again at once.  The
entry goes with the open's answer, whatever it is.")

(cl-defstruct (zettel-workspace-open-tabs--request (:constructor zettel-workspace-open-tabs--request-make))
  "One `OpenTabs' request.
CANCEL ends its stream (what the sender answered); PAGE-DROPPED is set
when a page it waited on was dropped, so its close asks again at once."
  cancel page-dropped)

(defvar zettel-workspace-open-tabs--page-waits (make-hash-table :test 'equal)
  "Ref id -> the `zettel-workspace-open-tabs--request' still waiting on its page.
AN OPEN ASKED WITH A PAGE LOADING WAITS FOR THAT PAGE TO DRAW, so a page
dropped before it drew would leave the open unanswered for as long as its
stream stands: the tab held, the row `opening', and the frame never
landing on it however often it is selected (2026-11-24: a workspace
parked 140ms after its revived slot loaded its page stood so for an
hour).  So every drop of such a page ends its
request's stream (`zettel-workspace-open-tabs--page-removed'), whose close asks
again for every workspace it left unanswered, each with the page it holds
then.  The entry goes with the workspace's answer or its stream's close.")

(defvar zettel-workspace-open-tabs--rows nil
  "The last roster walk's rows: plists
`(:id :name :ref :collapsed :untabbed :backlogged)'.  `:collapsed' is a tab
off the bar, folded, untabbed or backlogged; `:backlogged' is only the user\='s
hide; `:untabbed' is a lead that takes no tab, held while it is the selection.
ONLY THE HIDE DROPS A HELD PAGE: a collapsed row that is not backlogged is
still visible (frontend.v1.RosterRowVisibility) -- a space's untabbed lead,
or a folded one that is working or unviewed -- so this editor keeps it open,
its tab off the bar.")

(defvar zettel-workspace-open-tabs--startup 'expected
  "Where this process's first open stands.
`expected' from process start until it is asked for, `running' while it
is, `done' once it finished or its stream ended.")

(defvar zettel-workspace-open-tabs--startup-selected nil
  "The workspace the startup selected, once one of its opened tabs is drawn.")

(defvar zettel-workspace-open-tabs-sender #'zettel-workspace-open-tabs--send-to-daemon
  "The function that sends one `OpenTabs' request.
Called with WORKSPACES, ON-FRAME and ON-CLOSE; returns a function of no
arguments that cancels the request's stream when it was sent, nil when
it was not.  The daemon boundary: a test answers through its own.")

(defun zettel-workspace-open-tabs-starting-p ()
  "Return non-nil until this process's first open has finished."
  (not (eq zettel-workspace-open-tabs--startup 'done)))

(defun zettel-workspace-open-tabs-choosing-p ()
  "Return non-nil while the startup runs and has not chosen its selection.
Until it has, the frame has no workspace of the user's to move to."
  (and (zettel-workspace-open-tabs-starting-p) (null zettel-workspace-open-tabs--startup-selected)))

(defun zettel-workspace-open-tabs--ws-id (ws)
  "Return workspace WS\='s ref id, or nil when WS has none."
  (plist-get (zettel-workspace--ws-get ws :ref) :id))

(defun zettel-workspace-open-tabs--ws-row (ws)
  "Return workspace WS\='s row of the last roster walk, or nil."
  (let ((id (zettel-workspace-open-tabs--ws-id ws)))
    (and id (zettel-workspace-open-tabs--row id))))

(defun zettel-workspace-open-tabs-backlogged-p (ws)
  "Return non-nil when the user hid workspace WS.
This editor holds a backlogged workspace only while it is the selection
\(frontend.v1.RosterRowVisibility).  Read from the last roster walk; a workspace
it did not meet is not backlogged."
  (let ((row (zettel-workspace-open-tabs--ws-row ws)))
    (and row (plist-get row :backlogged) t)))

(defun zettel-workspace-open-tabs-holds-p (id)
  "Return non-nil while workspace ID's tab is kept out of the tab order.
Every tab is held until the daemon has answered it open.  A BACKLOGGED one
(`dormant') is not held: it keeps its place in the order and the bar
leaves it undrawn, as it always has; shown again, it is held for its new
open in the same walk."
  (and id (not (memq (gethash id zettel-workspace-open-tabs--state) '(open dormant)))))

;;;; ---- Lines --------------------------------------------------------------

(defun zettel-workspace-open-tabs-waits-on-page-p (id)
  "Return non-nil while workspace ID\='s open waits on its page to draw."
  (and (gethash id zettel-workspace-open-tabs--page-waits) t))

(defun zettel-workspace-open-tabs--name (ref)
  "Return the name the lines use for workspace REF."
  (let ((id (plist-get ref :id)))
    (or (and id (zettel-workspace--ws-by-ref-id id))
        (file-name-nondirectory (directory-file-name (or (plist-get ref :dir) ""))))))

(defmacro zettel-workspace-open-tabs--say (template &rest named)
  "Say one line, TEMPLATE with NAMED, in the minibuffer and the log.
A log-site macro (`zettel-workspace--phase-echo' under this file's central
scope): TEMPLATE is a literal and NAMED its :name VALUE pairs."
  `(zettel-workspace--phase-echo zettel-workspace-open-tabs--central ,template ,@named))

(defun zettel-workspace-open-tabs--say-step (ws step)
  "Say the line for workspace WS's STEP, a decoded `OpenTabsStep.step' oneof."
  (let ((value (plist-get step :value)))
    (pcase (plist-get step :arm)
      (:starting-session (zettel-workspace-open-tabs--say "{ws}: starting session…" :ws ws))
      (:waking (zettel-workspace-open-tabs--say "{ws}: waking from sleep…" :ws ws))
      (:resuming (zettel-workspace-open-tabs--say "{ws}: resuming the conversation…" :ws ws))
      (:vendor-retrying
       (zettel-workspace-open-tabs--say "{ws}: Claude did not start, retrying (attempt {attempt})…"
                                  :ws ws :attempt (plist-get value :attempt)))
      (:vendor-rejected
       (zettel-workspace-open-tabs--say "{ws}: Claude refused to start: {start}." :ws ws :start (plist-get value :cause)))
      (:vendor-failed (zettel-workspace-open-tabs--say "{ws}: Claude failed to start after 10 minutes." :ws ws))
      (:cold-gate (zettel-workspace-open-tabs--say "{ws}: needs your answer to resume (large context)." :ws ws))
      (:offline (zettel-workspace-open-tabs--say "{ws}: offline, waiting for the network…" :ws ws))
      (:served (zettel-workspace-open-tabs--say "{ws}: session up, waiting for its page…" :ws ws))
      (:page-connected (zettel-workspace-open-tabs--say "{ws}: page connected, drawing the conversation…" :ws ws))
      (:conversation-read (zettel-workspace-open-tabs--say "{ws}: conversation read." :ws ws))
      (:resuming-cut-turn
       (zettel-workspace-open-tabs--say "{ws}: resuming the turn the restart cut…" :ws ws))
      (:page-drawn
       (zettel-workspace-open-tabs--say "{ws}: page drawn." :ws ws)
       (when (fboundp 'zettel-workspace-open-progress-note-loaded)
         (zettel-workspace-open-progress-note-loaded ws)))
      (arm (zettel-workspace--error zettel-workspace-open-tabs--central
                              "elisp.open-tabs.unknown-step arm={arm} ws={ws}" :arm (prin1-to-string arm) :ws ws)))))

;;;; ---- Asking -------------------------------------------------------------

(defun zettel-workspace-open-tabs--conn ()
  "Return the connection the roster rides, else the primary link, else nil.
The daemon that served the rows is the one asked to open them."
  (or (and (bound-and-true-p zettel-workspace-roster--stream)
           (zettel-workspace-connect-stream-conn zettel-workspace-roster--stream))
      (zettel-workspace-link-primary)))

(defun zettel-workspace-open-tabs--send-to-daemon (workspaces on-frame on-close &optional conn)
  "Send `OpenTabs' for WORKSPACES; ON-FRAME and ON-CLOSE take its answers.
CONN is the daemon asked when the workspaces are served by one other than
the roster's (`zettel-workspace-open-tabs--serving-conn'); the roster's
otherwise.  Returns nil, sending nothing, when there is no daemon
connection, and otherwise a function that cancels the request's stream."
  (let ((conn (or conn (zettel-workspace-open-tabs--conn))))
    (when conn
      (let ((stream (zettel-workspace-rpc-open-tabs conn workspaces on-frame on-close)))
        (lambda () (zettel-workspace-connect-stream-cancel stream))))))

(defun zettel-workspace-open-tabs--page (name hidden)
  "Make workspace NAME's slot unless it is HIDDEN; return the page arm.
`:loading' when NAME's page is held now (made here, or already
standing, and loaded if a reload deferred it), `:none' when it is HIDDEN or holds no page: a slot is made with
a page wherever one is wanted (`zettel-workspace-page-unload-wanted-p': every
workspace held here but a cold-gated one, whose show holds it back).  A
page that FAILS to load is recorded at ERROR and asked `:none', so the
workspace still opens (its tab shows no page) and no other row's open is
lost."
  (unless hidden
    (condition-case err
        (progn
          (zettel-workspace--ensure-input-buffer name)
          (zettel-workspace--frontend-precreate-webview name)
          ;; A STANDING SLOT'S PAGE MAY BE DEFERRED, and this open waits on it.
          (zettel-workspace-webhost-load-for-open name))
      (error
       (zettel-workspace--error name "elisp.open-tabs.page-failed ws={ws} error={error}"
                          :ws name :error (error-message-string err)))))
  (list :arm (if (and (not hidden) (zettel-workspace-webhost-has-page-p name))
                 :loading
               :none)))

(defun zettel-workspace-open-tabs--ask (rows &optional conn)
  "Ask the daemon to open ROWS, loading each visible one's page first.
CONN, when given, is the daemon serving ROWS other than the roster's.
Every row is marked in flight; when the request cannot be sent they are
left unasked, and the next link-up or roster walk asks again."
  (let* ((startup (eq zettel-workspace-open-tabs--startup 'expected))
         (ids (mapcar (lambda (row) (plist-get row :id)) rows))
         (request (zettel-workspace-open-tabs--request-make))
         (workspaces
          (mapcar (lambda (row)
                    (list :workspace (plist-get row :ref)
                          :page (zettel-workspace-open-tabs--page (plist-get row :name)
                                                            (plist-get row :backlogged))))
                  rows)))
    (dolist (id ids) (puthash id 'in-flight zettel-workspace-open-tabs--state))
    ;; THE PAGE WAITS ARE NOTED BEFORE THE SEND: a sender may answer before
    ;; it returns, and each answer clears its own.
    (cl-mapc (lambda (id w)
               (when (eq (plist-get (plist-get w :page) :arm) :loading)
                 (puthash id request zettel-workspace-open-tabs--page-waits)))
             ids workspaces)
    (zettel-workspace--info zettel-workspace-open-tabs--central
                      "elisp.open-tabs.ask workspaces={workspaces} startup={startup} pages={pages}"
                      :workspaces (length rows) :startup startup
                      :pages (prin1-to-string (cl-mapcar (lambda (row w)
                                   (cons (plist-get row :name)
                                         (plist-get (plist-get w :page) :arm)))
                                 rows workspaces)))
    (when startup
      (setq zettel-workspace-open-tabs--startup 'running)
      (zettel-workspace-open-tabs--say "opening {rows_count} workspaces…" :rows_count (length rows)))
    (if-let ((cancel (apply zettel-workspace-open-tabs-sender workspaces
                            (lambda (frame) (zettel-workspace-open-tabs--on-frame frame startup))
                            (lambda (outcome)
                              (zettel-workspace-open-tabs--on-close ids outcome startup request))
                            (and conn (list conn)))))
        (progn
          (unless (functionp cancel)
            (zettel-workspace--fatal zettel-workspace-open-tabs--central
                               "elisp.open-tabs.sender-answered-no-cancel answer={answer}"
                               :answer (prin1-to-string cancel)))
          (setf (zettel-workspace-open-tabs--request-cancel request) cancel))
      (zettel-workspace-open-tabs--forget-page-waits ids request)
      (dolist (id ids) (remhash id zettel-workspace-open-tabs--state))
      (when startup (setq zettel-workspace-open-tabs--startup 'expected))
      (zettel-workspace--info zettel-workspace-open-tabs--central
                        "elisp.open-tabs.unsent workspaces={workspaces} reason=no-connection"
                        :workspaces (length rows)))))

(defun zettel-workspace-open-tabs--forget-page-waits (ids request)
  "Forget every page wait of IDS that REQUEST holds.
A later request may hold an id's wait by now; that one is kept."
  (dolist (id ids)
    (when (eq (gethash id zettel-workspace-open-tabs--page-waits) request)
      (remhash id zettel-workspace-open-tabs--page-waits))))

(defun zettel-workspace-open-tabs--page-removed (ws)
  "End the open waiting on WS's page, now that the host dropped that page.
The page will never draw, so the open would never be answered; its
stream's close asks again for every workspace it left unanswered
\(`zettel-workspace-open-tabs--on-close').  A page no open waits on ends nothing."
  (let* ((id (zettel-workspace-open-tabs--ws-id ws))
         (request (and id (gethash id zettel-workspace-open-tabs--page-waits))))
    (when request
      (remhash id zettel-workspace-open-tabs--page-waits)
      (let ((cancel (zettel-workspace-open-tabs--request-cancel request)))
        (unless cancel
          (zettel-workspace--fatal ws "elisp.open-tabs.page-wait-unsent ws={ws} id={id}"
                             :ws ws :id id))
        (zettel-workspace--info ws "elisp.open-tabs.page-dropped-while-asked ws={ws} id={id}"
                          :ws ws :id id)
        (setf (zettel-workspace-open-tabs--request-page-dropped request) t)
        (funcall cancel)))))

(add-hook 'zettel-workspace-webhost-page-removed-functions #'zettel-workspace-open-tabs--page-removed)

(defun zettel-workspace-open-tabs--owed-p (row)
  "Return non-nil when ROW must be asked for now."
  (pcase (gethash (plist-get row :id) zettel-workspace-open-tabs--state)
    ('nil t)
    ('dormant (not (plist-get row :backlogged)))
    (_ nil)))

(defun zettel-workspace-open-tabs--dormant (id)
  "Mark workspace ID dormant: hidden, its tab back in the order, undrawn.
Outside a walk the order is re-derived at once; a walk derives it itself."
  (puthash id 'dormant zettel-workspace-open-tabs--state)
  (unless zettel-workspace-roster--walking
    (zettel-workspace-roster-refresh-order)))

(defun zettel-workspace-open-tabs--withdraw (row)
  "Take open ROW's tab off the bar, now that the user hid it.
It drops its page and slot (`zettel-workspace-open-tabs--hide').  Only a
backlogged row is withdrawn: every caller asks it of the user's hide alone,
never of a row merely off the bar (`zettel-workspace-open-tabs--rows'), so a row
that is not backlogged here is a caller's broken invariant, and is fatal."
  (unless (plist-get row :backlogged)
    (zettel-workspace--fatal (plist-get row :name)
                       "elisp.open-tabs.withdraw-not-backlogged ws={ws} id={id}"
                       :ws (plist-get row :name) :id (plist-get row :id)))
  (zettel-workspace-open-tabs--hide row))

(defun zettel-workspace-open-tabs--hide (row)
  "Drop open ROW's page, now that the user hid it: it shows nothing.
The tab goes dormant at once; the page goes once the daemon is told
\(`zettel-workspace-page-drop-announced'), so the workspace, which stays open
and may be running a turn, is never drawn severed.  A row shown again
while the report was in flight keeps its page."
  (let* ((name (plist-get row :name))
         (id (plist-get row :id))
         (buf (zettel-workspace--ws-get name :frontend-buffer)))
    (zettel-workspace-open-tabs--dormant id)
    (zettel-workspace--info name "elisp.open-tabs.hidden ws={ws} page={page}" :ws name :page (buffer-live-p buf))
    (when (buffer-live-p buf)
      (zettel-workspace-page-drop-announced
       name
       (lambda ()
         (and (eq (gethash id zettel-workspace-open-tabs--state) 'dormant)
              (eq (zettel-workspace--ws-get name :frontend-buffer) buf)
              (buffer-live-p buf)))
       (lambda ()
         (zettel-workspace--frontend-detach-webview name buf)
         (zettel-workspace--info name "elisp.open-tabs.page-dropped ws={ws}" :ws name))
       (lambda (why)
         (zettel-workspace--info name "elisp.open-tabs.page-kept ws={ws} why={why}" :ws name :why why))))))

(defun zettel-workspace-open-tabs-reconcile (rows)
  "Bring every open in line with the roster walk's ROWS, then ask for the owed.
ROWS are plists `(:id :name :ref :collapsed :untabbed :backlogged)', every
workspace the roster gives a tab, in tab order.  A workspace gone from them is
forgotten; an open one the user now hid is withdrawn
(`zettel-workspace-open-tabs--withdraw'), while one merely off the bar stays
open;
every one never asked for, or shown again, is asked for in ONE request."
  (let ((wanted (make-hash-table :test 'equal)))
    (dolist (row rows) (puthash (plist-get row :id) t wanted))
    (dolist (id (hash-table-keys zettel-workspace-open-tabs--state))
      (unless (gethash id wanted)
        (remhash id zettel-workspace-open-tabs--state)
        (remhash id zettel-workspace-open-tabs--reattached-while-asked))))
  (setq zettel-workspace-open-tabs--rows rows)
  (dolist (row rows)
    (when (and (plist-get row :backlogged)
               (eq (gethash (plist-get row :id) zettel-workspace-open-tabs--state) 'open))
      (zettel-workspace-open-tabs--withdraw row)))
  (let ((owed (cl-remove-if-not #'zettel-workspace-open-tabs--owed-p rows)))
    (cond
     (owed (zettel-workspace-open-tabs--ask owed))
     ;; NOTHING TO OPEN AT ALL: an empty registry still ends the startup.
     ((and (null rows) (eq zettel-workspace-open-tabs--startup 'expected))
      (zettel-workspace-open-tabs--end-startup "no-workspaces")))))

(defun zettel-workspace-open-tabs-forget (ws)
  "Forget workspace WS's open, now that its tab is being torn down.
Called first by every teardown of a tab
(`zettel-workspace-roster--tear-down-tab',
`zettel-workspace--kill-one-workspace'), before anything drops WS's page.

A TORN-DOWN TAB IS OWED NO OPEN.  The teardown drops WS's page, and a page
dropped while its open waits on it ends that open's stream and asks again
for every owed row of the last walk
(`zettel-workspace-open-tabs--page-removed').
The walk tearing WS down has not replaced those rows yet, so they still
listed WS, and the ask made WS a fresh slot mid-teardown that the tombstone
then orphaned under WS's buffer name: every later slot of WS was
uniquified (`<2>'), matched no panel pattern, and the tab bar stayed up
over WS's own webview (2026-11-24).  Forgotten here, WS is no row, holds
no wait, and is asked for again only by a walk that lists it.  The
daemon's answer to an open still in flight for WS finds no row
(`zettel-workspace-open-tabs--opened')."
  (when-let ((id (zettel-workspace-open-tabs--ws-id ws)))
    (setq zettel-workspace-open-tabs--rows
          (cl-remove id zettel-workspace-open-tabs--rows
                     :key (lambda (row) (plist-get row :id)) :test #'equal))
    (remhash id zettel-workspace-open-tabs--state)
    (remhash id zettel-workspace-open-tabs--reattached-while-asked)
    (remhash id zettel-workspace-open-tabs--page-waits)
    (zettel-workspace--info ws "elisp.open-tabs.forgotten ws={ws} id={id}" :ws ws :id id)))

(defun zettel-workspace-open-tabs--ask-owed (&rest _)
  "Ask again for every workspace of the last walk still owed an open.
On a link-up: an open whose stream ended unanswered is asked for again
once a daemon is serving."
  (let ((owed (cl-remove-if-not #'zettel-workspace-open-tabs--owed-p zettel-workspace-open-tabs--rows)))
    (when owed
      (zettel-workspace-open-tabs--ask owed))))

(add-hook 'zettel-workspace-link-up-functions #'zettel-workspace-open-tabs--ask-owed)

;;;; ---- Answers ------------------------------------------------------------

(defun zettel-workspace-open-tabs--row (id)
  "Return the last walk's row for workspace ID, or nil."
  (cl-find id zettel-workspace-open-tabs--rows
           :key (lambda (row) (plist-get row :id)) :test #'equal))

(defun zettel-workspace-open-tabs--on-frame (frame startup)
  "Take one decoded `OpenTabsResponse' FRAME; STARTUP marks the first open."
  (let ((value (plist-get frame :value)))
    (pcase (plist-get frame :arm)
      (:step
       (zettel-workspace-open-tabs--say-step (zettel-workspace-open-tabs--name (plist-get value :workspace))
                                       (plist-get value :step)))
      (:opened (zettel-workspace-open-tabs--opened value))
      (:finished
       (when startup
         (zettel-workspace-open-tabs--say-finished value)
         (zettel-workspace-open-tabs--end-startup "finished")))
      (arm (zettel-workspace--error zettel-workspace-open-tabs--central
                              "elisp.open-tabs.unknown-frame arm={arm}" :arm (prin1-to-string arm))))))

(defun zettel-workspace-open-tabs--opened (opened)
  "Take one workspace's OPENED answer: draw its tab, or record why not."
  (let* ((ref (plist-get opened :workspace))
         (id (plist-get ref :id))
         (ws (zettel-workspace-open-tabs--name ref))
         (outcome (plist-get opened :outcome))
         (row (zettel-workspace-open-tabs--row id))
         (reattached (gethash id zettel-workspace-open-tabs--reattached-while-asked)))
    (remhash id zettel-workspace-open-tabs--reattached-while-asked)
    (remhash id zettel-workspace-open-tabs--page-waits)
    (pcase (plist-get outcome :arm)
      ((or :ready :failed)
       (cond
        ((null row)
         ;; Closed while it opened: the walk already forgot it.
         (zettel-workspace--info ws "elisp.open-tabs.opened-gone ws={ws} id={id}" :ws ws :id id))
        ((plist-get row :backlogged)
         ;; Backlogged while it opened: it drops its page (the daemon stands
         ;; it down once its cache lapses).  A row merely off the bar (folded
         ;; or untabbed) is still visible, so its tab is drawn, off the bar.
         (zettel-workspace-open-tabs--withdraw row))
        (t
         ;; THE ROW RIDES THE ANSWER: indexed before the tab is drawn, so it
         ;; is drawn with the workspace's status as of the answer.  A chat
         ;; thread has no row: the roster lists it in its thread section.
         (let* ((value (plist-get outcome :value))
                (listing (plist-get value :listing)))
           (when (eq (plist-get listing :arm) :row)
             (zettel-workspace-roster-note-row (plist-get listing :value)
                                         (or (plist-get value :roster-revision) 0))))
         (when (eq (plist-get outcome :arm) :failed)
           (zettel-workspace-open-tabs--say "{ws}: could not be opened: {opened}."
                                      :ws ws :opened (plist-get (plist-get outcome :value) :reason)))
         (zettel-workspace-open-tabs--show id ws))))
      (:hidden
       (when row (zettel-workspace-open-tabs--dormant id))
       (zettel-workspace--info ws "elisp.open-tabs.opened-hidden ws={ws} id={id}" :ws ws :id id)
       (zettel-workspace-open-tabs--maybe-land-startup))
      ((and :refused
            (guard (memq (zettel-workspace-open-tabs--cause-arm outcome)
                         zettel-workspace-open-tabs--handover-causes)))
       (zettel-workspace-open-tabs--handed-over row id ws outcome reattached))
      (:refused
       (when row (puthash id 'refused zettel-workspace-open-tabs--state))
       (zettel-workspace--error ws "elisp.open-tabs.refused ws={ws} id={id} cause={cause}"
                          :ws ws :id id :cause (prin1-to-string (plist-get outcome :value)))
       (zettel-workspace-open-tabs--say "{ws}: the daemon refused to open it ({cause})."
                                  :ws ws :cause (zettel-workspace-open-tabs--cause-word outcome))
       (zettel-workspace-open-tabs--maybe-land-startup))
      (arm (zettel-workspace--error ws "elisp.open-tabs.unknown-outcome arm={arm} ws={ws}" :arm (prin1-to-string arm) :ws ws)))))

(defun zettel-workspace-open-tabs--cause-arm (refused)
  "Return REFUSED's cause arm keyword, e.g. `:unknown-workspace'."
  (plist-get (plist-get (plist-get refused :value) :cause) :arm))

(defun zettel-workspace-open-tabs--cause-word (refused)
  "Return the words naming REFUSED's cause, e.g. \"unknown-workspace\"."
  (let ((arm (zettel-workspace-open-tabs--cause-arm refused)))
    (if (keywordp arm) (substring (symbol-name arm) 1) "unnamed")))

;;;; ---- The handover ---------------------------------------------------------

;; A HANDOVER REFUSAL IS NOT A FAILURE.  During a rollout the daemon asked can
;; have handed the workspace on (`transferring_away') or not taken it over yet
;; (`not_yet_adopted'), and a workspace in the middle of a turn stays with the
;; old daemon until the turn lets it go.  Held as `refused', its tab was held
;; for the rest of the Emacs session (2026-10-26: `charm-inference-sf17' was
;; adopted by the new daemon at 13:34 and its tab never appeared, while the
;; sidebar numbered it 7).  The workspace's REATTACH is the moment a daemon
;; serves it (`zettel-workspace-host-reattached-functions'), so it is asked for
;; again then: once per reattach, never on a walk, so a long handover is not
;; asked for on every roster push.

(defun zettel-workspace-open-tabs--handed-over (row id ws refused reattached)
  "Take workspace WS's (ref ID, walk ROW) handover refusal REFUSED.
REATTACHED is non-nil when WS was re-attached while the open was in flight:
there is no reattach left to wait for, so it is asked for again at once.

A `not_yet_adopted' NAMING THE DAEMON THAT SERVES WS opens WS there: WS is
re-attached to that daemon (`zettel-workspace-host-view-where-served'), whose
reattach asks for it again on that daemon, or it is asked for there at
once when WS already stands on it.  Its tab opens without waiting for the
handover, and the incumbent's `transferred' push moves it on later."
  (let ((address (zettel-workspace-open-tabs--serving-address refused)))
    (zettel-workspace--info ws "elisp.open-tabs.refused-handover ws={ws} id={id} cause={cause} reattached={reattached} serving={serving}"
                      :ws ws :id id :cause (zettel-workspace-open-tabs--cause-word refused) :reattached (and reattached t) :serving (prin1-to-string address))
    (when row
      (puthash id 'handover zettel-workspace-open-tabs--state)
      (cond
       (reattached (zettel-workspace-open-tabs--ask-again row "reattached-while-asked"))
       (address
        (unless (zettel-workspace-host-view-where-served ws address "open-tabs-not-yet-adopted")
          (zettel-workspace-open-tabs--ask-again row "served-elsewhere")))
       (t (zettel-workspace-open-tabs--say "{ws}: moving to the new daemon; its tab opens once it has." :ws ws))))
    (zettel-workspace-open-tabs--maybe-land-startup)))

(defun zettel-workspace-open-tabs--serving-address (refused)
  "Return the daemon address REFUSED\='s `not_yet_adopted' names, or nil."
  (zettel-workspace-host-serving-address (plist-get (plist-get refused :value) :cause)))

(defun zettel-workspace-open-tabs--serving-conn (ws)
  "Return the connection of the daemon serving WS when it is not the roster's.
A handover\='s incumbent serves WS until the joining daemon adopts it, and
WS\='s open goes there; nil when WS stands on the roster\='s daemon, or on
none."
  (let ((conn (zettel-workspace-host-conn ws))
        (roster (zettel-workspace-open-tabs--conn)))
    (and conn roster
         (zettel-workspace-connect-connection-alive-p conn)
         (not (equal (zettel-workspace-connect-connection-address conn)
                     (zettel-workspace-connect-connection-address roster)))
         conn)))

(defun zettel-workspace-open-tabs--ask-again (row why)
  "Ask again for ROW, held by a handover refusal; WHY is recorded."
  (zettel-workspace--info (plist-get row :name) "elisp.open-tabs.handover-ask-again ws={ws} id={id} why={why}"
                    :ws (plist-get row :name) :id (plist-get row :id) :why why)
  (remhash (plist-get row :id) zettel-workspace-open-tabs--state)
  (zettel-workspace-open-tabs--ask (list row) (zettel-workspace-open-tabs--serving-conn (plist-get row :name))))

(defun zettel-workspace-open-tabs--on-reattached (ws)
  "Workspace WS was re-attached to the daemon that serves it.
Held by a handover refusal, it is asked for again now; with its open in
flight, the refusal that may still come is asked for again on arrival."
  (let* ((row (zettel-workspace-open-tabs--ws-row ws))
         (id (plist-get row :id)))
    (pcase (and row (gethash id zettel-workspace-open-tabs--state))
      ('handover (zettel-workspace-open-tabs--ask-again row "reattached"))
      ('in-flight (puthash id t zettel-workspace-open-tabs--reattached-while-asked)))))

(add-hook 'zettel-workspace-host-reattached-functions #'zettel-workspace-open-tabs--on-reattached)

(defun zettel-workspace-open-tabs--drawn-open-p (name)
  "Return non-nil when workspace NAME's tab is answered open and drawn."
  (and (cl-find-if (lambda (row)
                     (and (equal (plist-get row :name) name)
                          (eq (gethash (plist-get row :id) zettel-workspace-open-tabs--state) 'open)))
                   zettel-workspace-open-tabs--rows)
       (member name (zettel-workspace-roster-drawn-tab-order))
       t))

(defun zettel-workspace-open-tabs--startup-landing ()
  "Return (WS . SOURCE): where the startup lands now, WS nil while it waits.
THE SELECTION BEFORE THE RESTART WINS.  The roster's `current' is the
workspace the user last selected, kept by the daemon across every restart,
so when it names a row of this walk that the bar draws and the daemon has
not refused, the startup waits for that tab (SOURCE `roster') and lands
on nothing else.  Only when the roster names no such row -- no selection
at all, or one that is hidden, refused (a handover included) or gone --
is the first drawn tab answered open taken (SOURCE `first-drawn'), so a
startup still never leaves the frame on no workspace."
  (let* ((id (and zettel-workspace-roster-view
                  (zettel-workspace-roster--current-id zettel-workspace-roster-view)))
         (row (and id (zettel-workspace-open-tabs--row id)))
         (name (and row (plist-get row :name))))
    (if (and row
             (not (plist-get row :collapsed))
             (not (memq (gethash id zettel-workspace-open-tabs--state) '(refused handover)))
             ;; A SELECTED LEAD IS NO DRAWN TAB but is held (B36), so the
             ;; landing takes it as it takes a drawn one.
             (or (plist-get row :untabbed)
                 (member name (zettel-workspace-roster-drawn-tab-order))))
        (cons (and (if (plist-get row :untabbed)
                       (eq (gethash id zettel-workspace-open-tabs--state) 'open)
                     (zettel-workspace-open-tabs--drawn-open-p name))
                   name)
              'roster)
      (cons (cl-find-if #'zettel-workspace-open-tabs--drawn-open-p
                      (zettel-workspace-roster-drawn-tab-order))
            'first-drawn))))

(defun zettel-workspace-open-tabs--maybe-land-startup ()
  "Select the startup's landing (`zettel-workspace-open-tabs--startup-landing').
Only while the startup runs and has not landed yet; the selection is
asked of the daemon like every other switch.  Every answer that can
change the landing calls this: a tab drawn, and a tab answered hidden or
refused, which may have been the one the startup waited for."
  (when (zettel-workspace-open-tabs-choosing-p)
    (pcase-let ((`(,ws . ,source) (zettel-workspace-open-tabs--startup-landing)))
      (if (null ws)
          (zettel-workspace--log zettel-workspace-open-tabs--central
                           "elisp.open-tabs.startup-landing-waits source={source}" :source source)
        (zettel-workspace--info ws "elisp.open-tabs.startup-lands ws={ws} source={source}" :ws ws :source source)
        (setq zettel-workspace-open-tabs--startup-selected ws)
        (zettel-workspace-host-request-switch ws 'startup)))))

(defun zettel-workspace-open-tabs--show (id ws)
  "Draw workspace WS's tab (ref ID), now that it is open.
THE STARTUP LANDS once its landing is drawn
\(`zettel-workspace-open-tabs--maybe-land-startup'): the workspace selected
before the restart, else the first drawn tab, so a startup never shows
no workspace while the rest come up."
  (puthash id 'open zettel-workspace-open-tabs--state)
  (unless zettel-workspace-roster--walking
    (zettel-workspace-roster-refresh-order))
  (zettel-workspace--info ws "elisp.open-tabs.tab-opened ws={ws} id={id} choosing={choosing}"
                    :ws ws :id id :choosing (zettel-workspace-open-tabs-choosing-p))
  (when (zettel-workspace-open-tabs-starting-p)
    (zettel-workspace-startup-reach :first-tab))
  (zettel-workspace-open-tabs--say "{ws}: ready." :ws ws)
  (zettel-workspace-open-tabs--maybe-land-startup)
  ;; The selection may name this workspace, and had no tab to land on.
  (unless zettel-workspace-roster--walking
    (zettel-workspace-roster-apply-current)))

(defun zettel-workspace-open-tabs--say-finished (finished)
  "Say how the startup's FINISHED open went."
  (let ((failed (plist-get finished :failed))
        (total (plist-get finished :total)))
    (if (null failed)
        (zettel-workspace-open-tabs--say "all {total} workspaces ready." :total total)
      (zettel-workspace-open-tabs--say "{ready} of {total} workspaces ready; {failed} could not be opened."
                                 :ready (plist-get finished :ready) :total total
                                 :failed (mapconcat (lambda (f) (plist-get f :name)) failed ", ")))))

(defun zettel-workspace-open-tabs--on-close (ids outcome startup request)
  "The stream of REQUEST, the open of IDS, closed with OUTCOME.
STARTUP marks the first.  Every id it left unanswered is unasked again,
and asked for on the next link-up or roster walk; never at once, so a
daemon that is down is not dialed in a loop.  The one exception is a
stream this editor ended because a page it waited on was dropped
\(`zettel-workspace-open-tabs--page-removed'): its daemon is up, so its owed
are asked for at once."
  (zettel-workspace-open-tabs--forget-page-waits ids request)
  (let ((unanswered (cl-remove-if-not
                     (lambda (id) (eq (gethash id zettel-workspace-open-tabs--state) 'in-flight))
                     ids)))
    (dolist (id unanswered)
      (remhash id zettel-workspace-open-tabs--state)
      (remhash id zettel-workspace-open-tabs--reattached-while-asked))
    (if (and (eq (car outcome) :ended) (null unanswered))
        (zettel-workspace--log zettel-workspace-open-tabs--central "elisp.open-tabs.closed outcome=ended")
      ;; INFO: the open is not lost, only asked for again.
      (zettel-workspace--info zettel-workspace-open-tabs--central
                        "elisp.open-tabs.closed-unanswered outcome={outcome} unanswered={unanswered}"
                        :outcome (prin1-to-string outcome) :unanswered (prin1-to-string unanswered)))
    (when (and startup (zettel-workspace-open-tabs-starting-p))
      (zettel-workspace-open-tabs--end-startup "stream-ended"))
    (when (zettel-workspace-open-tabs--request-page-dropped request)
      (zettel-workspace--info zettel-workspace-open-tabs--central
                        "elisp.open-tabs.ask-again-page-dropped unanswered={unanswered}"
                        :unanswered (prin1-to-string unanswered))
      (zettel-workspace-open-tabs--ask-owed))))

(defun zettel-workspace-open-tabs--end-startup (why)
  "End this process's first open, for WHY, and arm Doom's one-time setup."
  (setq zettel-workspace-open-tabs--startup 'done)
  (zettel-workspace--info zettel-workspace-open-tabs--central "elisp.open-tabs.startup-ended why={why}" :why why)
  (zettel-workspace-roster-apply-current)
  (zettel-workspace-startup-ended)
  (zettel-workspace-startup-first-hooks-arm))

(provide 'zettel-workspace-open-tabs)
;;; open-tabs.el ends here
