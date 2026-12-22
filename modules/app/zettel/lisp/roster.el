;;; roster.el --- the WatchWorkspaceRoster consumer -*- lexical-binding: t; -*-

;;; Commentary:

;; THE ROSTER IS THE ONE SOURCE OF EMACS'S TABS: which workspaces exist,
;; what order they are in, what each one is called, and what colour it
;; paints.  `zettel.v1' WatchWorkspaceRoster is the one GLOBAL stream —
;; it carries no workspace, every client watches the same view, and the
;; daemon's stream order is the only order.  Emacs never builds a roster: its
;; whole contribution to it is two verbs elsewhere (RegisterWorkspace and
;; SelectWorkspace), and everything drawn here is read-only.
;;
;; WHAT THIS FILE OWNS:
;;
;; - the subscription (started on link-up, restarted after a link bounce);
;; - THE STREAMS: each push (`frontend.v1.RosterPush') carries the roster's
;;   three streams -- the workspaces, the Recently Merged summary and the
;;   finished rows -- each absent when it did not change, and
;;   the workspaces stream's ROWS apart from its tree, only the rows that
;;   changed.  The latest snapshot of each is held
;;   (`zettel-workspace-roster--streams'); a subscription's first push is WHOLE
;;   (every stream, every row), a first push missing one is refused, and
;;   every later push is a CHANGE that names the revision it applies to: a
;;   subscription holding another revision opens the stream again;
;; - `zettel-workspace-roster-view', the streams ASSEMBLED into one plist, and
;;   `zettel-workspace-roster-update-functions', run after every accepted push;
;; - THE MERGED PAGES: a merged workspace is in no stream, so a reader that
;;   needs one asks `ListMergedWorkspaces' for every page in one request
;;   (`zettel-workspace-roster-merged-entries-sync',
;;   `zettel-workspace-roster-merged-entries');
;; - TAB RECONCILIATION from the rows' `finished' flag: a row with
;;   `finished = false' has a tab, one with `finished = true' has none, and the
;;   tab order is the roster's walk order strictly (repositories' spaces in
;;   order, each the one tree of its lead's row and the lead's children,
;;   depth-first, then the backlogged rows, then the finished rows).
;;   The task view is IGNORED: it is the same rows regrouped, and drawing
;;   both would double every tab;
;; - TAB IDENTITY IS THE REF ID.  A row whose id matches an existing tab is
;;   the same workspace whatever its name, so a renamed row RENAMES its tab
;;   rather than opening a second one.  Names collide across repos; ids do
;;   not, so a duplicated display name is disambiguated with "·<repo label>";
;; - the R8 CURRENT-CHANGE reaction: a `current' Emacs did not originate is a
;;   tab-switch request (re-selection is idempotent, so no loop forms);
;; - THE FINISH EDGE — a row moving from a RUNNING status to a SETTLED one —
;;   and the two Emacs-local reactions that ride it.  A deferred prompt
;;   (`SPC j RET') is NOT one of them: the daemon holds it and runs it as
;;   its own turn when the running one ends (prompt-queue.el).
;;
;; WHAT THIS FILE DOES NOT OWN: registration (the roster's rows are already
;; registered daemon-side; Register is host.el's verb on Emacs's own
;; worktrees), the paint itself (status.el composes it from the status arm),
;; and the per-workspace host stream (host.el), which this file only asks to
;; start and stop as tabs come and go.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)

(declare-function zettel-workspace--next-log-request-id "core" ())
(declare-function zettel-workspace--with-log-context "core"
                  (workspace request-id function))
(defvar zettel-workspace--global-log-scope)
(defvar zettel-workspace--recency-walk-origin)
(defvar zettel-workspace--panels-arrivals-armed)
(defvar zettel-workspace--log-context-request-id)
(defvar zettel-workspace--log-context-workspace)
(declare-function zettel-workspace--current-ws-p "core" (ws))
(declare-function zettel-workspace-connect-connection-address "connect" (conn))
(declare-function zettel-workspace-stall-culprit-cost "stall-culprit" (fn &rest args))
(declare-function zettel-workspace-rpc-watch-workspace-roster "rpc"
                  (conn on-push on-close &optional on-open))
(declare-function zettel-workspace-connect-stream-cancel "connect" (stream))
(declare-function zettel-workspace-link-live "daemon-link" ())
(declare-function zettel-workspace-link-departing-p "daemon-link" (live &optional ended-planned-on))
(declare-function zettel-workspace--ws-current-name "workspace" ())
(declare-function zettel-workspace--ws-list-names "workspace" ())
(declare-function zettel-workspace--ws-known-p "workspace" (ws))
(declare-function zettel-workspace--ws-tombstoned-p "workspace" (ws))
(declare-function zettel-workspace--ws-forget "workspace" (ws))
(declare-function zettel-workspace--ws-live-p "workspace" (ws))
(declare-function zettel-workspace--live-ws-names "workspace" ())
(declare-function zettel-workspace--ws-get "workspace" (ws key))
(declare-function zettel-workspace--ws-put "workspace" (ws key val))
(declare-function zettel-workspace--ws-create "workspace" (ws &optional project-dir))
(declare-function zettel-workspace--ws-del "workspace" (ws))
(declare-function zettel-workspace--ws-revive "workspace" (ws))
(declare-function zettel-workspace--ws-land-then-kill "workspace" (ws))
(declare-function zettel-workspace--ws-rename-state "workspace" (old new dir))
(declare-function zettel-workspace--ws-move-dir "workspace" (ws new-dir))
(declare-function zettel-workspace--ws-rename-persp "workspace" (old new))
(declare-function zettel-workspace--ws-switch "workspace" (ws &rest args))
(declare-function zettel-workspace--when-minibuffer-free "workspace" (scope label key fn))
(declare-function zettel-workspace--ws-by-ref-id "workspace" (id))
(declare-function zettel-workspace--ws-ref-id-table "workspace" ())
(declare-function zettel-workspace--ws-log-name "workspace" (ws))
(declare-function zettel-workspace--refresh-magit-status-for-dir "session" (dir &optional ws))
;; W2-A's names (host.el, daemon-link.el).  Declared, never defined here.
(declare-function zettel-workspace--panels-open-on-arrival "panels" (ws id))
(declare-function zettel-workspace--panels-arm-arrivals "panels" ())
(declare-function zettel-workspace-host-subscribe "host" (conn ws ref))
(declare-function zettel-workspace-host-rename "host" (old new))
(declare-function zettel-workspace-host-take-ref "host" (ws ref))
(declare-function zettel-workspace--frontend-rename-webview "frontend" (ws))
(declare-function zettel-workspace-frontend-follow-dir-move "frontend" (ws))
(declare-function zettel-workspace-host--apply-naming "host" (ws))
(declare-function zettel-workspace-link-primary "daemon-link" ())
(defvar zettel-workspace-host-reselect-pending)
(defvar zettel-workspace-link-up-functions)
(defvar zettel-workspace-link-promote-functions)
(defvar zettel-workspace-link-down-functions)

;;;; ---- The view ---------------------------------------------------------

(declare-function zettel-workspace-open-tabs-holds-p "open-tabs" (id))
(declare-function zettel-workspace-rpc-list-merged-workspaces "rpc"
                  (conn request &key on-response on-failure timeout))
(declare-function zettel-workspace-rpc-list-merged-workspaces-sync "rpc"
                  (conn request &optional timeout))
(declare-function zettel-workspace-open-tabs-reconcile "open-tabs" (rows))
(declare-function zettel-workspace-open-tabs-forget "open-tabs" (ws))
(declare-function zettel-workspace--force-tab-bar-redraw "status" ())

(defvar zettel-workspace-roster-landing-under-selection nil
  "The roster='s selected id while a teardown lands the frame off a tab, or nil.
Bound around the landing of `zettel-workspace-roster--dismantle-tab' when the
standing view names a selection other than the tab torn down
(`zettel-workspace-roster--selection-beyond').  The landing is only where the
frame waits for that selection='s tab, so the perspective-activation hook
(`zettel-workspace-host--on-workspace-activated') sends no SelectWorkspace for
it.
Reported, the landing overrode the user='s own selection of a folded
workspace: the daemon stamped the landing current, the next push marked the
selected workspace not visible, and the walk tore down the tab just born for
it (2026-12-05, sidebar-spaces-stage-2).")

(defvar zettel-workspace-roster-view nil
  "The last accepted roster, assembled from its streams, or nil before one.
ONE PLIST, so its readers read one roster: the WORKSPACES stream='s keys
(`zettel-workspace-wire-decode-workspace-roster'), plus `:finished' (the
finished
stream), `:recently-merged' (the Recently Merged summary, never a row)
and `:revision', the PUSH='s revision.  A whole push REPLACES this value
outright; a change replaces the streams and rows it carries and keeps the
ones it leaves out, a row change altering the rows it names in place
(`zettel-workspace-roster-apply-push').")

(defconst zettel-workspace-roster-stream-keys
  '(:workspaces :recently-merged :finished)
  "The roster\='s three streams, as `RosterPush' decodes their keys.")

(defvar zettel-workspace-roster--streams nil
  "The latest snapshot of each roster stream, or nil before any push.
A plist `(:stream S :revision R :workspaces W :recently-merged M
:finished C)': S is the subscription the snapshots came
on, and a push on any OTHER subscription is that subscription\='s first,
which must carry every stream (`zettel-workspace-roster-apply-push').  It
mirrors what the daemon holds this Emacs was sent, so it is replaced on
every complete push, also one whose assembled view an invariant then
drops: the next push leaves out exactly the streams it already sent.")

(defvar zettel-workspace-roster-update-functions nil
  "Abnormal hook run with the decoded ROSTER after every accepted push.
Runs AFTER reconciliation, so a handler observing the tabs sees the ones
this push produced.")

(defvar zettel-workspace-roster-status-change-functions nil
  "Abnormal hook run with (WS PREVIOUS CURRENT) per row whose ARM CHANGED.

THE ONE ANNOUNCEMENT THAT A WORKSPACE\='S STATUS CHANGED, whatever caused
it: a prompt the user sent, a frame the shim pushed, a merge, a session
that died.  Emacs learns every status from this one stream, so a reaction
registered here sees every origin without enumerating any of them.

Runs before `zettel-workspace-roster-update-functions\=' and only for rows that
have a tab.  A first sighting is NOT a change (PREVIOUS is never nil).")

(defvar zettel-workspace-roster-viewed-cleared-functions nil
  "Abnormal hook run with WS per row whose VIEWED MARKER WAS CLEARED.

The daemon is the single source of the viewed (partial) mode: it derives
`RosterRowViewed' from the workspace's read-result fact, which a reported
dwell on a turn-end row (done, interrupted or turn-failed) sets and the next
turn resets, and it carries the marker only while the row stands on a
turn-end arm.  This hook fires on the present->absent edge of that marker,
computed against the previous accepted push.  A restated marker is not a
clear, and a first sighting without the marker is not a clear.

Runs before `zettel-workspace-roster-update-functions\=' and only for rows that
have a tab.")

(defvar zettel-workspace-roster-bringup-functions nil
  "Abnormal hook run with (OPENED TOTAL FINISHED) as a reconcile opens tabs.

THE ONLY REPORT OF A WORKSPACE BRING-UP THAT DOES NOT DEPEND ON PAINT.
The pending-open registry (`zettel-workspace-open-progress-opening-workspaces\=')
answers \"which workspace is not PAINTED yet\", and that is the right
answer for an open the user asked for by hand.  It is the wrong one for a
STARTUP: panels park until a workspace is focused, so a cold start that
brings up ten workspaces paints none of them and the painted count never
moves.  The startup phase the user was promised — `loading workspaces
\(n/m\)\' between \"linking\" and \"ready\" — then never appeared at all.

This hook reports the other thing, the one that IS happening: the roster
opening a tab per row it has and this Emacs does not.  OPENED counts the
tabs this reconcile has opened so far, TOTAL the tabs it set out to open
\(rows with no tab yet, counted before the walk\), and FINISHED is nil on
each step and non-nil on the one call that closes the pass.

It fires ONLY for tabs that are actually born, so a steady-state push —
every row already tabbed — publishes nothing and no handler has to filter
one out.")

(defvar zettel-workspace-roster-finish-functions nil
  "Abnormal hook run with WS on the FINISH EDGE — RUNNING to SETTLED.
Fires exactly ONCE per edge: a row already settled that is pushed again
is not an edge, and a permission ask returning to thinking is a move
WITHIN the running set, not out of it.")

(defvar zettel-workspace-roster--stream nil
  "The standing WatchWorkspaceRoster stream, or nil when unsubscribed.")

(defvar zettel-workspace-roster--stream-conn nil
  "The connection the standing roster stream rides, or nil when unsubscribed.
Read when that stream ends PLANNED: a planned end on the connection the
link still names is its daemon leaving, and the roster waits for the
link\='s own edge rather than re-subscribing on it.")

(defvar zettel-workspace-roster--view-stream nil
  "The roster stream that served `zettel-workspace-roster-view', or nil.
A view is the daemon's word only while the stream that served it stands
\(`zettel-workspace-roster--held-revision').  A re-subscription keeps the view
\(blanking the tabs would be worse than a stale paint) but NOT its
authority: its revision and its `current' are the last daemon's, and the
new stream's revisions start afresh.  On 2026-10-20 a rollout's new daemon
pushed a field this Emacs refused, every one of its pushes was dropped,
and the old daemon's view, at a revision past the new daemon's, released
each answered selection at once and moved the frame back to the
workspace the user had just left.")

(defvar zettel-workspace-roster--stream-addresses (make-hash-table :test 'eq :weakness 'key)
  "Roster stream -> the address of the daemon it rides.
Written when the daemon accepts the subscription, and read to say
which daemon\='s roster a tab was opened or torn down by
\(`zettel-workspace-roster--view-address').")

(defvar zettel-workspace-roster--view-address nil
  "The address of the daemon that served `zettel-workspace-roster-view', or nil.
Nil when the stream was never subscribed here, as a batch test\='s is.")

(defvar zettel-workspace-roster--placed nil
  "Where the last reconciled roster placed every row, or nil before the first.
A plist `(:rows ROWS :address A :revision R)': ROWS the roster\='s
`zettel-workspace-roster--placements', A and R the daemon that served it and its
revision.  The next reconcile reads it as the state BEFORE its roster, so a
tab it opens or tears down names the row\='s section and visibility on both
sides and the roster on each side (`zettel-workspace-roster--decision').")

(defvar zettel-workspace-roster--rows-by-id (make-hash-table :test 'equal)
  "Ref id -> the decoded `RosterRow' the last accepted push carried.
status.el reads a workspace's paint out of this table, so it is indexed
from EVERY row ((finished ones included)): a finished row has no tab, but a
caller that names it still deserves the daemon's answer rather than a
guess.")

(defvar zettel-workspace-roster--status-by-id (make-hash-table :test 'equal)
  "Ref id -> the status arm keyword of the PREVIOUS accepted push.
The finish edge is a comparison against this table, which is why it is
updated only after the edges of a push have been computed.")

(defvar zettel-workspace-roster--viewed-by-id (make-hash-table :test 'equal)
  "Ref id -> non-nil when the PREVIOUS accepted push carried the viewed marker.
The viewed-cleared edge is a comparison against this table, so it is
replaced only after that edge has been computed.")

(defvar zettel-workspace-roster--walked nil
  "The last reconcile's tabs in walk order, as `(NAME . REF-ID)' pairs.
The tab order is these less the tabs still held for their open (open-tabs.el).")

(defvar zettel-workspace-roster--walked-hidden nil
  "The last reconcile's collapsed-repository tab names.")

(defvar zettel-workspace-roster--reconciled nil
  "The inputs of the last full reconcile walk, as `(DESIRED . LISTED-OPEN)'.
DESIRED is the walk's desired rows, LISTED-OPEN the sorted ids the roster
listed open.  A push whose inputs are these, while every tab they want
stands under its name and no roster-owned tab is owed a teardown, changes
nothing the walk would do, so the walk is skipped
(`zettel-workspace-roster--walk-unchanged-p').")

(defvar zettel-workspace-roster--tab-order nil
  "Workspace names in roster walk order — every workspace with a tab.
No local ordering exists: the resolver orders the roster (priority
included) and the tab bar follows it.  The bar DRAWS the subset
`zettel-workspace-roster-drawn-tab-order' answers.")

(defvar zettel-workspace-roster--tab-numbers nil
  "The last reconcile's numbered tabs, as `(NAME . NUMBER)' pairs in walk order.
THE DAEMON NUMBERS EVERY TAB (`frontend.v1.RosterOpenRowTab.numbered'), and
the sidebar paints the same number beside the row, so the bar's numbers and
its slot gestures read this rather than counting the tabs Emacs draws: a
tab held for its open (open-tabs.el) leaves a gap instead of shifting every
tab after it onto a number the sidebar gives another workspace.  A folded,
backlogged, thread or unnumbered tab has no number and no pair.")

(defvar zettel-workspace-roster--unnumbered-tabs nil
  "The last reconcile's UNNUMBERED tabs' names, in walk order.
While the number keys are narrowed to a space, the daemon numbers only its
members (`frontend.v1.RosterOpenRowTab.unnumbered'): every other drawn row
keeps its tab ON THE BAR (ruling B24) and carries no number, so no
`M-<number>' reaches it.  The bar reads this to draw such a tab without a
number, where a drawn tab neither here nor in
`zettel-workspace-roster--tab-numbers' is an error.")

(defvar zettel-workspace-roster--hidden-tabs nil
  "Tab names whose repository the daemon holds COLLAPSED, or that are HIDDEN.
They keep their tabs (their sessions are untouched) and are off the
bar's drawing, numbering and navigation.  Set by the reconcile pass from
the same push as `zettel-workspace-roster--tab-order'.")

;;;; ---- The status vocabulary --------------------------------------------

(defconst zettel-workspace-roster-running-statuses
  '(:submitting :awaiting-response :thinking :vendor-silent :clearing
    :compacting :permission :question :waiting)
  "The RUNNING half of the finish edge — the agent holds the turn.
A permission or question gate is RUNNING: the turn has not ended, it is
waiting on the user, so permission -> thinking is a move within this set
and no finish edge at all.  So is any other wait on the user (`waiting').")

(defconst zettel-workspace-roster-settled-statuses
  '(:ready :done :interrupted :turn-failed :vendor-blocked :turn-died :idle-async)
  "The SETTLED half of the finish edge — the foreground turn has ended.
`turn-failed' is settled: a turn that FAILED has ended as surely as one
that finished or was stopped.  So are `vendor-blocked' and `turn-died',
the faults a failed turn now stands as until the next one (owner ruling,
2026-10-06): the turn they report has ended.
`idle-async' is settled deliberately: no FOREGROUND turn is running, and
detached work is work the user may talk over.")

;;;; ---- Reading a row ----------------------------------------------------

(defun zettel-workspace-roster-row-ref (row)
  "Return ROW's `WorkspaceRef' plist.
The contract nests it (`RosterRow.workspace' is a `RosterRowWorkspace',
which carries the ref), and the decode preserves that nesting, so the
reach-through lives here once instead of at every reader."
  (plist-get (plist-get row :workspace) :workspace))

(defun zettel-workspace-roster-row-id (row)
  "Return ROW's workspace id — the opaque, byte-wise-compared identity."
  (plist-get (zettel-workspace-roster-row-ref row) :id))

(defun zettel-workspace-roster-row-name (row)
  "Return ROW's display name text.  Never an identity."
  (plist-get (plist-get row :name) :text))

(defun zettel-workspace-roster-row-status (row)
  "Return ROW's status arm keyword — the set arm IS the status.
It is the arm ROW is DRAWN with, its tab, mark and color alike: the daemon
has already applied the vendor-wait hold, drawing a wait on the vendor
younger than the hold `:thinking\=' and republishing the row with its own
`:submitting\=' or `:awaiting-response\=' arm when the hold ends, so Emacs
maps nothing."
  (plist-get (plist-get row :status) :arm))

(defun zettel-workspace-roster-row-availability (row)
  "Return ROW's availability arm keyword.
One of `:pending', `:available' or `:unavailable'.  The daemon resolves
it from the workspace's shim link; a tab is opened for the row only once
it leaves `:pending'."
  (plist-get (plist-get row :availability) :arm))

(defun zettel-workspace-roster-row-visible-p (row)
  "Return non-nil when this editor holds ROW\='s workspace open.
THE DAEMON DECIDES IT (frontend.v1.RosterRowVisibility,
`wsm.Workspace.Visibility'): ROW is visible or the selection.  Emacs holds a
perspective, a composer, a host stream and a page for exactly these rows,
and works out nothing of its own (owner ruling, 2026-11-21).  ROW is a
workspace row or a thread row: both carry the one visibility."
  (not (eq (plist-get row :visibility) :not-visible)))

(defun zettel-workspace-roster-row-finished-p (row)
  "Return non-nil when ROW is CLOSED: no tab, whatever its lifecycle."
  (eq (plist-get (plist-get row :finished) :finished) t))

(defun zettel-workspace-roster-row-finished-by-user-at (row)
  "Return the epoch-ms instant the USER closed ROW, or nil.
Nil for an open row, for one the daemon, an agent or a merge finished, and
for a finish that predates the daemon's record (`RosterRowFinish')."
  (and (eq (zettel-workspace-roster-row-finished-by row) :user)
       (zettel-workspace-roster-row-finished-at row)))

(defun zettel-workspace-roster-row-finished-at (row)
  "Return the epoch-ms instant ROW was closed, by any cause, or nil.
Nil for an open row and for a finish that predates the daemon's record
\(`RosterRowFinish')."
  (plist-get (plist-get row :finish) :at-ms))

(defun zettel-workspace-roster-row-finished-by (row)
  "Return who closed ROW: `:user', `:agent', `:merge' or `:daemon', or nil.
Nil for an open row and for a finish that predates the daemon's record."
  (plist-get (plist-get (plist-get row :finish) :by) :arm))

(defun zettel-workspace-roster-row-merged-at (row)
  "Return the epoch-ms instant ROW's merge landed, or nil.
The when-column's `merged' arm carries it, and MERGED WINS that column's
precedence, so every merged row states it."
  (let ((when-column (plist-get row :when)))
    (and (eq (plist-get when-column :arm) :merged)
         (plist-get (plist-get when-column :value) :at-ms))))

(defun zettel-workspace-roster-row-instant-ms (row field)
  "Return the epoch ms of ROW's instant FIELD, or nil.
FIELD is the row key of one of the row's instants (`:last-selected',
`:last-turn-ended', `:last-turn-boundary', `:last-updated'), each
decoded to `(:at-ms MS)' by the one instant decoder.  nil when ROW is
nil or does not carry FIELD.  The one reader every instant accessor
goes through."
  (plist-get (plist-get row field) :at-ms))

(defun zettel-workspace-roster-row-commit-count (row)
  "Return how many commits ROW's branch holds past its merge-base, or nil.
Nil when the daemon has no count to state; zero is a real count."
  (plist-get (plist-get (plist-get row :detail) :commits) :count))

(defun zettel-workspace-roster-row-summary (row)
  "Return ROW's summary text, or nil when the daemon states none.
The workspace's generated summary (`RosterRowDetailSummary'), the same
text the topbar draws over the workspace's name."
  (plist-get (plist-get (plist-get row :detail) :summary) :text))

(defun zettel-workspace-roster-row-repository-name (row)
  "Return the name of ROW's repository, or nil when the daemon states none.
`frontend.v1.RosterRow.repository', on every list's rows: a hidden, merged
or finished row sits in no repository space, and an open child may be of
another repository than the space it is drawn in, so the row's own field
is the one answer.  Nil when ROW is nil or its repository is unregistered."
  (plist-get (plist-get row :repository) :name))

(defun zettel-workspace-roster-row-attention-p (row)
  "Return non-nil when ROW carries the attention marker."
  (and (plist-get row :attention) t))

(defun zettel-workspace-roster-row-name-prefix (row)
  "Return the marks ROW's name wears before it, or nil when it wears none.
A decoded `WorkspaceNamePrefix' (`:priority LEVEL'), drawn by
`zettel-workspace-name-prefix-string'."
  (plist-get (plist-get row :name) :prefix))

(defun zettel-workspace-roster-row-viewed-p (row)
  "Return non-nil when ROW carries the viewed (partial) marker."
  (and (plist-get row :viewed) t))

(defun zettel-workspace-roster-viewed-for-ws (ws)
  "Return the viewed marker of WS's current roster row, or nil.
Nil before any push has carried a row for WS.  This is the ONLY input to
the tab-bar's partial/full decision: the daemon owns the mode."
  (zettel-workspace-roster--for-ws ws (lambda (row) (plist-get row :viewed))))

(defun zettel-workspace-roster-row-idle-async-unread (row)
  "Return the turn end ROW\='s unread-turn-end marker names, or nil.
One of `:done', `:interrupted' or `:turn-failed' while ROW is
`idle_async' over an unread result (`RosterRowIdleAsyncUnread'), nil
when it carries no marker."
  (plist-get row :idle-async-unread))

(defun zettel-workspace-roster-idle-async-unread-for-ws (ws)
  "Return the unread turn end under WS\='s `idle_async' roster row, or nil.
Nil before any push has carried a row for WS, and while the row carries
no unread-turn-end marker.  The tab bar draws WS\='s tab name in that
turn end\='s color from it
\(`zettel-workspace--tab-name-state')."
  (zettel-workspace-roster--for-ws ws #'zettel-workspace-roster-row-idle-async-unread))

(defun zettel-workspace-roster-row-one-shot (row)
  "Return non-nil when ROW carries the one-shot mark (`RosterRowOneShot').
The mark is presence alone: the workspace was created as a one-shot."
  (plist-get row :one-shot))

(defun zettel-workspace-roster-one-shot-for-ws (ws)
  "Return non-nil when WS's current roster row is a one-shot's.
Nil before any push has carried a row for WS, and for a workspace that is
not a one-shot.  The tab bar draws its glyph from it while the one-shot
works \(`zettel-workspace-status-tab-glyph')."
  (zettel-workspace-roster--for-ws ws #'zettel-workspace-roster-row-one-shot))

;;;; ---- The walk ---------------------------------------------------------

(defun zettel-workspace-roster--walk-rows (rows label section acc collapsed)
  "Walk the list rows ROWS depth-first under LABEL, pushing entries onto ACC.
ROWS are one list's own row type (`RosterOpenRow', `RosterBacklogRow',
`RosterMergedRow', `RosterFinishedRow'), each a plist carrying the shared
`:row' and, for the lists that nest, its family
(`zettel-workspace-roster-row-kin').
Each entry is `(:row ROW :label LABEL :section SECTION :collapsed C
:untabbed U :tab TAB :space SPACE)'.
SECTION names which list the row sits in -- `:repository' (the Open
section), `:backlog', `:merged' or `:finished' -- so a reader that treats them
differently asks the walk rather than re-deriving membership from a row's
own fields.  COLLAPSED is called with each list row and answers whether its
workspace is folded off the bar's drawing, numbering and navigation.
UNTABBED is whether an open row is a space's header whose lead takes no tab
(`zettel-workspace-roster--open-row-untabbed-p'), nil in the other lists.  TAB
is an
open row's own tab, nil in the other lists.  SPACE is the space an open
row's workspace leads (`frontend.v1.RosterOpenRow.space'), nil for every
other row: a reader that draws a lead as its space reads it here.  A row
precedes its children, which is the render order the contract's nesting
states."
  (dolist (wrapped rows)
    (push (list :row (plist-get wrapped :row) :label label :section section
                :collapsed (funcall collapsed wrapped)
                :untabbed (and (eq section :repository) (zettel-workspace-roster--open-row-untabbed-p wrapped))
                :tab (plist-get wrapped :tab)
                :space (plist-get wrapped :space))
          (car acc))
    (zettel-workspace-roster--walk-rows (zettel-workspace-roster-row-kin wrapped) label section acc collapsed))
  acc)

(defun zettel-workspace-roster-row-kin (wrapped)
  "Return the list row WRAPPED's nested rows, in drawn order.
Its `:children' first, then, for an open row, every repository block's
`:rows', block by block (`frontend.v1.RosterOpenRow.repository_blocks'):
the order the sidebar draws them and the tab bar walks them.  A reader that
took only `:children' would miss every child of another repository."
  (append (plist-get wrapped :children)
          (mapcan (lambda (block) (copy-sequence (plist-get block :rows)))
                  (plist-get wrapped :repository-blocks))))

(defun zettel-workspace-roster-flatten (rows)
  "Return the shared rows of the list rows ROWS and their families, depth-first.
ROWS are one list's own row type (`zettel-workspace-roster--walk-rows'); the
answer is the `RosterRow's they carry, each before its family."
  (let ((acc (list nil)))
    (zettel-workspace-roster--walk-rows rows nil nil acc #'ignore)
    (mapcar (lambda (entry) (plist-get entry :row)) (nreverse (car acc)))))

(defconst zettel-workspace-roster--space-scope
  '(:zettel-workspace-central "the Open section's spaces span every repository")
  "The log scope of the space readers\=' records.")

(defun zettel-workspace-roster-spaces (&optional roster)
  "Return ROSTER's repository spaces, in the resolver's order.
Each is the repository's LEAD, an open row (`frontend.v1.RosterOpenRow')
whose `:space' is the repository's and whose kin are the repository's
members: every subsection, the one-shots space and the merge queue's lead
are rows beneath it.  THE WHOLE OPEN SECTION IS THIS ONE TREE.  ROSTER
defaults to `zettel-workspace-roster-view'."
  (plist-get (plist-get (or roster zettel-workspace-roster-view) :repository) :spaces))

(defun zettel-workspace-roster-space-name (open)
  "Return the drawn name of the space open row OPEN leads, or nil.
Nil for an ordinary row, which leads no space (`:space' unset)."
  (plist-get (plist-get (plist-get open :space) :name) :text))

(defun zettel-workspace-roster-space-repository (lead)
  "Return the `RepositoryRef' of the repository open row LEAD leads.
The repository's identity is its space's key
\(`frontend.v1.RosterOpenRowSpaceRepository.key'), the join token a verb
echoes back.  LEAD must lead a repository's space: every element of
`zettel-workspace-roster-spaces' does, and anything else is an invariant
violation, recorded and signalled, never answered as no repository."
  (let ((kind (plist-get (plist-get lead :space) :kind)))
    (unless (eq (plist-get kind :arm) :repository)
      (let ((id (zettel-workspace-roster-row-id (plist-get lead :row)))
            (arm (plist-get kind :arm)))
        (zettel-workspace--error zettel-workspace-roster--space-scope
                           "elisp.roster.space-not-a-repository: id={id} kind={kind}"
                           :id id :kind arm)
        (error "zettel: open row %s leads no repository's space (kind %S)" id arm)))
    (plist-get (plist-get (plist-get kind :value) :key) :repository)))

(defun zettel-workspace-roster-tab-number (tab)
  "Return the number open row TAB is drawn at, or nil.
Nil for a folded tab and for an untabbed one (a space's header whose lead
takes no tab): neither is drawn on the bar, so neither takes a number.  Nil
too for an unnumbered tab: it is drawn, outside the space the number keys
are narrowed to, and takes no number."
  (let ((arm (plist-get tab :tab)))
    (when (eq (plist-get arm :arm) :numbered)
      (plist-get (plist-get arm :value) :number))))

(defun zettel-workspace-roster-tab-unnumbered-p (tab)
  "Return non-nil when open row TAB is drawn on the bar with no number.
The keys are narrowed to a space TAB's row is outside of
\(`frontend.v1.RosterOpenRowTab.unnumbered')."
  (eq (plist-get (plist-get tab :tab) :arm) :unnumbered))

(defun zettel-workspace-roster--open-row-folded-p (open)
  "Return non-nil when open row OPEN is folded off the bar.
THE DAEMON DECIDES IT (`frontend.v1.RosterOpenRow.tab'): a collapsed
space's rows carry a folded tab, off the bar's drawing, numbering and
navigation; it never leaves the walk, so the recency walk and the selection
still reach it.  A space's header whose lead takes no tab is NOT folded
\(`zettel-workspace-roster--open-row-untabbed-p'): it is no tab to fold, and the
editor holds its page while the daemon draws it as the selection.  A
numbered tab and an unnumbered one (a row outside the space the number keys
are narrowed to, ruling B24) are both ON the bar.

An arm this editor does not know is an invariant violation, recorded and
signalled: the wire decode refuses one, so a row carrying one was built
past it, and guessing its place on the bar would draw a lie."
  (let ((arm (plist-get (plist-get (plist-get open :tab) :tab) :arm)))
    (pcase arm
      ((or :numbered :unnumbered :untabbed) nil)
      (:folded t)
      (_
       (let ((id (zettel-workspace-roster-row-id (plist-get open :row))))
         (zettel-workspace--error zettel-workspace-roster--space-scope
                            "elisp.roster.unknown-tab-arm: id={id} arm={arm}"
                            :id id :arm (prin1-to-string arm))
         (error "zettel: open row %s carries an unknown tab arm %S" id arm))))))

(defun zettel-workspace-roster--open-row-untabbed-p (open)
  "Return non-nil when open row OPEN is a space's header whose lead takes no tab.
A LEAD TAKES NO TAB (B36 of docs/PLAN-sidebar-spaces-and-leads.md;
`frontend.v1.RosterOpenRowTabUntabbed'): the bar never draws it and it
takes no number, but it is no folded tab either.  While the daemon draws it
visible (it is the selection) the editor holds its page as it holds a
thread's, hidden from the bar (`zettel-workspace-roster-reconcile'); once it is
not, it leaves the held rows and its page goes with them."
  (eq (plist-get (plist-get (plist-get open :tab) :tab) :arm) :untabbed))

(defun zettel-workspace-roster-walk (roster)
  "Return ROSTER's rows in tab order, as `zettel-workspace-roster--walk-rows'
entries.
THE ROSTER IS ONE LISTING (`frontend.v1.WorkspaceRoster'): every workspace
sits in exactly one list.  The Open section first -- the repositories'
spaces in the resolver's order (`zettel-workspace-roster-spaces'), each its
lead's row and then the lead's kin depth-first, every row labelled with its
repository's space name, each open row's `:collapsed' read off its own tab
(`zettel-workspace-roster--open-row-folded-p') -- then the backlog's rows, then
the
closed stream's rows.

THE OPEN SECTION IS THE TAB BAR, so its walk is the bar's order and its
numbers are the bar's (`zettel-workspace-roster--misnumbered').  A BACKLOGGED
WORKSPACE IS WALKED AS A FOLDED ONE IS: it keeps an undrawn tab (its session
is untouched, so its perspective stays), `:collapsed' taking it off the
bar's drawing, numbering and navigation by the one hiding machinery there
is.  Finished rows have no tab; they are walked for the readers that reach
every workspace (the switcher, the log retention).

A MERGED WORKSPACE IS IN NO STREAM, so the walk holds none: a reader that
needs merged rows pages them (`zettel-workspace-roster-merged-entries-sync')."
  (let ((acc (list nil)))
    (dolist (lead (zettel-workspace-roster-spaces roster))
      (zettel-workspace-roster--walk-rows
       (list lead)
       (zettel-workspace-roster-space-name lead)
       :repository
       acc
       #'zettel-workspace-roster--open-row-folded-p))
    (let ((backlog (plist-get roster :backlog)))
      (zettel-workspace-roster--walk-rows
       (plist-get (plist-get backlog :backlog-rows) :rows)
       (plist-get (plist-get (plist-get backlog :header) :label) :text)
       :backlog
       acc
       (lambda (_) t)))
    (zettel-workspace-roster--walk-rows
     (plist-get (plist-get roster :finished) :rows) nil :finished acc (lambda (_) t))
    (nreverse (car acc))))

(defun zettel-workspace-roster--space-holds-id-p (lead id)
  "Return non-nil when repository LEAD's tree holds the workspace ID.
The lead's own row included: a repository's lead is in its repository."
  (seq-some (lambda (row) (equal (zettel-workspace-roster-row-id row) id))
            (zettel-workspace-roster-flatten (list lead))))

(defun zettel-workspace-roster-repository-of (id &optional roster)
  "Return the `RepositoryRef' of the repository space holding workspace ID, or nil.
ROSTER defaults to `zettel-workspace-roster-view'.  The repository is the
SPACE'S
OWN key (`zettel-workspace-roster-space-repository'), never anything derived
from a row: the spaces are the repository grouping, and the key is the
imported join token a verb echoes back.  Nil when no space holds ID --
including before the first push, when Emacs holds no roster at all."
  (let ((found nil))
    (dolist (lead (zettel-workspace-roster-spaces roster))
      (when (and (null found) (zettel-workspace-roster--space-holds-id-p lead id))
        (setq found (zettel-workspace-roster-space-repository lead))))
    found))

(defun zettel-workspace-roster-ws-repository (ws)
  "Return the `RepositoryRef' of the repository holding workspace WS, or nil.
WS's daemon ref names the row, and `zettel-workspace-roster-repository-of'
the repository space holding it: the ONE lookup every \"this workspace's
repository\" reader in Emacs shares.  Nil when WS is nil or no workspace
\(a persp-mode placeholder), or when no space holds it yet."
  (let ((id (and ws (plist-get (zettel-workspace--ws-get ws :ref) :id))))
    (and id (zettel-workspace-roster-repository-of id))))

(defun zettel-workspace-roster-ws-repository-lead (ws)
  "Return the `WorkspaceRef' of the lead of WS's repository, or nil.
The lead is the open row leading that repository's space
(`zettel-workspace-roster-spaces'), the one
`zettel-workspace-roster-repository-of'
finds WS under.  Nil when WS is nil or no workspace, or when no space holds
it yet."
  (let ((id (and ws (plist-get (zettel-workspace--ws-get ws :ref) :id)))
        (found nil))
    (when id
      (dolist (lead (zettel-workspace-roster-spaces))
        (when (and (null found) (zettel-workspace-roster--space-holds-id-p lead id))
          (setq found (zettel-workspace-roster-row-ref (plist-get lead :row))))))
    found))

;;;; ---- The merged pages ------------------------------------------------
;;
;; A MERGED WORKSPACE IS IN NO STREAM (`frontend.v1.RosterPush'): it is
;; finished, and the roster carries only the Recently Merged summary.  A
;; reader that needs merged workspaces -- the switcher, a name lookup, the
;; log retention -- asks `ListMergedWorkspaces' across every repository,
;; most recently merged first, for EVERY PAGE IT NEEDS IN ONE REQUEST (the
;; request's reach).  The daemon answers the whole reach from one merged
;; set, so no read can straddle a change of the set: a walk of one request
;; per page could, and a bulk purge moving the set several times a second
;; failed every walk that insisted on one set (2026-12-17).

(define-error 'zettel-workspace-roster-merged-error
  "zettel: the merged workspaces could not be listed")

(defconst zettel-workspace-roster-merged-page-size 10
  "How many merged workspaces one `ListMergedWorkspaces' page holds.
Fixed by the daemon (endpoint_list_merged_workspaces.proto).")

(defconst zettel-workspace-roster--merged-scope
  '(:zettel-workspace-central "the merged workspaces span every repository")
  "The log scope of the merged pages\=' records.")

(defun zettel-workspace-roster--merged-request (max-pages)
  "Return the `ListMergedWorkspacesRequest' reaching MAX-PAGES of every repository.
From page 0, MAX-PAGES pages, or every page to the last when MAX-PAGES is
nil: one request, answered from one merged set."
  (list :repository nil :order '(:arm :most-recently-merged :value nil) :page 0
        :reach (if max-pages
                   (list :arm :pages :value max-pages)
                 '(:arm :to-last :value nil))))

(defun zettel-workspace-roster--merged-fail (fmt &rest args)
  "Record the failure of the merged read at ERROR and signal it.
FMT and ARGS say why.  The record names the page the read starts at, 0;
the signal carries the same page and sentence, so a caller surfaces the
very cause the log holds."
  (let ((cause (apply #'format fmt args)))
    (zettel-workspace--error zettel-workspace-roster--merged-scope
                       "elisp.roster.merged-page-failed: page={page} cause={cause}" :page 0 :cause cause)
    (signal 'zettel-workspace-roster-merged-error (list 0 cause))))

(defun zettel-workspace-roster--merged-page (response)
  "Read RESPONSE, a decoded `ListMergedWorkspacesResponse'.
Answers `(TOKEN ROWS)': TOKEN the merged set\='s revision, ROWS every row
the request reached, in order.  The daemon\='s error arm is a failure
\(`zettel-workspace-roster--merged-fail'): `not_ready' is no empty list, and an
empty list would claim no merges."
  (pcase response
    (`(:arm :success :value ,success)
     (let ((extent (plist-get success :extent)))
       (list (plist-get (plist-get success :revision) :revision)
             (mapcar (lambda (merged) (plist-get merged :row))
                     (plist-get (plist-get (plist-get extent :value) :rows) :rows)))))
    (`(:arm :error :value ,error)
     (zettel-workspace-roster--merged-fail
      "error-arm %S" (plist-get (plist-get error :cause) :arm)))
    (_ (zettel-workspace-roster--merged-fail "unknown answer %S" response))))

(defun zettel-workspace-roster--merged-ids-in-view ()
  "Return a hash of the ref ids the streams\=' walk holds, for the dedupe.
A page is resolved from the daemon\='s set as of its answer and the view
as of its last push, so a workspace may stand in both while a push is in
flight; the stream\='s row wins, as open beats merged."
  (let ((ids (make-hash-table :test 'equal)))
    (when zettel-workspace-roster-view
      (dolist (entry (zettel-workspace-roster-walk zettel-workspace-roster-view))
        (puthash (zettel-workspace-roster-row-id (plist-get entry :row)) t ids)))
    ids))

(defun zettel-workspace-roster--merged-label ()
  "Return the Recently Merged band\='s drawn label, or nil before a push."
  (plist-get (plist-get (plist-get (plist-get zettel-workspace-roster-view :recently-merged)
                                   :header)
                        :label)
             :text))

(defun zettel-workspace-roster--merged-entries-of (rows)
  "Return merged ROWS as walk entries, less those the streams hold.
Each is `(:row ROW :label L :section :merged :collapsed nil :tab nil)',
the shape `zettel-workspace-roster-walk' answers, so a reader treats a paged
merged row as it treated a walked one."
  (let ((ids (zettel-workspace-roster--merged-ids-in-view))
        (label (zettel-workspace-roster--merged-label)))
    (delq nil
          (mapcar (lambda (row)
                    (unless (gethash (zettel-workspace-roster-row-id row) ids)
                      (list :row row :label label :section :merged
                            :collapsed nil :tab nil)))
                  rows))))

(defun zettel-workspace-roster--merged-listed (read max-pages)
  "Return READ, `zettel-workspace-roster--merged-page''s answer, as walk entries.
Records the listing, its MAX-PAGES and its set\='s token, at DEBUG."
  (let ((entries (zettel-workspace-roster--merged-entries-of (nth 1 read))))
    (zettel-workspace--log zettel-workspace-roster--merged-scope
                     "elisp.roster.merged-listed: rows={rows} entries={entries} max-pages={max_pages} revision={revision}"
                     :rows (length (nth 1 read)) :entries (length entries)
                     :max_pages (prin1-to-string max-pages) :revision (nth 0 read))
    entries))

(defun zettel-workspace-roster-merged-entries-sync (conn &optional max-pages)
  "Return the merged workspaces as walk entries, most recently merged first.
Asks `ListMergedWorkspaces' on CONN across every repository for MAX-PAGES
pages (nil: every page), in one request answered from one merged set,
BLOCKING the caller: for a command the user is waiting on.  A workspace
the streams hold is left out (`zettel-workspace-roster--merged-entries-of').

Every failure -- the transport, an undecodable answer, or the daemon\='s
error arm -- is recorded at ERROR and SIGNALLED as
`zettel-workspace-roster-merged-error': a list nobody could read is never
offered as the list."
  (let ((response
         (condition-case err
             (zettel-workspace-rpc-list-merged-workspaces-sync
              conn (zettel-workspace-roster--merged-request max-pages))
           ((zettel-workspace-connect-error zettel-workspace-wire-error)
            (zettel-workspace-roster--merged-fail "%s %S" (car err) (cdr err))))))
    (zettel-workspace-roster--merged-listed (zettel-workspace-roster--merged-page response) max-pages)))

(defun zettel-workspace-roster-merged-entries (conn on-entries on-failure)
  "Ask for every merged workspace on CONN asynchronously, as walk entries.
ON-ENTRIES receives the entries `zettel-workspace-roster-merged-entries-sync'
would answer for every page; ON-FAILURE receives the failure\='s signal
data (`zettel-workspace-roster-merged-error''s `(PAGE CAUSE)'), which was
recorded at ERROR first.  Exactly one of them is called.  Nothing blocks:
for a reader running off a push, where a blocking read would stall the
editor."
  (cl-flet ((fail (fmt &rest args)
              (condition-case err
                  (apply #'zettel-workspace-roster--merged-fail fmt args)
                (zettel-workspace-roster-merged-error (funcall on-failure (cdr err))))))
    (zettel-workspace-rpc-list-merged-workspaces
     conn (zettel-workspace-roster--merged-request nil)
     :on-response
     (lambda (response)
       (let ((read (condition-case err
                       (zettel-workspace-roster--merged-page response)
                     (zettel-workspace-roster-merged-error
                      (funcall on-failure (cdr err))
                      nil))))
         (when read
           (funcall on-entries (zettel-workspace-roster--merged-listed read nil)))))
     :on-failure
     (lambda (detail) (fail "transport %S" detail)))))

;;;; ---- Invariants -------------------------------------------------------

(defun zettel-workspace-roster--duplicate-id (entries)
  "Return the first ref id appearing twice in ENTRIES, or nil when unique.
Ids are the tab identity, so a duplicate would make two rows the same
tab: the push is unusable and is dropped rather than half-applied."
  (let ((seen (make-hash-table :test 'equal))
        (dup nil))
    (dolist (entry entries)
      (let ((id (zettel-workspace-roster-row-id (plist-get entry :row))))
        (if (gethash id seen)
            (unless dup (setq dup id))
          (puthash id t seen))))
    dup))

;;;; ---- Names ------------------------------------------------------------

(defun zettel-workspace-roster--tab-name (entry collisions)
  "Return ENTRY's tab name, suffixed when its display name COLLIDES.
COLLISIONS is the set of names carried by more than one open row.  Names
collide across repos and ids do not, so a collision is disambiguated
with the repo label rather than resolved by dropping a tab."
  (let ((name (zettel-workspace-roster-row-name (plist-get entry :row)))
        (label (plist-get entry :label)))
    (if (and (gethash name collisions) (stringp label) (not (string-empty-p label)))
        (concat name "·" label)
      name)))

(defun zettel-workspace-roster--colliding-names (entries)
  "Return a hash of the display names more than one of ENTRIES carries."
  (let ((counts (make-hash-table :test 'equal))
        (collisions (make-hash-table :test 'equal)))
    (dolist (entry entries)
      (let ((name (zettel-workspace-roster-row-name (plist-get entry :row))))
        (puthash name (1+ (gethash name counts 0)) counts)))
    (maphash (lambda (name count) (when (> count 1) (puthash name t collisions)))
             counts)
    collisions))

(defun zettel-workspace-roster--tab-bar-entries (walked)
  "Return the WALKED entries that have a tab, in the tab bar's order.
THE OPEN SECTION IS THE TAB BAR (`zettel-workspace-roster-walk'): every open row
is a tab, drawn at its number or folded, and every backlogged workspace keeps
an undrawn one.  Merged and finished rows have none."
  (seq-filter (lambda (entry) (memq (plist-get entry :section) '(:repository :backlog)))
              walked))

(defun zettel-workspace-roster--derive-open-entries (roster)
  "Return every open workspace ROSTER lists, in the Open section\='s walk order.
The derivation `zettel-workspace-roster-open-entries' documents, walked afresh."
  (let* ((walked (zettel-workspace-roster-walk roster))
         (collisions (zettel-workspace-roster--colliding-names
                      (zettel-workspace-roster--tab-bar-entries walked))))
    (mapcar (lambda (entry)
              (let ((row (plist-get entry :row)))
                (list :name (zettel-workspace-roster--tab-name entry collisions)
                      :ref (zettel-workspace-roster-row-ref row)
                      :row row
                      :folded (plist-get entry :collapsed)
                      :untabbed (plist-get entry :untabbed))))
            (seq-filter (lambda (entry) (eq (plist-get entry :section) :repository))
                        walked))))

(defvar zettel-workspace-roster--open-index nil
  "The open entries of one roster view, and their index by name, or nil.
A plist `(:view VIEW :entries ENTRIES :by-name TABLE)': ENTRIES is
`zettel-workspace-roster--derive-open-entries' of VIEW, and TABLE maps each
entry='s name to the first entry carrying it.  THE INDEX DESCRIBES THE VIEW
IT NAMES, so it is built once per roster push: every full push holds a new
view, which no index names until the first reader builds it
(`zettel-workspace-roster--open-index'), and a push that changes rows of the
held
view in place drops it (`zettel-workspace-roster--apply-rows').  A lookup by
name
is then one hash read, where it used to walk the whole roster: on
2026-11-30 a walk was about 10,000 objects, and the recency order paid one
for every unheld workspace at every comparison of its sort.")

(defun zettel-workspace-roster--open-index ()
  "Return the open-entries index of `zettel-workspace-roster-view', building it
once.
See `zettel-workspace-roster--open-index' for its shape."
  (unless (and zettel-workspace-roster--open-index
               (eq (plist-get zettel-workspace-roster--open-index :view) zettel-workspace-roster-view))
    (let ((entries (zettel-workspace-roster--derive-open-entries zettel-workspace-roster-view)))
      (setq zettel-workspace-roster--open-index
            (list :view zettel-workspace-roster-view :entries entries
                  ;; Reversed, so the first entry carrying a name is kept.
                  :by-name (zettel-workspace-roster--table-by (lambda (entry) (plist-get entry :name))
                                                        (reverse entries))))))
  zettel-workspace-roster--open-index)

(defun zettel-workspace-roster-open-entries (&optional roster)
  "Return every open workspace ROSTER lists, in the Open section='s walk order.
Each is a plist `(:name NAME :ref REF :row ROW)': NAME is the name its tab
has or would have (`zettel-workspace-roster--tab-name', collisions resolved as
the bar resolves them), REF its `WorkspaceRef'.  It holds EVERY row of the
Open section, the ones this editor holds no tab for included: a workspace a
fold hides is not visible and gets no tab
(`zettel-workspace-roster-desired-tabs'),
but the recency walk still reaches it (owner ruling, 2026-11-24).  ROSTER
defaults to `zettel-workspace-roster-view', whose entries the push='s index
holds
(`zettel-workspace-roster--open-index'): the list is shared, so a caller never
changes it."
  (if roster
      (zettel-workspace-roster--derive-open-entries roster)
    (plist-get (zettel-workspace-roster--open-index) :entries)))

;; THE DRAWN ROWS: the one list every walk over the sidebar reads.

(defun zettel-workspace-roster-drawn-rows (&optional roster with-folded)
  "Return the rows the sidebar draws in the shown section, in drawn order.
Each is a plist `(:name NAME :ref REF :row ROW)'.  ROSTER defaults to
`zettel-workspace-roster-view'.  WITH-FOLDED non-nil keeps the rows a collapsed
space folds away: not drawn, but the places a walk standing on one steps
from.  A space\='s lead that takes no tab is drawn, so it is a stop of the
walk (M-{ and M-} select a repository\='s or section\='s header like any
row).  THE ONE LIST the cycle chords walk
\(`zettel-workspace--workspace-cycle'), derived from the roster the daemon pushes
and never from the tabs this editor holds: a row the editor holds no tab for
is drawn, and so is here.

The shown section (`zettel-workspace-roster-shown-section') decides:
 - `:open' (and no section yet): every Open row but those a collapsed
   space folds away, space leads included, in walk order.
 - `:backlog': the Backlog\='s rows, in walk order.
 - `:recently-merged': none.  The roster pushes a merged row as a bare
   ref with no name (`zettel-workspace-roster--section-key-targets'), and a
   walk needs a name to know its place."
  (let ((roster (or roster zettel-workspace-roster-view)))
    (pcase (zettel-workspace-roster-shown-section roster)
      ((or :open 'nil)
       (if with-folded
           (zettel-workspace-roster-open-entries roster)
         (seq-remove (lambda (entry) (plist-get entry :folded))
                     (zettel-workspace-roster-open-entries roster))))
      (:backlog
       (let* ((walked (zettel-workspace-roster-walk roster))
              (collisions (zettel-workspace-roster--colliding-names
                           (zettel-workspace-roster--tab-bar-entries walked))))
         (mapcar (lambda (entry)
                   (let ((row (plist-get entry :row)))
                     (list :name (zettel-workspace-roster--tab-name entry collisions)
                           :ref (zettel-workspace-roster-row-ref row)
                           :row row)))
                 (seq-filter (lambda (entry) (eq (plist-get entry :section) :backlog)) walked))))
      (_ nil))))

(defun zettel-workspace-roster-open-entry-named (name)
  "Return the open entry (`zettel-workspace-roster-open-entries') named NAME, or
nil.
One read of the push='s index (`zettel-workspace-roster--open-index'); the first
entry carrying NAME, in walk order, when two do."
  (gethash name (plist-get (zettel-workspace-roster--open-index) :by-name)))

(defun zettel-workspace-roster--listed-entries (merged)
  "Return the Open and Backlog workspaces, then MERGED, as named entries.
Each is a plist `(:name NAME :ref REF :row ROW :section SECTION)'.  The Open
section first (`zettel-workspace-roster-open-entries', SECTION `:repository'),
then the Backlog (`:backlog'), then MERGED, walk entries of the merged
workspaces (`:merged').  NAME is the row\='s tab name, the open entries\='
collision rule applied across the other sections too, and a name an earlier
entry already carries is left out, so a NAME stands for exactly one entry."
  (let* ((walked (zettel-workspace-roster-walk zettel-workspace-roster-view))
         (backlog (seq-filter (lambda (entry) (eq (plist-get entry :section) :backlog))
                              walked))
         (collisions (zettel-workspace-roster--colliding-names
                      (append (zettel-workspace-roster--tab-bar-entries walked) merged)))
         (seen (make-hash-table :test 'equal))
         (entries nil))
    (dolist (entry (append
                    (mapcar (lambda (open) (plist-put (copy-sequence open) :section :repository))
                            (zettel-workspace-roster-open-entries))
                    (mapcar (lambda (walked-entry)
                              (let ((row (plist-get walked-entry :row)))
                                (list :name (zettel-workspace-roster--tab-name walked-entry collisions)
                                      :ref (zettel-workspace-roster-row-ref row)
                                      :row row
                                      :section (plist-get walked-entry :section))))
                            (append backlog merged))))
      (unless (gethash (plist-get entry :name) seen)
        (puthash (plist-get entry :name) t seen)
        (push entry entries)))
    (nreverse entries)))

(defun zettel-workspace-roster-unmerged-entries ()
  "Return every workspace that is neither merged nor closed, as entries.
The Open section and the Backlog (`zettel-workspace-roster--listed-entries').  A
merged workspace is listed only by the merged pages and a finished row by
neither section, so no daemon read is needed.  THE ONE LISTING THE RECENCY
WALK (`zettel-workspace--recency-ring') READS."
  (zettel-workspace-roster--listed-entries nil))

(defun zettel-workspace-roster-selectable-entries (conn merged-pages)
  "Return every workspace the daemon still holds and can select, as entries.
`zettel-workspace-roster-unmerged-entries' and then the merged workspaces, paged
on
CONN, at most MERGED-PAGES pages, nil for every page
(`zettel-workspace-roster-merged-entries-sync', which signals a list nobody
could
read).  A finished row is not among them: it is closed.  THE ONE LISTING THE
PREVIOUS-WORKSPACE JUMP (`zettel-workspace-switch-to-previous-workspace') READS."
  (zettel-workspace-roster--listed-entries
   (zettel-workspace-roster-merged-entries-sync conn merged-pages)))

(defun zettel-workspace-roster--misnumbered (entries)
  "Return the first of ENTRIES whose tab number is not its place, or nil.
The daemon numbers the Open section's tabs 1..N in the very walk Emacs
draws them in, so the Nth NUMBERED tab carries N.  Only numbered tabs
count: while the keys are narrowed to a space, its members are numbered
from 1 and every other drawn tab is unnumbered, drawn with no number.
A tab that disagrees means the bar and the sidebar would number one
workspace two ways: the push is unusable and is dropped rather than drawn."
  (let ((next 0))
    (seq-find (lambda (entry)
                (let ((number (zettel-workspace-roster-tab-number (plist-get entry :tab))))
                  (when number
                    (setq next (1+ next))
                    (/= number next))))
              (seq-filter (lambda (entry) (eq (plist-get entry :section) :repository)) entries))))

(defun zettel-workspace-roster-desired-tabs (roster)
  "Return the tabs ROSTER asks for, in order: plists `(:id :name :ref)'.
The Open section's walk is the order, and THE VISIBILITY IS THE
MEMBERSHIP (`zettel-workspace-roster-row-visible-p'): Emacs opens a workspace
only
while the daemon says it is visible or the selection, so a folded or backlogged
workspace the user cannot see, and every merged or finished row, gets none,
and costs this editor nothing (owner ruling, 2026-11-21).

`:collapsed' is a tab off the bar, and `:backlogged' the user='s hide.  A
visible row is collapsed when it is backlogged and the selection, a space's
untabbed lead, or folded while it is working or unviewed: only the first is
hidden, and the others stay open with their tabs off the bar.

THE ROWS IT REFUSES A TAB ARE RECORDED.  This predicate is the whole
answer to \"why is there no tab for that workspace\", and it used to give
it silently: a register whose row came back FINISHED produced no tab, and
nothing anywhere said the roster had been asked for one and declined.
Once per push over every finished row, which is why it is DEBUG."
  (let* ((all (zettel-workspace-roster-walk roster))
         (entries (zettel-workspace-roster--tab-bar-entries all))
         (collisions (zettel-workspace-roster--colliding-names entries)))
    (dolist (entry all)
      (let ((row (plist-get entry :row)))
        (when (zettel-workspace-roster-row-finished-p row)
          (zettel-workspace--log-decision (list 'roster-no-tab (zettel-workspace-roster-row-id row))
                                    (zettel-workspace-roster-row-name row)
                                    '(:zettel-workspace-central
                                      "a closed row the roster gives no tab owns no workspace sink")
                                    "elisp.roster.no-tab: id={id} name={name} reason=closed"
                                    :id (zettel-workspace-roster-row-id row)
                                    :name (zettel-workspace-roster-row-name row)))))
    (mapcar (lambda (entry)
              (let ((row (plist-get entry :row)))
                (list :id (zettel-workspace-roster-row-id row)
                      :name (zettel-workspace-roster--tab-name entry collisions)
                      :number (zettel-workspace-roster-tab-number (plist-get entry :tab))
                      :unnumbered (zettel-workspace-roster-tab-unnumbered-p (plist-get entry :tab))
                      :ref (zettel-workspace-roster-row-ref row)
                      :availability (zettel-workspace-roster-row-availability row)
                      :collapsed (plist-get entry :collapsed)
                      :untabbed (plist-get entry :untabbed)
                      :backlogged (eq (plist-get entry :section) :backlog))))
            (seq-filter (lambda (entry) (zettel-workspace-roster-row-visible-p (plist-get entry :row)))
                        entries))))

;;;; ---- Threads -----------------------------------------------------------
;;
;; A LEARN CHAT THREAD IS A WORKSPACE (the daemon's `thread' kind) with a
;; page and a composer of its own, so Emacs opens one exactly as it opens a
;; tab -- a perspective, its host stream, its panels -- from the roster's
;; thread section.  It is never DRAWN: threads are not on the tab bar and are
;; not in workspace cycling (owner ruling, 2026-10-24), so every thread's
;; workspace is one of the walk's hidden ones, off the bar's drawing,
;; numbering and navigation.  It is reached by the thread commands
;; (threads.el) and by the roster's `current', like any other workspace.

(defconst zettel-workspace-roster-thread-prefix "chat/"
  "The prefix of a thread's workspace name, so no thread's name can take a tab's.")

(defun zettel-workspace-roster-threads (&optional roster)
  "Return ROSTER's OPEN thread rows, the one last asked a question first.
ROSTER defaults to the last accepted roster (`zettel-workspace-roster-view').
An archived thread's workspace is finished, so Emacs opens no workspace for
it and offers it to no thread command: the sidebar restores it."
  (cl-remove-if-not (lambda (row)
                      (eq (plist-get (plist-get row :standing) :arm) :open))
              (plist-get (plist-get (or roster zettel-workspace-roster-view) :threads) :rows)))

(defun zettel-workspace-roster-thread-p (ws)
  "Return non-nil when the workspace named WS is a learn chat thread.
The roster states it on every reconcile
(`zettel-workspace-roster--reconcile-row');
a name the roster opened no workspace under, nil included, is no thread."
  (and ws (zettel-workspace--ws-get ws :thread)))

(defun zettel-workspace-roster-thread-row-ws (row)
  "Return the name of the workspace Emacs opened for the thread ROW, or nil.
Nil while the thread's workspace is not open yet."
  (zettel-workspace--ws-by-ref-id (plist-get (plist-get row :thread) :id)))

(defun zettel-workspace-roster-shown-app (&optional roster)
  "Return the sidebar app ROSTER says the rail shows: `:workspaces' or `:chat'.
ROSTER defaults to the last accepted roster (`zettel-workspace-roster-view').
The daemon resolves it from the selection's kind (a thread on screen shows
Chat), and every roster carries it, so nil means no roster has arrived."
  (let ((roster (or roster zettel-workspace-roster-view)))
    (and roster (plist-get (plist-get roster :app-switcher) :shown))))

(defun zettel-workspace-roster-shown-section (&optional roster)
  "Return the section ROSTER's heading shows.
That is `:open', `:recently-merged' or `:backlog'.
ROSTER defaults to the last accepted roster (`zettel-workspace-roster-view').
The daemon holds it (`frontend.v1.RosterSectionMenu', A6), so every page
draws the same section, and the number keys select that section\='s rows
\(B25, `zettel-workspace-switch-to-workspace').  Every roster carries it, so nil
means no roster has arrived."
  (let ((roster (or roster zettel-workspace-roster-view)))
    (and roster (plist-get (plist-get roster :section-menu) :shown))))

(defun zettel-workspace-roster--section-key-targets (section roster)
  "Return SECTION\='s number keys\=' targets in ROSTER.
Each is `(:number N :ref REF :click C)'.
SECTION is `:backlog' or `:recently-merged'.  A backlogged row carries its
number on its own row (`frontend.v1.RosterBacklogRow.key_number') and its
click arm (`RosterRowClick'); a merged workspace is in no stream, so the
Recently Merged section states its targets (`RosterMergedSection.key_targets'),
each a ref alone, whose click is a reopen."
  (pcase section
    (:backlog
     (delq nil
           (mapcar (lambda (wrapped)
                     (let ((number (plist-get wrapped :key-number))
                           (row (plist-get wrapped :row)))
                       (and number
                            (list :number number
                                  :ref (zettel-workspace-roster-row-ref row)
                                  :click (plist-get (plist-get row :click) :arm)))))
                   (plist-get (plist-get (plist-get roster :backlog) :backlog-rows) :rows))))
    (:recently-merged
     (mapcar (lambda (target)
               (list :number (plist-get target :number)
                     :ref (plist-get target :workspace)
                     :click :reopen))
             (plist-get (plist-get roster :recently-merged) :key-targets)))
    (_ (error "zettel: section %S numbers no rows of its own" section))))

(defun zettel-workspace-roster-section-key-target (section number &optional roster)
  "Return the target `M-NUMBER' selects in SECTION, or nil when no row has NUMBER.
SECTION is `:backlog' or `:recently-merged'
(`zettel-workspace-roster-shown-section');
the target is `(:number N :ref REF :click CLICK)', CLICK the arm a click on
its row runs (`:select', `:show' or `:reopen').  ROSTER defaults to the
last accepted roster (`zettel-workspace-roster-view')."
  (seq-find (lambda (target) (eql (plist-get target :number) number))
            (zettel-workspace-roster--section-key-targets
             section (or roster zettel-workspace-roster-view))))

(defun zettel-workspace-roster-section-last-key-number (section &optional roster)
  "Return the highest number SECTION\='s rows carry in ROSTER, or nil for none.
The out-of-range report names it, as it names the bar\='s last tab."
  (let ((numbers (mapcar (lambda (target) (plist-get target :number))
                         (zettel-workspace-roster--section-key-targets
                          section (or roster zettel-workspace-roster-view)))))
    (and numbers (apply #'max numbers))))

(defun zettel-workspace-roster-thread-workspace-name (row)
  "Return the workspace name a thread ROW is opened under: `chat/' and its ID.
NEVER ITS DISPLAY NAME.  That is words with spaces (\"Why fusion stops at iron\"),
and an input panel's name ends its workspace at the first space
\(`zettel-workspace--extract-panel-id'), so a named thread's panels read as
another workspace's orphans: the window sweep deleted them and the layout
reconciler showed them again, forever.  The id has no space, is unique,
and never changes, so the name arriving after the thread opened renames
nothing in Emacs; the name is the roster's `:name', drawn wherever the
user picks a thread (`zettel-workspace-thread-pick')."
  (concat zettel-workspace-roster-thread-prefix (plist-get (plist-get row :thread) :id)))

(defun zettel-workspace-roster-desired-threads (roster)
  "Return the workspaces ROSTER's threads ask for: the visible ones.
Shaped as `zettel-workspace-roster-desired-tabs' returns them.  A thread is
visible only while it is the selection (frontend.v1.RosterRowVisibility),
so at most one is open here.  Each carries `:thread' t and is never `:collapsed'
nor `:backlogged': its page loads, it is only never drawn."
  (mapcar (lambda (row)
            (let ((ref (plist-get row :thread)))
              (list :id (plist-get ref :id)
                    :name (zettel-workspace-roster-thread-workspace-name row)
                    :ref ref
                    :availability nil
                    :collapsed nil
                    :backlogged nil
                    :thread t)))
          (seq-filter #'zettel-workspace-roster-row-visible-p
                      (zettel-workspace-roster-threads roster))))

;;;; ---- Reconciliation ---------------------------------------------------

(defun zettel-workspace-roster--placements (roster)
  "Return where ROSTER places every row it lists, keyed by ref id.
Each value is `(:section S :visibility V)': S the walk\='s section
\(`:repository', `:backlog', `:finished'), or `:thread' for an open thread;
V the row\='s visibility as the daemon stamped it."
  (let ((rows (make-hash-table :test 'equal)))
    (dolist (entry (zettel-workspace-roster-walk roster))
      (let ((row (plist-get entry :row)))
        (puthash (zettel-workspace-roster-row-id row)
                 (list :section (plist-get entry :section)
                       :visibility (plist-get row :visibility))
                 rows)))
    (dolist (thread (zettel-workspace-roster-threads roster))
      (puthash (plist-get (plist-get thread :thread) :id)
               (list :section :thread :visibility (plist-get thread :visibility))
               rows))
    rows))

(defun zettel-workspace-roster--decision (id before after)
  "Return the roster facts that decided the tab of ID, from BEFORE to AFTER.
BEFORE and AFTER are `zettel-workspace-roster--placed' plists, BEFORE nil for
the first roster.  The answer is a plist of the row\='s section and
visibility in each, and the daemon and revision of each roster: what a tab
open or teardown records (`elisp.roster.tab-open', `elisp.roster.tab-teardown')."
  (let ((was (and before (gethash id (plist-get before :rows))))
        (now (gethash id (plist-get after :rows))))
    (list :section (plist-get now :section)
          :visibility (plist-get now :visibility)
          :was-section (plist-get was :section)
          :was-visibility (plist-get was :visibility)
          :daemon (plist-get after :address)
          :revision (plist-get after :revision)
          :was-daemon (plist-get before :address)
          :was-revision (plist-get before :revision))))

(defun zettel-workspace-roster--open-tab (desired &optional decided)
  "Open the tab DESIRED asks for and start its host stream.
DECIDED is the roster facts that asked for it
(`zettel-workspace-roster--decision'),
recorded with the open.
The roster's rows are ALREADY REGISTERED daemon-side — Register is not
this file's verb — so the tab's whole birth is a perspective plus the
`WatchHostWorkspace' subscription (`zettel-workspace-roster--birth-tab').

The birth's cost, its milliseconds and the kilobytes it allocated, is
recorded once it is done (`elisp.roster.tab-birth-cost'), apart from the
record its start makes (`elisp.roster.tab-open'), which is the start edge
of the workspace open latency."
  (let* ((name (plist-get desired :name))
         (cost (cdr (zettel-workspace-stall-culprit-cost #'zettel-workspace-roster--birth-tab desired decided))))
    (zettel-workspace--info name "elisp.roster.tab-birth-cost: ws={ws} elapsed-ms={elapsed_ms} allocated-kb={allocated_kb}"
                      :ws name
                      :elapsed_ms (plist-get cost :elapsed-ms)
                      :allocated_kb (plist-get cost :allocated-kb))
    name))

(defun zettel-workspace-roster--birth-tab (desired decided)
  "Give the tab DESIRED asks for its perspective, host stream and panels.
DECIDED is the roster facts that asked for it, recorded with the open."
  (let* ((name (plist-get desired :name))
         (ref (plist-get desired :ref))
         (dir (plist-get ref :dir))
         ;; A RE-HOLD IS NO ARRIVAL: a workspace this editor closed only
         ;; because it stopped being held (`zettel-workspace-roster--tear-down-tab')
         ;; was open all along, so its return neither enters the selection
         ;; history nor opens its panels; a switch to it shows them.
         (rehold (and (zettel-workspace--ws-tombstoned-p name)
                      (equal (plist-get (zettel-workspace--ws-get name :ref) :id) (plist-get desired :id))
                      (zettel-workspace--ws-get name :released))))
    ;; A row that went `finished = true' and came back tore its tab down, and
    ;; `--ws-del' TOMBSTONES rather than removes: the name still carries
    ;; `:killed-at', so `--ws-by-ref-id', `--live-ws-names' and every
    ;; filtered iterator skip it.  Reopening it without clearing that stamp
    ;; would write the ref and the dir onto a name that stays dead --
    ;; `finished = false' would never actually "ensure a tab exists" (fanout
    ;; §8).  The tombstone is cleared through workspace.el's own revive
    ;; boundary, which keeps `:last-killed-at' so the previous close stays
    ;; on the record.
    (zettel-workspace--ws-revive name)
    (zettel-workspace--ws-put name :released nil)
    (zettel-workspace--ws-create name dir)
    (zettel-workspace-host-take-ref name ref)
    (zettel-workspace--ws-put name :dir dir)
    ;; `:project-dir' is the identity key the REST of the system reads -- the
    ;; durable log sink, history, the composer's attachment root, panels,
    ;; magit.  `zettel-workspace--ws-create' seeds it only when persp-mode hands
    ;; back a real perspective object, so a tab born without one (persp-mode
    ;; absent, or the `persp-not-persp' sentinel) would be a project-dir-less
    ;; `(no repo)' stub for the rest of its life.  The row's ref is the only
    ;; authority on the directory, so the write happens here, unconditionally,
    ;; from the same `dir' `:dir' gets.
    (zettel-workspace--ws-put name :project-dir dir)
    ;; A THREAD IS MARKED AT ITS BIRTH, before its panels open below: the
    ;; tab bar's rule reads the mark the moment the thread's webview comes
    ;; on screen (`zettel-workspace--tabbar-target-rows'), and no later write
    ;; repins the frame.
    (zettel-workspace--ws-put name :thread (and (plist-get desired :thread) t))
    (zettel-workspace--info name "elisp.roster.tab-open: ws={ws} id={id} dir={dir} rehold={rehold} section={section} visibility={visibility} was-section={was_section} was-visibility={was_visibility} daemon={daemon} revision={revision} was-daemon={was_daemon} was-revision={was_revision}"
                      :ws name :id (plist-get desired :id) :dir dir :rehold (and rehold t)
                      :section (plist-get decided :section)
                      :visibility (plist-get decided :visibility)
                      :was_section (plist-get decided :was-section)
                      :was_visibility (plist-get decided :was-visibility)
                      :daemon (plist-get decided :daemon)
                      :revision (plist-get decided :revision)
                      :was_daemon (plist-get decided :was-daemon)
                      :was_revision (plist-get decided :was-revision))
    (zettel-workspace-roster--subscribe-host name ref)
    ;; A TAB BORN HERE IS A WORKSPACE THAT JUST BECAME OPEN, and opening a
    ;; workspace opens its panels before it is switched to (owner ruling,
    ;; 2026-09-13, item 6).  This is the one landing every open takes --
    ;; create, fork, one-shot, re-open, register, and any daemon-side
    ;; arrival -- so it is the one place the panels are asked for.  The
    ;; startup roster is exempt and panels.el is what knows it
    ;; (`zettel-workspace--panels-arrivals-armed').  A plain switch never reaches
    ;; here: its tab already exists.
    (unless rehold
      (zettel-workspace--panels-open-on-arrival name (plist-get desired :id)))
    name))

(defun zettel-workspace-roster--subscribe-host (name ref)
  "Start NAME's host stream for REF on the primary link, when there is one."
  (let ((conn (and (fboundp 'zettel-workspace-link-primary) (zettel-workspace-link-primary))))
    (if conn
        (progn
          (zettel-workspace-host-subscribe conn name ref)
          (zettel-workspace--log name "elisp.roster.host-subscribe: ws={ws} id={id}"
                           :ws name :id (plist-get ref :id)))
      (zettel-workspace--info name
                        "elisp.roster.host-subscribe: skipped ws={ws} reason=no-primary-link"
                        :ws name))))

(defun zettel-workspace-roster--rename-tab (old new ref)
  "Rename the tab OLD to NEW, keeping every fact keyed on the ref id.
A row's id is its identity, so a changed name is a RENAME and never a
second tab."
  (if (not (zettel-workspace-roster--rename-state old new (plist-get ref :dir)))
      ;; Refused WHOLE.  `zettel-workspace--ws-rename-state' validates before it
      ;; mutates anything, so a refusal leaves every keyed fact under OLD
      ;; and the tab keeps its old name rather than half-moving.  The ref
      ;; is still written through, because the row's ref is the authority
      ;; on the identity whatever the name ended up being.
      (progn
        (zettel-workspace-host-take-ref old ref)
        old)
    ;; Host state is keyed on the workspace name too (fanout §7), so it is
    ;; re-keyed in the SAME breath: a rename that moved only the workspace
    ;; table leaves `zettel-workspace-host-ref' answering nil for the new name.
    (zettel-workspace-host-rename old new)
    (zettel-workspace--ws-rename-persp old new)
    (zettel-workspace-host-take-ref new ref)
    (zettel-workspace--ws-put new :dir (plist-get ref :dir))
    ;; The webview's NAME is a panel key too: left on OLD, the window sweep
    ;; deletes it as another workspace's orphan and the layout shows it
    ;; again, a loop that pins Emacs.
    (zettel-workspace--frontend-rename-webview new)
    ;; So is the composer's: its identity segment is the workspace name.
    (zettel-workspace-host--apply-naming new)
    (zettel-workspace--info new "elisp.roster.tab-rename: old={old} new={new} id={id}"
                      :old old :new new :id (plist-get ref :id))
    new))

(defun zettel-workspace-roster--rename-state (old new dir)
  "Rename OLD to NEW with DIR, returning nil when the rename is REFUSED.
`zettel-workspace--ws-rename-state' signals `user-error' on every refusal --
a target colliding with a live OR TOMBSTONED name among them.  That
signal must not escape the push handler: it would abort the reconcile
walk mid-list, leaving the tab bar describing a roster nobody finished
reading.  The refusal is recorded at ERROR with the reason and answered
as nil, so the caller applies the rename or leaves it alone entire."
  (condition-case err
      (progn (zettel-workspace--ws-rename-state old new dir) t)
    (user-error
     (zettel-workspace--error old
                        "elisp.roster.tab-rename-refused: old={old} new={new} dir={dir} error={error}"
                        :old old :new new :dir (prin1-to-string dir) :error (error-message-string err))
     nil)))

(defun zettel-workspace-roster--tear-down-tab (name &optional released decided)
  "Tear NAME's tab down: kill the persp, tombstone it.
RELEASED non-nil marks a workspace the roster still lists open but no
longer marks visible (frontend.v1.RosterRowVisibility): it is only closed
in this editor, and its tombstone says so (`:released'), so its next open is a
re-hold rather than a workspace becoming open
(`zettel-workspace-roster--open-tab').
IDEMPOTENT, because a finish's own success tears the tab down too
and the roster push that follows must not care which of the two got
there first.

THE HOST STREAM IS NOT CANCELLED HERE.  The tombstone
(`zettel-workspace--ws-del') runs `zettel-workspace-ws-del-hook', and host.el
forgets
the workspace there, stream and all, whichever teardown tombstoned it.

The persp kill runs against a LIVE FRAME -- windows, dedications, buffers
with processes -- so it is the one step here that can signal on something
the roster knows nothing about.  Such a signal must not escape the push
handler, for the same reason a refused rename must not
(`zettel-workspace-roster--rename-state'): it would abort the reconcile walk
mid-list, leaving every tab after this one describing a roster nobody
finished reading.  It is recorded at ERROR with the workspace and the
error, and the tombstone is still written -- the row is gone from the
daemon either way, and a tab whose persp outlived its kill must not also
keep its registry entry.

A TEARDOWN THAT TAKES THE WORKSPACE THE USER IS STANDING ON MUST NAME
WHERE THEY END UP, and it names it BEFORE the kill, through the one
teardown order every teardown uses (`zettel-workspace--ws-land-then-kill'), the
same one `zettel-workspace--kill-one-workspace' calls -- never a second order of
its own.  Killing first dropped the frame wherever persp-mode left it and
landed afterwards; landing first means the persp killed is no longer
current, so the kill cannot reach the landing workspace's windows.  The
landing is a no-op when the user stands on some other live workspace, so
a teardown of some OTHER tab does not move the user.

A refused kill or a failed landing signals out of that function and is
contained here for the same reason a failing kill is: an escape would
abort the reconcile walk mid-list.

THE COMPOSER'S TEXT OUTLIVES THE TAB.  A workspace the roster stops
marking visible (folded, backlogged, or left) is torn down here while the daemon
keeps it, so its composer is saved first as the history's unsent head
(`zettel-workspace--input-save-unsent'), as Emacs's own shutdown saves it, and
the composer born on its next open puts it back.  A failed save is
recorded at ERROR and the teardown goes on: the roster has already said
the tab is gone.

THE OPEN IS FORGOTTEN FIRST (`zettel-workspace-open-tabs-forget'), before the
kill drops the page: this walk has not replaced the opens' rows yet, and a
dropped page an open waits on asks again for those rows, NAME among them."
  (let ((cost (cdr (zettel-workspace-stall-culprit-cost #'zettel-workspace-roster--dismantle-tab name released))))
    (zettel-workspace--info name "elisp.roster.tab-teardown: ws={ws} released={released} section={section} visibility={visibility} was-section={was_section} was-visibility={was_visibility} daemon={daemon} revision={revision} was-daemon={was_daemon} was-revision={was_revision} elapsed-ms={elapsed_ms} allocated-kb={allocated_kb}"
                      :ws name :released (and released t)
                      :section (plist-get decided :section)
                      :visibility (plist-get decided :visibility)
                      :was_section (plist-get decided :was-section)
                      :was_visibility (plist-get decided :was-visibility)
                      :daemon (plist-get decided :daemon)
                      :revision (plist-get decided :revision)
                      :was_daemon (plist-get decided :was-daemon)
                      :was_revision (plist-get decided :was-revision)
                      :elapsed_ms (plist-get cost :elapsed-ms)
                      :allocated_kb (plist-get cost :allocated-kb))))

(defun zettel-workspace-roster--dismantle-tab (name released)
  "Save NAME's composer, land the user elsewhere, kill its persp, tombstone it.
RELEASED marks the tombstone a release.  Why each step's failure is
contained is told by `zettel-workspace-roster--tear-down-tab'."
  (zettel-workspace-roster--release-tab name)
  (condition-case err
      ;; THE DAEMON'S SELECTION OUTRANKS THE LANDING: a landing made under a
      ;; roster naming another selection is never told to the daemon.
      (let ((zettel-workspace-roster-landing-under-selection
             (zettel-workspace-roster--selection-beyond name)))
        (zettel-workspace--ws-land-then-kill name))
    (error
     (zettel-workspace--error name "elisp.roster.tab-teardown-persp-kill-failed: ws={ws} error={error}"
                        :ws name :error (error-message-string err))))
  (zettel-workspace-roster--tombstone-tab name released))

(defun zettel-workspace-roster--release-tab (name)
  "Forget NAME's open and save its composer, the steps before its persp goes.
A step of every end of a tab (`zettel-workspace-roster--dismantle-tab').  A
failed save is recorded at ERROR and the end goes on: the tab is going
either way."
  (zettel-workspace-open-tabs-forget name)
  (condition-case err
      (zettel-workspace--input-save-unsent name)
    (error
     (zettel-workspace--error name "elisp.roster.tab-teardown-save-failed: ws={ws} error={error}"
                        :ws name :error (error-message-string err)))))

(defun zettel-workspace-roster--tombstone-tab (name released)
  "Tombstone NAME's registry entry, the step after its persp goes.
RELEASED marks the tombstone a release: the daemon still lists the
workspace, so its next open is a re-hold (`zettel-workspace-roster--open-tab')."
  (zettel-workspace--ws-del name)
  (zettel-workspace--ws-put name :released (and released t)))

(defun zettel-workspace-roster--selection-beyond (name)
  "Return the id the standing roster selects when it is not NAME\='s, or nil.
Only a view the standing stream served names the daemon\='s selection
\(`zettel-workspace-roster--held-revision'); nil too when the view selects
nothing, or selects NAME itself."
  (let ((id (and (zettel-workspace-roster--held-revision)
                 (zettel-workspace-roster--current-id zettel-workspace-roster-view))))
    (and id
         (not (equal id (plist-get (zettel-workspace--ws-get name :ref) :id)))
         id)))

(defun zettel-workspace-roster--listed-open-ids (roster)
  "Return the ids ROSTER lists open, held here or not, as a hash set.
Its Open section's and its backlog's rows and its open threads: the
workspaces this editor closes only because they stopped being held, never
because they finished."
  (let ((ids (make-hash-table :test 'equal)))
    (dolist (entry (zettel-workspace-roster-walk roster))
      (when (memq (plist-get entry :section) '(:repository :backlog))
        (puthash (zettel-workspace-roster-row-id (plist-get entry :row)) t ids)))
    (dolist (thread (zettel-workspace-roster-threads roster))
      (puthash (plist-get (plist-get thread :thread) :id) t ids))
    ids))

(defun zettel-workspace-roster--roster-owned-names ()
  "Return every live workspace this file opened — those carrying a `:ref'.
A workspace with no ref never came from the roster, so reconciliation
leaves it alone rather than tearing down something it does not own."
  (cl-remove-if-not (lambda (name) (zettel-workspace--ws-get name :ref))
                    (zettel-workspace--live-ws-names)))

(defun zettel-workspace-roster--log-row-failure (ws message)
  "Record a per-row reconcile failure for WS at ERROR, as log MESSAGE.
MESSAGE is the caller's (`zettel-workspace--log-msg'), so the site is its own.
A row whose reconcile failed is exactly the row whose workspace may own no
durable sink — a worktree deleted underneath us is the commonest way to get
here — so the scope is screened through `zettel-workspace--ws-log-name' and
falls
back to the central sink, with the name kept in the message text."
  (apply #'zettel-workspace--emit-error
         (or (and ws (zettel-workspace--ws-log-name ws))
             '(:zettel-workspace-central
               "a roster row whose reconcile failed may own no workspace sink"))
         message))

(defun zettel-workspace-roster--purge-foreign-tombstone (name id)
  "Purge the tombstone under NAME when it is not the workspace ID's.
THE DAEMON NAMES WORKSPACES, and it frees a name once its workspace is
forgotten or purged, so a row the roster names NAME is the one workspace
holding it.  A tombstone Emacs keeps under NAME for another workspace --
its ref names another id, or none -- is one the daemon no longer knows by
that name, and kept it refused the rename onto NAME
\(`zettel-workspace--ws-rename-state') and revived the wrong identity on an open
\(`zettel-workspace-roster--open-tab'), leaving the tab on its old name while the
sidebar and the CLI used the new one.  A tombstone of ID itself is the row
coming back, which the open revives, and is left alone."
  (when (zettel-workspace--ws-tombstoned-p name)
    (let ((tombstone-id (plist-get (zettel-workspace--ws-get name :ref) :id)))
      (unless (equal tombstone-id id)
        (zettel-workspace--info name
                          "elisp.roster.tombstone-purged: ws={ws} tombstone-id={tombstone_id} row-id={row_id}"
                          :ws name :tombstone_id tombstone-id :row_id id)
        (zettel-workspace--ws-forget name)))))

(defun zettel-workspace-roster--reconcile-row (want wanted-ids &optional decided)
  "Reconcile one roster row WANT, recording its id in WANTED-IDS.
DECIDED is the roster facts a tab it opens records
\(`zettel-workspace-roster--decision').
Returns the tab name the row settled on, or nil when the row FAILED.

EACH ROW IS ISOLATED.  A tab's birth touches persp-mode, the workspace
registry and the host subscription, any of which can signal on something
the roster knows nothing about — a worktree deleted under a `:project-dir',
a persp kill that hit a live process buffer.  An escape aborts the walk
mid-list and every remaining row goes untabbed: that is exactly how one
workspace with a vanished directory left a whole cold start with no tabs
at all.  So a failed row is recorded at ERROR and DROPPED from the order,
and every other row is still opened and ordered."
  (puthash (plist-get want :id) t wanted-ids)
  (let* ((id (plist-get want :id))
         (name (plist-get want :name))
         (existing (zettel-workspace--ws-by-ref-id id))
         (moved nil))
    (condition-case err
        (let ((settled
               (progn
                 (zettel-workspace-roster--purge-foreign-tombstone name id)
               ;; A ROW WHOSE DIRECTORY CHANGED UNDER ITS ID is a workspace a
              ;; rename moved: its tab, and every buffer working in it,
              ;; follow it before anything else reads its directory.
              (when (and existing (plist-get (plist-get want :ref) :dir))
                (setq moved (zettel-workspace--ws-move-dir existing (plist-get (plist-get want :ref) :dir))))
              (cond
                ((null existing)
                 (zettel-workspace-roster--open-tab want decided))
                ((equal existing name)
                 (zettel-workspace-host-take-ref name (plist-get want :ref))
                 (zettel-workspace--log-decision (list 'roster-tab-kept id) name
                                           name "elisp.roster.tab-kept: ws={ws} id={id}" :ws name :id id)
                 name)
                (t
                 (zettel-workspace-roster--rename-tab existing name (plist-get want :ref)))))))
          ;; WHETHER THE WORKSPACE IS A CHAT THREAD is the roster's to say,
          ;; and is stated on every reconcile (`zettel-workspace-roster-thread-p').
          (when settled
            (zettel-workspace--ws-put settled :thread (and (plist-get want :thread) t)))
          ;; A MOVED ROW'S PAGE FOLLOWS ITS REF, once the arm above took the
          ;; ref at the new directory: the page echoes the ref its URL names.
          (when (and moved settled)
            (zettel-workspace-frontend-follow-dir-move settled))
          settled)
      (error
       (zettel-workspace-roster--log-row-failure
        (or existing name)
        (zettel-workspace--log-msg "elisp.roster.row-reconcile-failed: ws={ws} id={id} error={error}"
        :ws name :id id :error (error-message-string err)))
       nil))))

(defun zettel-workspace-roster--note-bringup (opened total finished)
  "Publish OPENED of TOTAL tabs opened to
`zettel-workspace-roster-bringup-functions='.
FINISHED marks the call that closes the reconcile pass.  A handler that
signals is CONTAINED, exactly as a change handler is: a progress display
must never take down the reconciliation it is reporting on."
  (dolist (fn zettel-workspace-roster-bringup-functions)
    (condition-case err
        (funcall fn opened total finished)
      (error
       (zettel-workspace--warn
        '(:zettel-workspace-central "roster reconciliation spans every workspace")
        "elisp.roster.bringup-handler-failed fn={fn} error={error}"
        :fn fn :error (error-message-string err))))))

(defvar zettel-workspace-roster--walking nil
  "Non-nil while a roster walk asks for its opens.
A tab answered open meanwhile is ordered and selected by the walk itself,
which sets the order and applies the selection once it is done.")

(defun zettel-workspace-roster--walk-unchanged-p (inputs desired)
  "Non-nil when a walk over INPUTS and DESIRED would change nothing.
DESIRED are the desired rows INPUTS carry.  INPUTS are the last walk's
own (`zettel-workspace-roster--reconciled'), every wanted tab stands under the
name it wants, and every roster-owned tab is wanted, so the walk would
open, rename and tear down nothing."
  (and (equal inputs zettel-workspace-roster--reconciled)
       (cl-every (lambda (want)
                   (equal (zettel-workspace--ws-by-ref-id (plist-get want :id)) (plist-get want :name)))
                 desired)
       (let ((ids (make-hash-table :test 'equal)))
         (dolist (want desired) (puthash (plist-get want :id) t ids))
         (cl-every (lambda (name) (gethash (plist-get (zettel-workspace--ws-get name :ref) :id) ids))
                   (zettel-workspace-roster--roster-owned-names)))))

(defun zettel-workspace-roster-reconcile (roster)
  "Bring the tab bar in line with ROSTER and return the tab names in order.
Opens a tab for each `finished = false' row that has none, renames the tab
whose row's name changed, tears down every roster-owned tab whose row is
gone or finished, and sets the tab ORDER to the walk order strictly.

A PUSH THAT CHANGES NOTHING THE WALK READS WALKS NOTHING (2026-11-23).  A
push that moved only statuses hands the walk the same desired rows, and the
walk used to run whole for each: 92 passes in three minutes of a handover.
Such a push is recorded at DEBUG and answers the order as it stands
(`zettel-workspace-roster--walk-unchanged-p').

A row that fails to reconcile is contained rather than fatal; see
`zettel-workspace-roster--reconcile-row'."
  (let* ((desired (append (zettel-workspace-roster-desired-tabs roster)
                          (zettel-workspace-roster-desired-threads roster)))
         (listed-open (zettel-workspace-roster--listed-open-ids roster))
         (inputs (cons desired (sort (hash-table-keys listed-open) #'string<))))
    (if (zettel-workspace-roster--walk-unchanged-p inputs desired)
        (progn
          ;; WHERE THIS ROSTER PLACES THE ROWS is still the state the next
          ;; walk reads as BEFORE, though this one opened and tore down nothing.
          (setq zettel-workspace-roster--placed (zettel-workspace-roster--placed-of roster))
          (zettel-workspace--log '(:zettel-workspace-central "roster reconciliation spans every workspace")
                           "elisp.roster.reconcile-unchanged: tabs={tabs}"
                           :tabs (length zettel-workspace-roster--tab-order))
          zettel-workspace-roster--tab-order)
      (prog1 (zettel-workspace-roster--walk roster desired listed-open)
        (setq zettel-workspace-roster--reconciled inputs)))))

(defun zettel-workspace-roster--placed-of (roster)
  "Where ROSTER places every row, as `zettel-workspace-roster--placed' records it."
  (list :rows (zettel-workspace-roster--placements roster)
        :address zettel-workspace-roster--view-address
        :revision (plist-get roster :revision)))

(defun zettel-workspace-roster--walk (roster desired listed-open)
  "Walk ROSTER's DESIRED rows into the tab bar.
LISTED-OPEN are the ids ROSTER lists open.  The whole of
`zettel-workspace-roster-reconcile' for a push that changed what it reads."
  (let* ((wanted-ids (make-hash-table :test 'equal))
         ;; Counted BEFORE the walk, because the walk is what makes rows
         ;; stop being tabless: asking the same question afterwards would
         ;; always answer zero.
         (total (cl-count-if
                 (lambda (want)
                   (null (zettel-workspace--ws-by-ref-id (plist-get want :id))))
                 desired))
         (opened 0)
         (names nil)
         ;; The daemon's number of every numbered tab, by its settled name.
         (numbers nil)
         ;; The drawn tabs the narrowed keys leave unnumbered.
         (unnumbered nil)
         ;; The tabs of rows whose repository the daemon holds collapsed.
         (hidden nil)
         ;; Every reconciled row, for the opens (open-tabs.el).
         (rows nil)
         ;; WHERE THE ROWS STOOD BEFORE THIS ROSTER AND WHERE IT PUTS THEM,
         ;; so each tab opened or torn down records what decided it.
         (before zettel-workspace-roster--placed)
         (after (zettel-workspace-roster--placed-of roster)))
    (dolist (want desired)
      (let ((fresh (null (zettel-workspace--ws-by-ref-id (plist-get want :id)))))
        ;; EVERY ROW IS RECONCILED AT ONCE, and its tab stays out of the bar
        ;; until the daemon answers it open (open-tabs.el): no row waits on
        ;; another, and its page loads the moment it is asked for.
        (let ((name (zettel-workspace-roster--reconcile-row
                     want wanted-ids
                     (zettel-workspace-roster--decision (plist-get want :id) before after))))
          (when name
            (push (cons name (plist-get want :id)) names)
            (when (plist-get want :number)
              (push (cons name (plist-get want :number)) numbers))
            (when (plist-get want :unnumbered)
              (push name unnumbered))
            (push (list :id (plist-get want :id) :name name :ref (plist-get want :ref)
                        :collapsed (plist-get want :collapsed)
                        :untabbed (plist-get want :untabbed)
                        :backlogged (plist-get want :backlogged))
                  rows)
            ;; A THREAD AND A LEAD THAT TAKES NO TAB ARE NEVER DRAWN, but
            ;; their pages load: each is hidden from the bar while open-tabs
            ;; asks for it like any shown tab.
            (when (or (plist-get want :collapsed) (plist-get want :thread) (plist-get want :untabbed))
              (push name hidden)))
          ;; A row that FAILED opened no tab, so it does not count towards
          ;; the bring-up.
          (when (and fresh name)
            (setq opened (1+ opened))
            (zettel-workspace-roster--note-bringup opened total nil)))))
    (dolist (name (zettel-workspace-roster--roster-owned-names))
      (let ((id (plist-get (zettel-workspace--ws-get name :ref) :id)))
        (unless (gethash id wanted-ids)
          ;; The teardown contains its own signals step by step, but the
          ;; registry writes BETWEEN those steps are covered by none of them,
          ;; and a signal here would abort the walk over the remaining torn
          ;; down rows for the same reason a failed open must not.
          (condition-case err
              (zettel-workspace-roster--tear-down-tab name (gethash id listed-open)
                                                (zettel-workspace-roster--decision id before after))
            (error
             (zettel-workspace-roster--log-row-failure
              name (zettel-workspace--log-msg "elisp.roster.row-teardown-failed: ws={ws} error={error}"
              :ws name :error (error-message-string err))))))))
    (setq zettel-workspace-roster--placed after
          zettel-workspace-roster--walked (nreverse names)
          zettel-workspace-roster--walked-hidden hidden
          zettel-workspace-roster--tab-numbers (nreverse numbers)
          zettel-workspace-roster--unnumbered-tabs (nreverse unnumbered))
    ;; THE OPENS, once the walk has made every row's workspace and BEFORE
    ;; the order is set: each one owed an open is asked for, its page loaded
    ;; now, and the order below leaves out every tab still held.  An answer
    ;; that arrives within the walk leaves the order and the selection to it
    ;; (`zettel-workspace-roster--walking').
    (let ((zettel-workspace-roster--walking t))
      (zettel-workspace-open-tabs-reconcile (nreverse rows)))
    (zettel-workspace-roster--filter-order)
    ;; INFO, not DEBUG.  This is the record that says the roster push became
    ;; a tab bar, and it is the end of the startup's first-roster phase --
    ;; but the DEBUG rung does not clear the durable sink's default `info'
    ;; level, so for the whole life of this line it reached no file at all:
    ;; 23 accumulated realtest runs hold 108 `elisp.roster.tab-open' records
    ;; written by this very walk and not one `elisp.roster.reconcile'.  An
    ;; invisible action is a logging defect (AGENTS.md), and this is
    ;; lifecycle a person asks about, at the level its siblings in this file
    ;; already use.
    (zettel-workspace--info '(:zettel-workspace-central "roster reconciliation spans every workspace")
                      "elisp.roster.reconcile: tabs={tabs} order={order} hidden={hidden}"
                      :tabs (length zettel-workspace-roster--tab-order)
                      :order (prin1-to-string zettel-workspace-roster--tab-order)
                      :hidden (prin1-to-string zettel-workspace-roster--hidden-tabs))
    ;; LAST, after the order is set, so a handler that reads the tab bar
    ;; sees the one this pass produced rather than the previous pass's.
    (when (> opened 0)
      (zettel-workspace-roster--note-bringup opened total t))
    ;; The startup roster has now been delivered, so every LATER arrival is a
    ;; workspace that became open with this editor watching and opens its own
    ;; panels (`zettel-workspace--panels-open-on-arrival').
    (zettel-workspace--panels-arm-arrivals)
    zettel-workspace-roster--tab-order))

;;;; ---- Lookups the renderers use ----------------------------------------

(defun zettel-workspace-roster-row-of-id (id)
  "Return the roster row of the workspace whose ref id is ID, or nil.
Every row the roster lists, held here or not."
  (gethash id zettel-workspace-roster--rows-by-id))

(defun zettel-workspace-roster-row-for-ws (ws)
  "Return the roster row for workspace WS, or nil when the roster has none."
  (let ((id (plist-get (zettel-workspace--ws-get ws :ref) :id)))
    (and id (zettel-workspace-roster-row-of-id id))))

(defun zettel-workspace-roster-row-page-loaded-p (row)
  "Return non-nil when the daemon\='s page verdict holds ROW\='s page.
The verdict is `frontend.v1.RosterRowPage'; the editor follows it."
  (eq (plist-get row :page) :loaded))

(defun zettel-workspace-roster-page-loaded-p (ws)
  "Return non-nil when the daemon\='s page verdict holds WS\='s page.
Nil before WS\='s first push: no verdict holds a page."
  (zettel-workspace-roster--for-ws ws #'zettel-workspace-roster-row-page-loaded-p))

(defun zettel-workspace-roster-status-for-ws (ws)
  "Return the status arm WS's row is drawn with, or nil before its first push.
See `zettel-workspace-roster-row-status'."
  (zettel-workspace-roster--for-ws ws #'zettel-workspace-roster-row-status))

(defun zettel-workspace-roster--for-ws (ws reader)
  "Return READER applied to WS's current roster row, or nil.
Nil, with READER never called, before any push has carried a row for WS.
The one shape every `zettel-workspace-roster-*-for-ws' reader shares."
  (let ((row (zettel-workspace-roster-row-for-ws ws)))
    (and row (funcall reader row))))

(defun zettel-workspace-roster-last-selected-ms (ws)
  "Return WS's durable last-selected instant in epoch ms, or nil.
Read from WS's roster row (`RosterRowLastSelected'), which the daemon
fills from its own record, so it survives an Emacs restart.  nil when the
roster has no row for WS or the user never selected it."
  (zettel-workspace-roster--instant-ms ws :last-selected))

(defun zettel-workspace-roster-last-interacted-ms (ws)
  "Return WS\='s durable interaction instant in epoch ms, or nil.
Read from WS\='s roster row (`RosterRowLastInteracted'), or from its thread
row (`RosterThreadLastInteracted') for a chat thread, which the daemon
fills from its own record of the user\='s interactions, so it survives an
Emacs restart.  nil when the roster has neither row for WS or the user
never interacted with it."
  (let ((row (or (zettel-workspace-roster-row-for-ws ws)
                 (plist-get (zettel-workspace-roster-open-entry-named ws) :row))))
    (if row
        (zettel-workspace-roster-row-instant-ms row :last-interacted)
      (let ((id (plist-get (zettel-workspace--ws-get ws :ref) :id)))
        (and id
             (zettel-workspace-roster-row-instant-ms
              (cl-find-if (lambda (thread) (equal (plist-get (plist-get thread :thread) :id) id))
                          (zettel-workspace-roster-threads))
              :last-interacted))))))

(defun zettel-workspace-roster-interaction-standing-p (ws)
  "Return non-nil when an interaction with WS would tell the daemon nothing.
That is: WS\='s row is already viewed (`zettel-workspace-roster-viewed-for-ws')
AND no other row\='s interaction instant is newer than WS\='s, so WS is
already the workspace interacted with most recently.  The one gate
`zettel-workspace-host-report-interaction' reads, so a keystroke reports only
what the roster does not already say."
  (let ((mine (zettel-workspace-roster-last-interacted-ms ws)))
    (and mine
         (zettel-workspace-roster-viewed-for-ws ws)
         (not (cl-some (lambda (name)
                         (let ((theirs (and (not (equal name ws))
                                            (zettel-workspace-roster-last-interacted-ms name))))
                           (and theirs (> theirs mine))))
                       (zettel-workspace--ws-list-names))))))

(defun zettel-workspace-roster-last-turn-ended-ms (ws)
  "Return WS's durable last-turn-ended instant in epoch ms, or nil.
Read from WS's roster row (`RosterRowLastTurnEnded'), which the daemon
fills from its turn record, so it survives an Emacs restart.  nil when
the roster has no row for WS or no turn of WS has closed."
  (zettel-workspace-roster--instant-ms ws :last-turn-ended))

(defun zettel-workspace-roster-last-turn-boundary-ms (ws)
  "Return the instant one of WS's turns most recently started or ended, or nil.
Epoch ms, read from WS's roster row (`RosterRowLastTurnBoundary'): the
running turn's start, else the last end, and under a sync merge the start
of the turn that finished into it, all resolved by the daemon.  nil when
the roster has no row for WS or no turn of WS has started.  The one-line
tab bar keeps the tabs newest by it (`zettel-workspace--tabline-recency-keep')."
  (zettel-workspace-roster--instant-ms ws :last-turn-boundary))

(defun zettel-workspace-roster-last-turn-started-ms (ws)
  "Return WS's most recent turn-start instant in epoch ms, or nil.
Read from WS's roster row (`RosterRowLastTurnStarted'): the running turn's
start, else the newest durable start, resolved by the daemon so it survives
an Emacs restart.  nil when the roster has no row for WS or no turn of WS
has started."
  (zettel-workspace-roster--instant-ms ws :last-turn-started))

(defun zettel-workspace-roster-last-started-name (names)
  "Return the one of NAMES whose turn most recently STARTED, or nil.
Ranks by `zettel-workspace-roster-last-turn-started-ms', newest first, whatever
the workspace's status now: a turn still running and a turn long closed
both count by their start.  A name with no recorded start is not a
candidate.  Ties keep the order NAMES gives them."
  (let (best best-ms)
    (dolist (name names)
      (let ((ms (zettel-workspace-roster-last-turn-started-ms name)))
        (when (and ms (or (null best-ms) (> ms best-ms)))
          (setq best name best-ms ms))))
    best))

(defun zettel-workspace-roster-last-finished-name (names)
  "Return the one of NAMES that most recently FINISHED, or nil.
FINISHED is the move from working (red) to done (green): the row's arm
is `:done' NOW, and its durable last-turn-ended instant
\(`zettel-workspace-roster-last-turn-ended-ms') says when.  The arm excludes a
workspace whose next turn already runs, an interrupted or failed turn,
and every other state; the instant ranks the rest, newest first.  A
`:done' row without an instant has no recorded close to rank by and is
not a candidate (`RosterRowLastTurnEnded' allows its absence).  Ties keep
the order NAMES gives them."
  (let (best best-ms)
    (dolist (name names)
      (let ((ms (and (eq (zettel-workspace-roster-status-for-ws name) :done)
                     (zettel-workspace-roster-last-turn-ended-ms name))))
        (when (and ms (or (null best-ms) (> ms best-ms)))
          (setq best name best-ms ms))))
    best))

(defun zettel-workspace-roster--instant-ms (ws field)
  "Return the epoch ms of WS's roster-row instant FIELD, or nil.
nil when the roster has no row for WS; otherwise
`zettel-workspace-roster-row-instant-ms' reads it."
  (zettel-workspace-roster-row-instant-ms (zettel-workspace-roster-row-for-ws ws) field))

(defun zettel-workspace-roster-selection-recency-order (names &optional instant-fn)
  "Return NAMES ordered by the user\='s interaction recency, newest first.
THE ONE RECENCY ORDER: the recency walk (`s-[', `s-]'), the jump to the
previous workspace and the jump to the most recent workspace
\(`zettel-workspace--roster-recent-names') all order by it, so none can
disagree about which workspace came before.  The landing after a finish
is the daemon's own rule instead (`zettel-workspace-roster-departure-landing').
The daemon is its source: Emacs keeps no history of its own.

  1. The walk\='s origin while a recency walk runs
     (`zettel-workspace--recency-walk-origin'), and otherwise the workspace the
     frame stands in: the place a step starts from.
  2. Then the names the user interacted with, by the daemon\='s durable
     interaction instant (`zettel-workspace-roster-last-interacted-ms'), newest
     first.  A step of the walk stamps none, so the order holds still
     under it.
  3. Then the names never interacted with, in the order NAMES gives them.

INSTANT-FN, when given, reads a name\='s interaction instant in place of
`zettel-workspace-roster-last-interacted-ms': for names the roster view holds no
open row of (a backlogged or merged workspace's row is the caller\='s).
NAMES is never filtered, only reordered."
  (let* ((lead (or zettel-workspace--recency-walk-origin (zettel-workspace--ws-current-name)))
         (head (and lead (member lead names) (list lead)))
         ;; EACH NAME\='S INSTANT IS READ ONCE, here, and the sort and the
         ;; split read the pairs: a reader per comparison cost the ring
         ;; O(n log n) roster lookups (2026-11-30).
         (decorated (mapcar (lambda (name)
                              (cons (funcall (or instant-fn #'zettel-workspace-roster-last-interacted-ms) name)
                                    name))
                            (remove lead names))))
    (append head
            (mapcar #'cdr (cl-stable-sort (seq-filter #'car decorated) #'> :key #'car))
            (mapcar #'cdr (seq-remove #'car decorated)))))

(defun zettel-workspace-roster--filter-order ()
  "Set the tab order from the last walk, less the tabs held for their open.
A held tab is PRE-CREATED -- its workspace exists -- but the bar draws it
only once the daemon answers it open (open-tabs.el)."
  (let ((open (cl-remove-if (lambda (pair) (zettel-workspace-open-tabs-holds-p (cdr pair)))
                            zettel-workspace-roster--walked)))
    (setq zettel-workspace-roster--tab-order (mapcar #'car open)
          zettel-workspace-roster--hidden-tabs
          (cl-remove-if-not (lambda (name) (member name zettel-workspace-roster--tab-order))
                            zettel-workspace-roster--walked-hidden))))

(defun zettel-workspace-roster-refresh-order ()
  "Re-derive the tab order after a tab was answered open, and redraw the bar."
  (zettel-workspace-roster--filter-order)
  (zettel-workspace--info '(:zettel-workspace-central "roster reconciliation spans every workspace")
                    "elisp.roster.order-refreshed: order={order}" :order (prin1-to-string zettel-workspace-roster--tab-order))
  (force-mode-line-update t)
  (when (and (bound-and-true-p tab-bar-mode)
             (fboundp 'zettel-workspace--force-tab-bar-redraw))
    (zettel-workspace--force-tab-bar-redraw))
  zettel-workspace-roster--tab-order)

(defun zettel-workspace-roster-tab-order ()
  "Return every tab name in roster walk order, the hidden ones included."
  zettel-workspace-roster--tab-order)

(defun zettel-workspace-roster-drawn-tab-order ()
  "Return the tab names the bar DRAWS, in roster walk order.
Every tab but those of a repository the daemon holds collapsed
\(`zettel-workspace-roster--hidden-tabs').  The bar's numbering and its
navigation index THIS list, so a hidden tab takes no number and no stop.
An unnumbered tab (the number keys narrowed to a space it is outside of)
IS drawn here, carrying no number (`zettel-workspace-roster--unnumbered-tabs')."
  (cl-remove-if (lambda (name) (member name zettel-workspace-roster--hidden-tabs))
                zettel-workspace-roster--tab-order))

(defun zettel-workspace-roster-tab-number-of (name)
  "Return the number the daemon gives tab NAME, or nil when it has none.
The sidebar paints the same number beside NAME's row
\(`zettel-workspace-roster--tab-numbers')."
  (cdr (assoc name zettel-workspace-roster--tab-numbers)))

;;;; ---- Families ---------------------------------------------------------

(defun zettel-workspace-roster--sibling-groups (roster)
  "Return ROSTER's Open section as sibling groups, `(PARENT-ID . IDS)' pairs.
The repositories' leads are one group whose PARENT-ID is nil
\(`zettel-workspace-roster-spaces'), and every open row's family
\(`zettel-workspace-roster-row-kin') is a group under that row's id: a
repository's members are its lead's, a subsection's its lead's.  IDS are
in drawn order.  The backlog is no family: a backlogged workspace is no
stop of any walk."
  (let ((groups nil))
    (cl-labels ((walk (rows parent)
                  (when rows
                    (push (cons parent (mapcar (lambda (wrapped)
                                                 (zettel-workspace-roster-row-id (plist-get wrapped :row)))
                                               rows))
                          groups)
                    (dolist (wrapped rows)
                      (walk (zettel-workspace-roster-row-kin wrapped)
                            (zettel-workspace-roster-row-id (plist-get wrapped :row)))))))
      (walk (zettel-workspace-roster-spaces roster) nil))
    (nreverse groups)))

(defun zettel-workspace-roster-family-of (name &optional roster)
  "Return tab NAME's family in ROSTER as tab names, or nil when it has none.
The answer is `(:parent PARENT :siblings SIBLINGS :aunts AUNTS)': PARENT is
the row NAME is nested under (the lead of its space), nil for a
repository's lead; SIBLINGS is NAME's sibling group, NAME included, and
AUNTS is PARENT's, PARENT included (nil when PARENT is nil), each in drawn
order (`zettel-workspace-roster--sibling-groups').  A repository member's
siblings
are the repository's other members, its lead's children, the same family
`zettel-workspace-workspace-move' moves within; a lead that holds no tab here
names no PARENT.  Ids are named by
the last reconcile's tabs (`zettel-workspace-roster--walked'), so a row with no
tab is left out.  ROSTER defaults to `zettel-workspace-roster-view'."
  (let* ((id (cdr (assoc name zettel-workspace-roster--walked)))
         (groups (zettel-workspace-roster--sibling-groups (or roster zettel-workspace-roster-view)))
         (named (lambda (ids)
                  (delq nil (mapcar (lambda (each) (car (rassoc each zettel-workspace-roster--walked)))
                                    ids))))
         (own (and id (seq-find (lambda (group) (member id (cdr group))) groups))))
    (when own
      (let* ((parent (car own))
             (above (and parent (seq-find (lambda (group) (member parent (cdr group))) groups))))
        (list :parent (and parent (car (rassoc parent zettel-workspace-roster--walked)))
              :siblings (funcall named (cdr own))
              :aunts (and above (funcall named (cdr above))))))))

(defun zettel-workspace-roster-drawn-tab-numbers (names)
  "Return the number the bar paints on each of the drawn tabs NAMES, in order.
The daemon's number (`zettel-workspace-roster-tab-number-of') once a roster has
numbered any tab, so a tab held for its open leaves a gap rather than
renumbering the tabs after it.  Before that -- a pre-roster boot draws the
workspaces in their registration order -- each tab's 1-based place.

A DRAWN UNNUMBERED TAB IS NIL: while the number keys are narrowed to a
space, a drawn tab outside it carries no number (ruling B24,
`zettel-workspace-roster--unnumbered-tabs'), and the bar draws it with none.

ANY OTHER DRAWN TAB WITH NO NUMBER IS AN ERROR.  The drawn order is the
Open section less its folded and backlogged tabs, and the daemon either
numbers every other one or states it unnumbered
\(`zettel-workspace-roster--misnumbered' drops a push whose numbers are not
1..N)."
  (if (and (null zettel-workspace-roster--tab-numbers)
           (null zettel-workspace-roster--unnumbered-tabs))
      (number-sequence 1 (length names))
    (mapcar (lambda (name)
              (cond ((zettel-workspace-roster-tab-number-of name))
                    ((member name zettel-workspace-roster--unnumbered-tabs) nil)
                    (t (error "zettel: drawn tab %S has no number from the daemon" name))))
            names)))

(defun zettel-workspace-roster-numbered-tab (number)
  "Return the name of the tab the daemon numbers NUMBER, or nil.
The tab may be one Emacs does not draw yet, held for its open; the
caller asks `zettel-workspace-roster-drawn-tab-order' whether it is drawn."
  (car (rassq number zettel-workspace-roster--tab-numbers)))

;;;; ---- The current workspace (R8) ---------------------------------------

(defun zettel-workspace-roster--current-id (roster)
  "Return ROSTER's selected workspace id, or nil when there is none."
  (plist-get (plist-get (plist-get roster :current) :workspace) :id))

(defun zettel-workspace-roster-selection ()
  "Return the one selection, as the workspace verbs act on it.
THE DAEMON'S SELECTION IS THE ONE SELECTION, and a verb acting on \"the
current workspace\" acts on the workspace it names, never on one of its
own.  The answer is a plist:

  - `(:arm :settled :ws NAME)': the standing roster selects NAME and the
    frame shows it.  A settled switch always ends here, because a selection
    the frame cannot show is rolled back (`zettel-workspace-roster-move-frame').
  - `(:arm :settling :selected SELECTED :shown SHOWN)': a switch is still in
    flight, so the highlight and the frame differ for a moment.  SELECTED
    is the selected tab\='s name, nil while its tab is not open yet.
  - `(:arm :none :shown SHOWN)': no view the standing stream served names a
    selection (no daemon yet, or it selects nothing)."
  (let* ((id (and (zettel-workspace-roster--held-revision)
                  (zettel-workspace-roster--current-id zettel-workspace-roster-view)))
         (name (and id (zettel-workspace--ws-by-ref-id id)))
         (shown (zettel-workspace--ws-current-name)))
    (cond
     ((null id) (list :arm :none :shown shown))
     ((and name (equal name shown)) (list :arm :settled :ws name))
     (t (list :arm :settling :selected name :shown shown)))))

(defun zettel-workspace-roster-selected-workspace ()
  "Return the settled selection's workspace name, or nil.
`zettel-workspace-roster-selection''s `:settled' name; nil while a switch is
settling or nothing is selected.  For a read that defaults something to
where the user is, never for a verb that acts on it."
  (let ((selection (zettel-workspace-roster-selection)))
    (and (eq (plist-get selection :arm) :settled) (plist-get selection :ws))))

(defun zettel-workspace-roster-departure-landing (ws)
  "Return the workspace a close of WS lands the user on, or nil.
THE DAEMON'S RULE (frontend.v1.RosterCurrentWorkspace.departure_landing):
the drawn tab nearest WS the user selected most recently -- its
ancestors, then its subsection, then its repository, then its
repository's main workspace -- the same rule its hide and fold landings
take.  The roster states it for the selected workspace only, so nil when
the roster's selection is not WS, when it names no landing, or when the
landing has no live tab here."
  (let* ((current (plist-get zettel-workspace-roster-view :current))
         (from (plist-get (plist-get current :workspace) :id))
         (landing (plist-get (plist-get current :departure-landing) :id)))
    (and landing
         (equal from (plist-get (zettel-workspace--ws-get ws :ref) :id))
         (zettel-workspace--ws-by-ref-id landing))))

(defvar zettel-workspace-roster-following nil
  "Non-nil while the frame is being moved to follow the roster's `current'.
Bound around the switch `zettel-workspace-roster-apply-current' makes, so the
perspective-activation hook (`zettel-workspace-host--on-workspace-activated')
knows the daemon already holds this selection and sends nothing back.")

(defvar zettel-workspace-roster--pushed-at nil
  "When the roster push being applied reached Emacs, as `float-time'.
The follow record carries it, so a switch read back from the log shows
both edges of its latency: the daemon's stamp to this arrival, and this
arrival to the switch.")

(defvar zettel-workspace-roster--judged-current nil
  "The `current' id whose \"already shown\" judgment was last recorded at INFO.
Every roster push carries `current', and nearly every push names the
workspace already shown; recording that at INFO on each push would bury
the decisions.  The FIRST judgment of an id is INFO, its repeats DEBUG.")

(declare-function zettel-workspace-host-pending-selection-ref "host" ())
(declare-function zettel-workspace-host-pending-selection-ref-on "host" (stream))
(declare-function zettel-workspace--input-save-unsent "input" (ws))
(declare-function zettel-workspace-host-release-confirmed "host" (revision))
(declare-function zettel-workspace-host-forget-confirming "host" (reason))
(declare-function zettel-workspace-host-ref "host" (ws))
(declare-function zettel-workspace-host-roll-back-selection "host" (shown unshown-ref cause))
(declare-function zettel-workspace--ws-persp-exists-p "workspace" (ws))
(declare-function zettel-workspace--ws-system-available-p "workspace" ())
(declare-function zettel-workspace--maybe-autoselect-input "panels" (ws))

(defvar zettel-workspace-host-last-request)

(defun zettel-workspace-roster--ms-since (time)
  "Return the whole milliseconds since TIME (a `float-time'), or \"none\"."
  (if time (round (* 1000 (- (float-time) time))) "none"))

(defun zettel-workspace-roster--current-scope (ws)
  "Return the log scope for a `current' decision about WS (nil: no tab)."
  (or ws '(:zettel-workspace-central
           "a selected roster row without a tab has no workspace sink")))

(defun zettel-workspace-roster-apply-current ()
  "Move the frame to the workspace the roster's `current' names, if needed.
THE ROSTER IS THE ONE SOURCE OF THE SELECTION.  Every switch -- a key, a
picker, a notification, a sidebar row, a merge-queue entry -- ends in a
SelectWorkspace, and the frame follows here when the last accepted roster
(`zettel-workspace-roster-view') names a workspace other than the one shown.  A
switch Emacs requested, which every page's click is (SelectInEditor),
moves the frame at once as well
(`zettel-workspace-host-request-switch'); the roster stays the authority, since
every push while that request is pending is deferred, and the answer
re-applies the roster, which moves the frame back if the daemon refused.
Returns the workspace switched to, or nil.

Takes no argument and reads the roster NOW, so any caller that has just
made a switch possible may call it: the roster push itself, a selection
being answered (host.el), a tab opening at startup.

Every decision is recorded at INFO -- an ignored user action must never
be invisible:

  - relink-pending: a relaunched daemon's arbitrary stamp is not obeyed
    while Emacs re-asserts the user's selection (host.el clears it);
  - stream-ended, unserved: the view did not come from the stream that
    stands now (`zettel-workspace-roster--held-revision'), so its `current' is
    another daemon's;
  - deferred: Emacs has REQUESTED another workspace that the daemon has
    not answered yet (`zettel-workspace-host-pending-selection-ref'); that
answer
    re-applies the roster, so the last push wins once nothing is pending,
    and rapid presses do not walk the frame through every stop.  Only a
    request made on the standing stream defers
    (`zettel-workspace-host-pending-selection-ref-on'); one made on a stream
    since ended defers nothing: it is recorded as request-outlived-stream,
    and the decisions below go on;
  - no tab yet: the workspace has no tab to land on; the tab's opener
    calls this again;
  - already shown;
  - held: a minibuffer is active, so the follow waits for its exit
    (`zettel-workspace--when-minibuffer-free');
  - followed: the switch, landing in the destination's input window; the
    record carries the push's arrival, the milliseconds since it, and the
    milliseconds since Emacs's own request for this workspace, if any.

A roster with no `current' decides nothing and says so at DEBUG."
  ;; An answered selection is released once the roster held carries it,
  ;; before the selection pending is read below.  Only a view the standing
  ;; stream served can carry it (`zettel-workspace-roster--held-revision').
  (let ((held (zettel-workspace-roster--held-revision)))
    (when held
      (zettel-workspace-host-release-confirmed held)))
  (let* ((roster zettel-workspace-roster-view)
         (id (and roster (zettel-workspace-roster--current-id roster)))
         ;; A workspace still held for its open has no tab to land on yet;
         ;; open-tabs.el calls this again once it is answered open.
         (name (and id (not (zettel-workspace-open-tabs-holds-p id))
                    (zettel-workspace--ws-by-ref-id id)))
         (scope (zettel-workspace-roster--current-scope name))
         ;; Only a request made on the standing stream defers its `current'.
         (pending (zettel-workspace-host-pending-selection-ref-on zettel-workspace-roster--stream))
         (outlived (and (null pending) (zettel-workspace-host-pending-selection-ref)))
         (pending-id (plist-get pending :id))
         (shown (zettel-workspace--ws-current-name)))
    (when (and id outlived (not (equal id (plist-get outlived :id))))
      (zettel-workspace--info scope "elisp.roster.current: request-outlived-stream id={id} requested={requested}"
                        :id id :requested (plist-get outlived :id)))
    (cond
     ((null id)
      (zettel-workspace--log '(:zettel-workspace-central "the roster names no selected workspace")
                       "elisp.roster.current: none")
      nil)
     ((bound-and-true-p zettel-workspace-host-reselect-pending)
      (zettel-workspace--info scope "elisp.roster.current: relink-pending id={id} dir={dir}"
                        :id id :dir zettel-workspace-host-reselect-pending)
      nil)
     ;; A VIEW WHOSE STREAM HAS ENDED DECIDES NOTHING.  The roster is the
     ;; selection's one source only while the stream that served the view
     ;; stands; once it has closed (`zettel-workspace-roster-on-close'), the view's
     ;; `current' is a daemon's that is gone, and following it moved the frame
     ;; off the user's own choice (2026-10-07).  The next daemon's roster
     ;; states the selection afresh after the link-up re-asserts it.
     ((null zettel-workspace-roster--stream)
      (zettel-workspace--info scope "elisp.roster.current: stream-ended id={id}; a view from a daemon that is gone is not followed"
                        :id id)
      nil)
     ;; NOR DOES ONE THE STANDING STREAM HAS NOT SERVED: a re-subscription
     ;; keeps the last daemon's view until the new stream's first accepted
     ;; push replaces it, and that push follows the selection itself.
     ((not (zettel-workspace-roster--held-revision))
      (zettel-workspace--info scope "elisp.roster.current: unserved id={id}; a view the standing stream has not served is not followed"
                        :id id)
      nil)
     ((and pending (not (equal id pending-id)))
      (zettel-workspace--info scope "elisp.roster.current: deferred id={id} ws={ws} requested={requested}"
                        :id id :ws (or name "none") :requested pending-id)
      nil)
     ((null name)
      (zettel-workspace--info scope "elisp.roster.current: no tab yet id={id}" :id id)
      nil)
     ((equal name shown)
      ;; Judged once at INFO, then at DEBUG: one site, its level the news.
      (let ((judged (equal id zettel-workspace-roster--judged-current)))
        (setq zettel-workspace-roster--judged-current id)
        (zettel-workspace--log-at (if judged 'debug 'info)
                            name "elisp.roster.current: already shown ws={ws}" :ws name))
      nil)
     (t
      ;; A MINIBUFFER HOLDS THE FOLLOW: moving the frame selects the
      ;; destination's input window, which would take the user out of the
      ;; prompt they are typing in.  The release re-applies the roster as it
      ;; stands THEN, so only the newest selection is followed.
      (let ((outcome (zettel-workspace--when-minibuffer-free
                      scope "roster-follow" 'roster-follow
                      (lambda (released)
                        (if released
                            (zettel-workspace-roster-apply-current)
                          (zettel-workspace-roster--follow name id shown))))))
        (unless (eq outcome :held) outcome))))))

(defun zettel-workspace-roster--follow (name id shown)
  "Move the frame from SHOWN to NAME, the roster\='s `current\' row ID.
The `followed\' decision of `zettel-workspace-roster-apply-current\', recorded at
INFO with the push\='s timing.  Returns NAME."
  (setq zettel-workspace-roster--judged-current id)
  (zettel-workspace--info name "elisp.roster.current: followed ws={ws} id={id} from={from} pushed-at={pushed_at} since-push-ms={since_push_ms} since-request-ms={since_request_ms}"
                    :ws name :id id :from shown
                    :pushed_at (if zettel-workspace-roster--pushed-at
                        (format-time-string "%T.%3N" zettel-workspace-roster--pushed-at)
                      "none")
                    :since_push_ms (zettel-workspace-roster--ms-since zettel-workspace-roster--pushed-at)
                    ;; Only a request for THIS workspace is the switch's origin;
                    ;; a sidebar click has no Emacs request behind it.
                    :since_request_ms (zettel-workspace-roster--ms-since
                     (and (equal (car zettel-workspace-host-last-request) name)
                          (cdr zettel-workspace-host-last-request))))
  (and (zettel-workspace-roster-move-frame name) name))

(defvar zettel-workspace-roster--unshowable nil
  "The last selection the frame could not show, as (NAME . SHOWN), or nil.
Set by `zettel-workspace-roster-move-frame' when it rolls a selection back, and
cleared by its next successful move, so a selection that cannot be shown
and cannot be rolled back (the frame stands on no workspace) is reported
once, not on every roster push that still names it.")

(defun zettel-workspace-roster--unshowable-cause (name)
  "Return why the frame cannot show workspace NAME, or nil when it can.
`(:arm :no-perspective)' when the workspace system is up and NAME holds a
tab with no perspective behind it: zettel kills a tab\='s perspective
only in its own teardown, and refuses every other kill
\(`zettel-workspace--ws-refuse-unasked-persp-kill'), so a missing one is a
violated invariant, reported at its origin and never re-created here."
  (and (zettel-workspace--ws-system-available-p)
       (not (zettel-workspace--ws-persp-exists-p name))
       (list :arm :no-perspective)))

(defun zettel-workspace-roster-move-frame (name)
  "Move the frame to workspace NAME, landing in its input window.
The one way the frame moves to a selected workspace: the roster's follow
\(`zettel-workspace-roster-apply-current') and Emacs's own switch request, which
moves the frame at once rather than after the daemon's answer and push
\(`zettel-workspace-host-request-switch').  Bound as a follow, so the activation
is never counted as a second switch (`zettel-workspace-host--editor-switches').

THE MOVE HAS EXACTLY TWO OUTCOMES, so the daemon's selection never settles
on a workspace the frame does not show: the frame shows NAME and this
answers t, or the frame cannot (`zettel-workspace-roster--unshowable-cause', or
the switch signals) and the selection is rolled back onto the workspace
the frame still shows (`zettel-workspace-roster--roll-back'), answering nil.
The failure is handled here and not signalled, so the roster push that
carried the selection still applies whole."
  (let* ((shown (zettel-workspace--ws-current-name))
         (cause (zettel-workspace-roster--unshowable-cause name)))
    (cond
     ((equal zettel-workspace-roster--unshowable (cons name shown))
      (zettel-workspace--log name "elisp.roster.selection-still-unshowable: ws={ws} shown={shown}"
                       :ws name :shown shown)
      nil)
     (t
      (unless cause
        (condition-case err
            (let ((zettel-workspace-roster-following t))
              (zettel-workspace--ws-switch name))
          (error
           (setq cause (list :arm :switch-failed
                             :value (list :error (error-message-string err)))))))
      (if cause
          (progn
            (zettel-workspace-roster--roll-back name shown cause)
            nil)
        (setq zettel-workspace-roster--unshowable nil)
        ;; LAND IN THE INPUT WINDOW AT ONCE, before the next redisplay, rather
        ;; than only on the deferred switch pass: a frame redisplayed with the
        ;; webview selected hands the page a focus event and a repaint from
        ;; blank -- the flash keyboard switches showed and sidebar ones did not.
        (zettel-workspace--maybe-autoselect-input name)
        t)))))

(defun zettel-workspace-roster--roll-back (name shown cause)
  "Report the frame could not show NAME for CAUSE, and roll back to SHOWN.
The selection goes back to SHOWN.  Recorded ONCE, at ERROR, with both
workspaces and both ids (`elisp.roster.selection-rolled-back'), and told
in the echo area.  The selection goes back through
`zettel-workspace-host-roll-back-selection'; when
SHOWN is no workspace the daemon knows there is nothing to put it back on,
which the record says (`shown-id=none').  Either way the pair is remembered
\(`zettel-workspace-roster--unshowable'), so the pushes still naming NAME add
nothing to the log."
  (let* ((unshown-ref (zettel-workspace--ws-get name :ref))
         (shown-ref (and shown (zettel-workspace-host-ref shown))))
    (setq zettel-workspace-roster--unshowable (cons name shown))
    (zettel-workspace--error name "elisp.roster.selection-rolled-back: ws={ws} id={id} shown={shown} shown-id={shown_id} cause={cause}"
                       :ws name :id (or (plist-get unshown-ref :id) "none")
                       :shown (or shown "none") :shown_id (or (plist-get shown-ref :id) "none")
                       :cause (prin1-to-string cause))
    (message "[zettel] Could not show %s, so the selection stays on %s" name (or shown "no workspace"))
    (when (and shown-ref unshown-ref)
      (zettel-workspace-host-roll-back-selection shown unshown-ref cause))))

;;;; ---- The finish edge --------------------------------------------------

(defun zettel-workspace-roster--finish-edge-p (previous current)
  "Return non-nil when PREVIOUS to CURRENT is the finish edge.
Both halves are required: a first sighting (PREVIOUS nil) is not an
edge, and neither is a move within the running set."
  (and (memq previous zettel-workspace-roster-running-statuses)
       (memq current zettel-workspace-roster-settled-statuses)
       t))

(defun zettel-workspace-roster--walk-status-transitions (entries fn)
  "Call FN once per row of ENTRIES with that row\='s status transition.
ENTRIES are the push\='s walk (`zettel-workspace-roster-walk'), taken once by
`zettel-workspace-roster-apply' for every reader of the push.

FN receives a plist `(:row ROW :id ID :ws WS :scope SCOPE :previous
PREVIOUS :current CURRENT)\=', where PREVIOUS is the arm the last accepted
push carried for the row (nil on a first sighting), WS is the tab\='s
workspace or nil when no tab exists for the id yet, and SCOPE is the log
sink to attribute a record about the row to.

EVERY ROW'S WS IS READ FROM THE REGISTRY AS IT STOOD WHEN THE WALK BEGAN
\(`zettel-workspace--ws-ref-id-table'), one scan for the whole push rather than
one per row: the push is applied against one registry, and no FN opens or
closes a tab.

THE ONE PLACE A PUSH IS COMPARED AGAINST THE ONE BEFORE IT.  Both
readers of that comparison — the FINISH EDGE and the STATUS CHANGE —
walk through here, so there is one answer to \"what changed in this
push\" rather than two tables drifting apart.  It must run BEFORE
`zettel-workspace-roster--record-statuses\=', which is what makes this push\='s
arms the next push\='s PREVIOUS."
  (let ((names (zettel-workspace--ws-ref-id-table)))
    (dolist (entry entries)
      (let* ((row (plist-get entry :row))
             (id (zettel-workspace-roster-row-id row))
             (current (zettel-workspace-roster-row-status row))
             (previous (gethash id zettel-workspace-roster--status-by-id))
             (ws (gethash id names))
             (scope (if ws
                        ws
                      '(:zettel-workspace-central
                        "a roster row without a tab has no workspace sink"))))
        (funcall fn (list :row row :id id :ws ws :scope scope
                          :previous previous :current current))))))

(defun zettel-workspace-roster--run-finish-edges (entries)
  "Run `zettel-workspace-roster-finish-functions' for every finish edge in ENTRIES.
Returns the workspaces whose rows crossed the edge."
  (let ((fired nil))
    (zettel-workspace-roster--walk-status-transitions
     entries
     (lambda (transition)
       (let ((id (plist-get transition :id))
             (ws (plist-get transition :ws))
             (scope (plist-get transition :scope))
             (previous (plist-get transition :previous))
             (current (plist-get transition :current)))
         (if (zettel-workspace-roster--finish-edge-p previous current)
             (if ws
                 (progn
                   (zettel-workspace--info ws "elisp.roster.finish-edge: ws={ws} from={from} to={to}"
                                     :ws ws :from previous :to current)
                   (push ws fired)
                   (run-hook-with-args 'zettel-workspace-roster-finish-functions ws))
               (zettel-workspace--log scope "elisp.roster.finish-edge: no tab id={id} from={from} to={to}"
                                :id id :from previous :to current))
           ;; A row whose arm did not move is no change, and every push walks
           ;; every row: only a row that moved is recorded.
           (unless (equal previous current)
             (zettel-workspace--log scope "elisp.roster.status: id={id} from={from} to={to} edge=nil"
                              :id id :from previous :to current))))))
    (nreverse fired)))

(defun zettel-workspace-roster--record-drawn-statuses (entries)
  "Record, at INFO, every row of ENTRIES whose drawn status arm changed.

The tab paints a workspace from the arm this push carries, so a row whose
arm differs from the one the last accepted push left — a first sighting
included — is a tab now drawing something else.  That change is stated on
the record, with the arm it replaced, so the tab\='s drawn status can be
read back beside the footer\='s and the rail\='s (owner\='s report,
2026-10-08: the footer and the tab disagreed, and only the daemon\='s side
of it was on the record).  A row whose arm did not move says nothing.

Must run BEFORE `zettel-workspace-roster--record-statuses\=', like every reader
of the comparison."
  (zettel-workspace-roster--walk-status-transitions
   entries
   (lambda (transition)
     (let ((previous (plist-get transition :previous))
           (current (plist-get transition :current)))
       (unless (eq previous current)
         (zettel-workspace--info (plist-get transition :scope)
                           "elisp.roster.drawn-status: id={id} from={from} to={to}"
                           :id (plist-get transition :id) :from previous :to current))))))

(defun zettel-workspace-roster--run-status-changes (entries)
  "Run `zettel-workspace-roster-status-change-functions' per changed arm in
ENTRIES.

A CHANGE is a row whose arm differs from the arm the last accepted push
carried for it.  A FIRST SIGHTING is not a change — there is no previous
status for the row to have moved away from — which is exactly the rule
the daemon applies to the same edge, so the two cannot disagree about
what counts as new activity.

Returns the workspaces whose status changed."
  (let ((changed nil))
    (zettel-workspace-roster--walk-status-transitions
     entries
     (lambda (transition)
       (let ((ws (plist-get transition :ws))
             (previous (plist-get transition :previous))
             (current (plist-get transition :current)))
         (when (and ws previous (not (eq previous current)))
           (push ws changed)
           (run-hook-with-args 'zettel-workspace-roster-status-change-functions
                               ws previous current)))))
    (nreverse changed)))

(defun zettel-workspace-roster--run-viewed-clears (entries)
  "Run `zettel-workspace-roster-viewed-cleared-functions' per cleared viewed
marker.
A CLEAR is a row of ENTRIES that carried the marker in the previous
accepted push and does not carry it now.  Only rows with a tab fire.
Returns the workspaces whose marker cleared."
  (let ((cleared nil))
    (dolist (entry entries)
      (let* ((row (plist-get entry :row))
             (id (zettel-workspace-roster-row-id row)))
        (when (and (gethash id zettel-workspace-roster--viewed-by-id)
                   (not (zettel-workspace-roster-row-viewed-p row)))
          (let ((ws (zettel-workspace--ws-by-ref-id id)))
            (if (not ws)
                (zettel-workspace--log '(:zettel-workspace-central "a roster push spans every workspace")
                                 "elisp.roster.viewed-cleared: no tab id={id}" :id id)
              (zettel-workspace--log ws "elisp.roster.viewed-cleared: ws={ws} id={id}" :ws ws :id id)
              (push ws cleared)
              (run-hook-with-args 'zettel-workspace-roster-viewed-cleared-functions ws))))))
    (nreverse cleared)))

(defun zettel-workspace-roster--record-viewed (entries &optional keep)
  "Replace the previous-viewed table from ENTRIES, keyed by ref id.
KEEP non-nil records ENTRIES over the table and leaves the other rows in it."
  (unless keep (clrhash zettel-workspace-roster--viewed-by-id))
  (dolist (entry entries)
    (let ((row (plist-get entry :row)))
      (puthash (zettel-workspace-roster-row-id row)
               (zettel-workspace-roster-row-viewed-p row)
               zettel-workspace-roster--viewed-by-id))))

;;;; ---- The reactions ----------------------------------------------------

(defun zettel-workspace-roster-echo-finished (ws)
  "Reaction (1): the cross-workspace echo for WS.
Only when WS is NOT the selected tab: a user standing in the workspace
already has the footer's activity line telling them."
  (if (zettel-workspace--current-ws-p ws)
      (zettel-workspace--log ws "elisp.roster.echo: skipped ws={ws} reason=selected" :ws ws)
    (zettel-workspace--log ws "elisp.roster.echo: ws={ws}" :ws ws)
    (message "Agent finished in workspace: %s" ws)))

(defun zettel-workspace-roster-refresh-magit (ws)
  "Reaction (2): refresh any magit-status buffer on WS's directory.
The turn ended, so the worktree the user is looking at has probably
changed underneath their status buffer."
  (zettel-workspace--refresh-magit-status-for-dir (zettel-workspace--ws-get ws :dir) ws))

(add-hook 'zettel-workspace-roster-finish-functions #'zettel-workspace-roster-echo-finished)
(add-hook 'zettel-workspace-roster-finish-functions #'zettel-workspace-roster-refresh-magit)

;;;; ---- The push ---------------------------------------------------------

(defun zettel-workspace-roster--index (entries &optional keep)
  "Replace the row index from ENTRIES, keyed by ref id.
KEEP non-nil adds ENTRIES to the index and leaves the other rows in it, for
a push that changed only some rows (`zettel-workspace-roster--apply-rows')."
  (unless keep (clrhash zettel-workspace-roster--rows-by-id))
  (dolist (entry entries)
    (let ((row (plist-get entry :row)))
      (puthash (zettel-workspace-roster-row-id row) row zettel-workspace-roster--rows-by-id))))

(defun zettel-workspace-roster--held-revision ()
  "Return the revision of the view the STANDING stream served, or nil.
Nil when no view is held, when no stream stands, or when the view came
from a stream that is no longer the standing one
\(`zettel-workspace-roster--view-stream'): revisions are one daemon\='s count,
so another stream\='s revision says nothing about this one\='s.  The one
place a held revision is read, for the selection
\(`zettel-workspace-roster-apply-current') and the answer rows
\(`zettel-workspace-roster-note-row') alike."
  (and zettel-workspace-roster-view
       zettel-workspace-roster--stream
       (eq zettel-workspace-roster--view-stream zettel-workspace-roster--stream)
       (or (plist-get zettel-workspace-roster-view :revision) 0)))

(defun zettel-workspace-roster-note-row (row revision)
  "Index ROW, taken from the daemon's roster REVISION, when it is newer.
An OpenTabs answer carries the row as of the answer (open-tabs.el), so the
tab it opens is drawn with its true status rather than the last push's.
The answer and the roster ride separate streams: a row from a revision the
last applied roster already reached is older or the same, and indexing it
would roll a status back, so it is kept out.  A view the standing stream
did not serve reached nothing (`zettel-workspace-roster--held-revision').
Answers t when indexed."
  (let ((held (or (zettel-workspace-roster--held-revision) 0)))
    (if (<= revision held)
        (progn
          (zettel-workspace--log '(:zettel-workspace-central "roster reconciliation spans every workspace")
                           "elisp.roster.answer-row-kept: id={id} revision={revision} held={held}"
                           :id (zettel-workspace-roster-row-id row) :revision revision :held held)
          nil)
      (puthash (zettel-workspace-roster-row-id row) row zettel-workspace-roster--rows-by-id)
      (zettel-workspace--info '(:zettel-workspace-central "roster reconciliation spans every workspace")
                        "elisp.roster.answer-row-indexed: id={id} revision={revision} held={held}"
                        :id (zettel-workspace-roster-row-id row) :revision revision :held held)
      t)))

(defun zettel-workspace-roster--record-statuses (entries &optional keep)
  "Replace the previous-status table from ENTRIES, keyed by ref id.
KEEP non-nil records ENTRIES over the table and leaves the other rows in it."
  (unless keep (clrhash zettel-workspace-roster--status-by-id))
  (dolist (entry entries)
    (let ((row (plist-get entry :row)))
      (puthash (zettel-workspace-roster-row-id row)
               (zettel-workspace-roster-row-status row)
               zettel-workspace-roster--status-by-id))))

(defun zettel-workspace-roster-apply (roster &optional stream)
  "Apply ROSTER: index it, reconcile the tabs, fire the edges, run the hooks.
STREAM is the stream that served ROSTER, nil naming the standing one; it
is recorded as the view\='s (`zettel-workspace-roster--view-stream').
A push that DECODES but violates an invariant this file relies on — two
rows sharing one ref id, or a tab numbered out of its place
\(`zettel-workspace-roster--misnumbered') — is logged at ERROR and DROPPED
whole: the tab identity or its number would be ambiguous, and
half-applying it would be worse than ignoring it.  Malformed pushes
never reach here at all; rpc.el drops those.  Returns the tab names in
order, or nil when the push was dropped."
  (let* ((entries (zettel-workspace-roster-walk roster))
         (duplicate (zettel-workspace-roster--duplicate-id entries))
         (misnumbered (and (not duplicate) (zettel-workspace-roster--misnumbered entries))))
    (cond
     (duplicate
      (zettel-workspace--error '(:zettel-workspace-central
                           "duplicate roster identity is ambiguous across workspaces")
                         "elisp.roster.push: dropped reason=duplicate-ref-id id={id} rows={rows}"
                         :id duplicate :rows (length entries))
      nil)
     (misnumbered
      (zettel-workspace--error '(:zettel-workspace-central
                           "a tab numbered out of its place would number one workspace two ways")
                         "elisp.roster.push: dropped reason=misnumbered-tab id={id} number={number}"
                         :id (zettel-workspace-roster-row-id (plist-get misnumbered :row))
                         :number (zettel-workspace-roster-tab-number (plist-get misnumbered :tab)))
      nil)
     (t
      (zettel-workspace-roster--index entries)
      (zettel-workspace-roster--index-entries entries)
      (setq zettel-workspace-roster-view roster
            zettel-workspace-roster--view-stream (or stream zettel-workspace-roster--stream)
            zettel-workspace-roster--view-address (and zettel-workspace-roster--view-stream
                                                 (gethash zettel-workspace-roster--view-stream
                                                          zettel-workspace-roster--stream-addresses))
            zettel-workspace-roster--pushed-at (float-time))
      (let ((order (zettel-workspace-roster-reconcile roster)))
        ;; THE SELECTION FIRST, right after the tabs it needs exist: the edge
        ;; and status hooks below repaint and notify, and a switch the user
        ;; is waiting on must not queue behind them.
        (zettel-workspace-roster-apply-current)
        (zettel-workspace-roster--run-finish-edges entries)
        ;; BEFORE the statuses are recorded: this compares against the arms
        ;; the LAST push left behind, which the record below replaces.
        (zettel-workspace-roster--run-status-changes entries)
        (zettel-workspace-roster--record-drawn-statuses entries)
        (zettel-workspace-roster--record-statuses entries)
        ;; Same rule for the viewed marker: edge first, then record.
        (zettel-workspace-roster--run-viewed-clears entries)
        (zettel-workspace-roster--record-viewed entries)
        (run-hook-with-args 'zettel-workspace-roster-update-functions roster)
        (zettel-workspace--log '(:zettel-workspace-central "a roster push spans every workspace")
                         "elisp.roster.push: applied rows={rows} tabs={tabs}"
                         :rows (length entries) :tabs (length order))
        order)))))

(defun zettel-workspace-roster--assemble (streams)
  "Return the one roster plist STREAMS, `zettel-workspace-roster--streams',
assemble.
The workspaces stream='s keys, then `:finished', `:recently-merged' and
the push='s `:revision' (`zettel-workspace-roster-view')."
  (append (list :revision (plist-get streams :revision)
                :finished (plist-get streams :finished)
                :recently-merged (plist-get streams :recently-merged))
          (plist-get streams :workspaces)))

;;;; ---- The rows: joined to the tree, changed one at a time ---------------
;;
;; THE TREE AND THE ROWS TRAVEL APART (`frontend.v1.RosterPush'): the
;; workspaces tree states structure with each row reduced to its identity,
;; and each row's content rides in the push's `rows'.  The held roster is the
;; JOINED tree, every node carrying its whole row, so every reader below this
;; section reads the shape it always did.

(defvar zettel-workspace-roster--entries-by-id (make-hash-table :test 'equal)
  "The held view\='s walk entry of every row, by ref id.
Entries are what the edge readers take, and a row change replaces one
entry\='s `:row' in place, so this is the whole cost of finding it
\(`zettel-workspace-roster--apply-rows').  Rebuilt by every full apply.")

(defun zettel-workspace-roster--index-entries (entries)
  "Replace `zettel-workspace-roster--entries-by-id' from ENTRIES."
  (clrhash zettel-workspace-roster--entries-by-id)
  (dolist (entry entries)
    (puthash (zettel-workspace-roster-row-id (plist-get entry :row)) entry
             zettel-workspace-roster--entries-by-id)))

(defun zettel-workspace-roster--tree-nodes (workspaces)
  "Return every open and backlog node of the WORKSPACES tree, in walk order.
A node is the list row type (`RosterOpenRow', `RosterBacklogRow') holding the
shared `:row', so replacing a node\='s `:row' replaces the row wherever the
tree is read."
  (let ((acc nil))
    (cl-labels ((visit (nodes)
                  (dolist (node nodes)
                    (push node acc)
                    (visit (zettel-workspace-roster-row-kin node)))))
      (visit (plist-get (plist-get workspaces :repository) :spaces))
      (visit (plist-get (plist-get (plist-get workspaces :backlog) :backlog-rows) :rows)))
    (nreverse acc)))

(defun zettel-workspace-roster--table-by (key items)
  "Return an `equal' hash of ITEMS, each under what KEY answers for it.
When two items share a key, the later one is kept.  The one shape every
roster table built from a list shares."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (item items)
      (puthash (funcall key item) item table))
    table))

(defun zettel-workspace-roster--nodes-table (workspaces)
  "Return the hash of the WORKSPACES tree\='s nodes, by their rows\=' ref id."
  (zettel-workspace-roster--table-by (lambda (node) (zettel-workspace-roster-row-id (plist-get node :row)))
                               (zettel-workspace-roster--tree-nodes workspaces)))

(defun zettel-workspace-roster--rows-table (rows)
  "Return the hash of the whole ROWS a push carries, by ref id."
  (zettel-workspace-roster--table-by #'zettel-workspace-roster-row-id rows))

(defun zettel-workspace-roster--join-tree (workspaces rows held-nodes)
  "Fill every node of the WORKSPACES tree with the whole row of its identity.
ROWS is the hash of the rows the push carries; a node ROWS has no row for
takes the row HELD-NODES (a hash of the held tree\='s nodes, or nil) holds.
The tree is a push\='s own fresh decode, so its nodes are filled in place.
Returns the ids of the nodes no row could be found for, nil when every
node was filled."
  (let ((missing nil))
    (dolist (node (zettel-workspace-roster--tree-nodes workspaces))
      (let* ((id (zettel-workspace-roster-row-id (plist-get node :row)))
             (row (or (gethash id rows)
                      (and held-nodes (plist-get (gethash id held-nodes) :row)))))
        (if row
            (plist-put node :row row)
          (push id missing))))
    (nreverse missing)))

(defun zettel-workspace-roster--tab-facts (row)
  "Return the facts of ROW that the tab reconcile reads, as one comparable list.
A row change that leaves these as they were cannot change a tab, its name,
its order or its visibility (`zettel-workspace-roster-desired-tabs'), so it
skips
the reconcile walk."
  (list (zettel-workspace-roster-row-finished-p row)
        (zettel-workspace-roster-row-name row)
        (plist-get row :visibility)
        (zettel-workspace-roster-row-availability row)
        (zettel-workspace-roster-row-ref row)
        (zettel-workspace-roster-row-visible-p row)))

(defun zettel-workspace-roster--refuse-row-content-missing (id revision)
  "Log at ERROR that the push at REVISION lists ID with no row content; answer nil."
  (zettel-workspace--error '(:zettel-workspace-central "a roster push spans every workspace")
                     "elisp.roster.push: refused reason=row-content-missing id={id} revision={revision}"
                     :id id :revision revision)
  nil)

(defun zettel-workspace-roster--refuse-row-not-in-tree (id revision)
  "Log at ERROR that the push at REVISION names row ID no node holds; answer nil."
  (zettel-workspace--error '(:zettel-workspace-central "a roster push spans every workspace")
                     "elisp.roster.push: refused reason=row-not-in-tree id={id} revision={revision}"
                     :id id :revision revision)
  nil)

(defun zettel-workspace-roster--reopen (stream)
  "Open the roster stream again on the connection STREAM rode.
A change the roster held cannot take is answered by a new subscription,
whose first push is whole, never by a repair of what is held.  A STREAM
that is no longer the standing one is stale: a re-subscription already
replaced it."
  (if (and (eq stream zettel-workspace-roster--stream) zettel-workspace-roster--stream-conn)
      (zettel-workspace-roster-subscribe zettel-workspace-roster--stream-conn)
    (zettel-workspace--log '(:zettel-workspace-central "the roster stream spans workspaces")
                     "elisp.roster.reopen-skipped: stale={stale}"
                     :stale (if (eq stream zettel-workspace-roster--stream) "no-connection" "stale-stream"))))

(defun zettel-workspace-roster--complete-streams (held push)
  "Return HELD, the streams of the standing subscription, with PUSH\='s other
streams laid over it: the recently merged summary and the finished rows it
carries.  The tree and the revision are the caller\='s."
  (let ((streams (copy-sequence held)))
    (dolist (key '(:recently-merged :finished))
      (when (plist-get push key)
        (setq streams (plist-put streams key (plist-get push key)))))
    streams))

(defun zettel-workspace-roster--apply-rows (push held)
  "Apply PUSH, a change that carries rows and no tree, to the HELD streams.
THE APPLY IS PROPORTIONAL TO THE ROWS PUSH CARRIES, never to the roster:
each row replaces its node\='s and its entry\='s in place, the edges run for
those entries alone, and the tables take them without being rebuilt.  The
reconcile walk is skipped, which is sound exactly when every carried row
leaves its `zettel-workspace-roster--tab-facts' as they were.

Answers `:applied', or `:full' when the push needs the full apply (a row
whose tab facts moved, a closed stream, a view that is not the held
streams\=' own), with nothing touched, or nil when the push is refused
\(a row the tree does not list)."
  (let* ((nodes (plist-get held :nodes))
         (rows (plist-get push :rows))
         (verdict :applied))
    (dolist (row rows)
      (let* ((id (zettel-workspace-roster-row-id row))
             (node (gethash id nodes))
             (entry (gethash id zettel-workspace-roster--entries-by-id)))
        (cond
         ((null node)
          (setq verdict
                (zettel-workspace-roster--refuse-row-not-in-tree id (plist-get push :revision))))
         ((or (null entry)
              (not (equal (zettel-workspace-roster--tab-facts row)
                          (zettel-workspace-roster--tab-facts (plist-get node :row)))))
          (when verdict (setq verdict :full))))))
    (when (eq verdict :applied)
      (let ((changed nil))
        (dolist (row rows)
          (let* ((id (zettel-workspace-roster-row-id row))
                 (entry (gethash id zettel-workspace-roster--entries-by-id)))
            (plist-put (gethash id nodes) :row row)
            (plist-put entry :row row)
            (push entry changed)))
        (setq changed (nreverse changed))
        (zettel-workspace-roster--run-finish-edges changed)
        (zettel-workspace-roster--run-status-changes changed)
        (zettel-workspace-roster--record-drawn-statuses changed)
        (zettel-workspace-roster--run-viewed-clears changed)
        (zettel-workspace-roster--index changed t)
        ;; The open entries carry the rows just replaced in place, under the
        ;; same view: the index no longer describes it.
        (setq zettel-workspace-roster--open-index nil)
        (zettel-workspace-roster--record-statuses changed t)
        (zettel-workspace-roster--record-viewed changed t)))
    verdict))

(defun zettel-workspace-roster--take-streams (push stream held)
  "Record the HELD streams with PUSH\='s other streams and revision laid over them.
Returns the new streams plist for STREAM and stores it as
`zettel-workspace-roster--streams'."
  (let ((streams (zettel-workspace-roster--complete-streams held push)))
    (setq streams (plist-put streams :stream stream)
          streams (plist-put streams :revision (plist-get push :revision)))
    (setq zettel-workspace-roster--streams streams)))

(defun zettel-workspace-roster--apply-whole (push stream)
  "Apply PUSH, a whole roster, as STREAM\='s first or replacing push.
It must carry every stream and a row for every node of its tree, or it is
refused whole with the held snapshots and the view untouched."
  (let ((missing (seq-remove (lambda (key) (plist-get push key))
                             zettel-workspace-roster-stream-keys)))
    (if missing
        (progn (zettel-workspace--error '(:zettel-workspace-central "a roster push spans every workspace")
         "elisp.roster.push: refused reason=first-push-incomplete missing={missing} revision={revision}"
         :missing (prin1-to-string missing) :revision (plist-get push :revision)) nil)
      (let* ((workspaces (plist-get push :workspaces))
             (unjoined (zettel-workspace-roster--join-tree
                        workspaces (zettel-workspace-roster--rows-table (plist-get push :rows)) nil)))
        (if unjoined
            (zettel-workspace-roster--refuse-row-content-missing (car unjoined) (plist-get push :revision))
          (let ((streams (list :stream stream :revision (plist-get push :revision)
                               :nodes (zettel-workspace-roster--nodes-table workspaces))))
            (dolist (key zettel-workspace-roster-stream-keys)
              (setq streams (plist-put streams key (plist-get push key))))
            (setq zettel-workspace-roster--streams streams)
            (zettel-workspace--log '(:zettel-workspace-central "a roster push spans every workspace")
                             "elisp.roster.push: streams revision={revision} carried={carried}"
                             :revision (plist-get push :revision)
                             :carried (prin1-to-string zettel-workspace-roster-stream-keys))
            (zettel-workspace-roster-apply (zettel-workspace-roster--assemble streams) stream)))))))

(defun zettel-workspace-roster--apply-change (push stream held base)
  "Apply PUSH, a change to the push whose revision is BASE, over HELD.
HELD is STREAM\='s held streams, or nil when STREAM holds none.  A change
whose BASE is not HELD\='s revision cannot be applied to what is held: it is a
gap, logged at ERROR, and the stream is opened again
\(`zettel-workspace-roster--reopen'), whose first push is whole."
  (cond
   ((or (null held) (not (equal base (plist-get held :revision))))
    (progn (zettel-workspace--error '(:zettel-workspace-central "a roster push spans every workspace")
     "elisp.roster.push: gap reason=base-not-held base={base} held={held} revision={revision}"
     :base base :held (if held (plist-get held :revision) "nothing")
     :revision (plist-get push :revision)) nil)
    (zettel-workspace-roster--reopen stream)
    nil)
   (t
    (let ((tree (plist-get push :workspaces)))
      (cond
       (tree
        (let* ((rows (zettel-workspace-roster--rows-table (plist-get push :rows)))
               (unjoined (zettel-workspace-roster--join-tree tree rows (plist-get held :nodes)))
               (nodes (and (null unjoined) (zettel-workspace-roster--nodes-table tree)))
               (stranger (and nodes (cl-find-if (lambda (id) (null (gethash id nodes)))
                                                (hash-table-keys rows)))))
          (cond
           (unjoined
            (zettel-workspace-roster--refuse-row-content-missing (car unjoined) (plist-get push :revision)))
           (stranger
            (zettel-workspace-roster--refuse-row-not-in-tree stranger (plist-get push :revision)))
           (t
            (let ((streams (zettel-workspace-roster--take-streams push stream held)))
              (setq streams (plist-put streams :workspaces tree)
                    streams (plist-put streams :nodes nodes))
              (setq zettel-workspace-roster--streams streams)
              (zettel-workspace-roster--log-change push)
              (zettel-workspace-roster-apply (zettel-workspace-roster--assemble streams) stream))))))
       (t
        (let ((verdict (if (and (null (plist-get push :finished))
                                (equal (plist-get zettel-workspace-roster-view :revision)
                                       (plist-get held :revision))
                                (eq zettel-workspace-roster--view-stream stream))
                           (zettel-workspace-roster--apply-rows push held)
                         :full)))
          (pcase verdict
            (:applied
             (let ((streams (zettel-workspace-roster--take-streams push stream held)))
               (zettel-workspace-roster--log-change push)
               (setq zettel-workspace-roster-view
                     (plist-put (plist-put zettel-workspace-roster-view :revision (plist-get push :revision))
                                :recently-merged (plist-get streams :recently-merged)))
               (setq zettel-workspace-roster--pushed-at (float-time))
               (run-hook-with-args 'zettel-workspace-roster-update-functions zettel-workspace-roster-view)
               (zettel-workspace--log '(:zettel-workspace-central "a roster push spans every workspace")
                                "elisp.roster.push: rows-applied rows={rows} revision={revision}"
                                :rows (length (plist-get push :rows))
                                :revision (plist-get push :revision))
               (plist-get zettel-workspace-roster-view :revision)))
            (:full
             (let ((nodes (plist-get held :nodes)))
               (if (cl-find-if (lambda (row) (null (gethash (zettel-workspace-roster-row-id row) nodes)))
                               (plist-get push :rows))
                   (zettel-workspace-roster--refuse-row-not-in-tree (zettel-workspace-roster-row-id
                         (cl-find-if (lambda (row) (null (gethash (zettel-workspace-roster-row-id row) nodes)))
                                     (plist-get push :rows))) (plist-get push :revision))
                 ;; The rows replace their nodes in the held tree, and the tree is applied whole.
                 (dolist (row (plist-get push :rows))
                   (plist-put (gethash (zettel-workspace-roster-row-id row) nodes) :row row))
                 (let ((streams (zettel-workspace-roster--take-streams push stream held)))
                   (zettel-workspace-roster--log-change push)
                   (zettel-workspace-roster-apply (zettel-workspace-roster--assemble streams) stream)))))
            (_ nil)))))))))

(defun zettel-workspace-roster--log-change (push)
  "Record PUSH, a change, at INFO's sibling rung: what it carried."
  (zettel-workspace--log '(:zettel-workspace-central "a roster push spans every workspace")
                   "elisp.roster.push: change revision={revision} tree={tree} rows={rows}"
                   :revision (plist-get push :revision)
                   :tree (if (plist-get push :workspaces) "carried" "unchanged")
                   :rows (length (plist-get push :rows))))

(defun zettel-workspace-roster-apply-push (push &optional stream)
  "Apply PUSH, a decoded `RosterPush' received on STREAM (nil: the standing one).
THE PUSH IS ONE OF TWO FORMS, its `:basis' (`frontend.v1.RosterPush'):

- WHOLE replaces everything held.  It must carry every stream and a row
  for every node of its tree; one that does not is a contract breach,
  logged at ERROR and REFUSED whole, the snapshots and the view untouched.
- A CHANGE applies to the push whose revision is its base, and only to it:
  a subscription holding any other revision (or none) cannot apply it, so
  the stream is opened again (`zettel-workspace-roster--reopen') and its first
  push is whole.  A change replaces the streams it carries, the tree when
  it carries one, and each row it carries by identity.  One that carries
  rows and no tree touches those rows alone
  (`zettel-workspace-roster--apply-rows').

The held snapshots (`zettel-workspace-roster--streams') are this
subscription='s.
A complete push replaces them, and their assembly
(`zettel-workspace-roster--assemble') is then applied as one roster
(`zettel-workspace-roster-apply'), whose own invariants may still drop it.
Returns what `zettel-workspace-roster-apply' returns, or nil when refused."
  (let* ((stream (or stream zettel-workspace-roster--stream))
         (held (and zettel-workspace-roster--streams
                    (eq (plist-get zettel-workspace-roster--streams :stream) stream)
                    zettel-workspace-roster--streams))
         (basis (plist-get push :basis)))
    (pcase (plist-get basis :arm)
      (:whole (zettel-workspace-roster--apply-whole push stream))
      (:change (zettel-workspace-roster--apply-change
                push stream held (plist-get (plist-get basis :value) :base-revision)))
      (arm (progn (zettel-workspace--error '(:zettel-workspace-central "a roster push spans every workspace")
            "elisp.roster.push: refused reason=no-basis arm={arm} revision={revision}"
            :arm (prin1-to-string arm) :revision (plist-get push :revision)) nil)))))

(defvar zettel-workspace-roster--ending-stream nil
  "The roster stream that carried the planned ending, or nil.
Its daemon is standing down in a PLANNED exit and the frame was the
stream\='s last (`DaemonStreamEnding'), so the clean end that follows is
recorded at INFO rather than as a stream the producer dropped.")

(defun zettel-workspace-roster-on-push (push &optional stream)
  "Handle one decoded WatchWorkspaceRoster PUSH received on STREAM.
THE ARM IS WHAT THE FRAME CARRIES: `:streams' is a push of the roster\='s
streams (`zettel-workspace-roster-apply-push'), and `:ending' marks STREAM (nil:
the standing one) as ending on purpose.  Any other arm is a contract
breach, recorded at ERROR and not applied."
  (pcase (plist-get push :arm)
    (:streams
     (let ((request-id (zettel-workspace--next-log-request-id)))
       (zettel-workspace--with-log-context
        zettel-workspace--global-log-scope request-id
        (lambda () (zettel-workspace-roster-apply-push (plist-get push :value) stream)))))
    (:ending
     (setq zettel-workspace-roster--ending-stream (or stream zettel-workspace-roster--stream))
     (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                       "elisp.roster.stream-ending"))
    (arm
     (zettel-workspace--error '(:zettel-workspace-central "the roster stream spans workspaces")
                        "elisp.roster.unknown-push arm={arm} push={push}" :arm (prin1-to-string arm) :push (prin1-to-string push)))))

(defvar zettel-workspace-roster--accepted nil
  "The roster stream whose subscription the daemon ACCEPTED, or nil.
Only a stream that was accepted and then lost is re-subscribed at once:
one that died before its acceptance met a daemon that is not answering,
and re-dialing it from its own close would loop until the link\='s own
edge said so.")

(defun zettel-workspace-roster-on-close (reason &optional stream)
  "Handle the roster STREAM closing for REASON.
A cancel is Emacs's own graceful close.  A clean end after the stream
carried the planned ending (`zettel-workspace-roster--ending-stream') is the
daemon standing down on purpose: it is recorded at INFO and the roster
follows the live daemon.  Anything else is the producer dropping a
STANDING stream: it is recorded at ERROR, and the roster FOLLOWS THE
LIVE DAEMON (`zettel-workspace-roster--follow-live-daemon').

A close of a stream that is no longer the standing one is STALE: a
re-subscription already replaced it, and forgetting the stream that
stands now would leave the tabs with no roster at all.  STREAM nil means
the caller did not name the stream."
  (cond
   ((and stream (not (eq stream zettel-workspace-roster--stream)))
    (zettel-workspace--log '(:zettel-workspace-central "the roster stream spans workspaces")
                     "elisp.roster.stale-stream-close: reason={reason}" :reason (prin1-to-string reason)))
   (t
    (let ((closing (or stream zettel-workspace-roster--stream))
          (departing zettel-workspace-roster--stream-conn))
      (setq zettel-workspace-roster--stream nil
            zettel-workspace-roster--stream-conn nil)
      (zettel-workspace-host-forget-confirming "the roster stream closed")
      (pcase (car-safe reason)
        (:cancelled (zettel-workspace--log '(:zettel-workspace-central "the roster stream spans workspaces")
                                      "elisp.roster.stream-close: reason=cancelled"))
        ((and :ended (guard (and closing (eq closing zettel-workspace-roster--ending-stream))))
         ;; THE DAEMON SAID SO FIRST: the stream's last frame was the planned
         ;; ending, so this is a stand-down, not a fault -- INFO, and the same
         ;; follow of the live daemon a loss takes.
         (setq zettel-workspace-roster--ending-stream nil)
         (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                           "elisp.roster.stream-close: reason=planned-ending")
         (zettel-workspace-roster--follow-live-daemon stream departing))
        (:ended (zettel-workspace--error '(:zettel-workspace-central "the roster stream spans workspaces")
                                    "elisp.roster.stream-close: reason=ended-without-cancel — a standing stream the producer ended")
                (zettel-workspace-roster--follow-live-daemon stream))
        (_ (zettel-workspace--error '(:zettel-workspace-central "the roster stream spans workspaces")
                               "elisp.roster.stream-close: reason={reason}" :reason (prin1-to-string reason))
           (zettel-workspace-roster--follow-live-daemon stream)))))))

(defun zettel-workspace-roster--follow-live-daemon (lost &optional planned-on)
  "Re-subscribe the roster on the LIVE daemon after the stream LOST died.
PLANNED-ON is the connection LOST rode when it ended PLANNED, else nil.
Regression, 2026-09-27: a daemon exited under a standing roster stream
and nothing re-subscribed it unless the link itself went down or was
promoted -- the roster was left to those edges alone.  The live daemon is
the link='s (`zettel-workspace-link-live'), never an address this file keeps:

  - no link stands: the link-up edge subscribes the roster
    (`zettel-workspace-roster-on-link-up'), and nothing polls meanwhile;
  - LOST was never accepted: the daemon it dialed is not answering, and
    the link='s own edge (down then up, or a promotion) re-subscribes;
  - the live daemon announced its OWN ending -- LOST ended planned on it,
    or the link='s `WatchDaemon' carried the ending
    (`zettel-workspace-link-departing-p'): it is leaving, and the link='s own
edge
    re-subscribes on whatever serves next;
  - otherwise the roster is re-subscribed on the live daemon now.

Regression, 2026-10-03: a bounce='s announced stand-down ended the roster
stream before the link='s own, and the roster re-subscribed on the very
daemon that had just said it was leaving: `elisp.connect.dial-failed',
`elisp.connect.stream-error' and `elisp.roster.stream-close' at ERROR."
  (let ((live (and (fboundp 'zettel-workspace-link-live) (zettel-workspace-link-live))))
    (cond
     ((null live)
      (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                        "elisp.roster.resubscribe-awaiting-link"))
     ((not (and lost (eq lost zettel-workspace-roster--accepted)))
      (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                        "elisp.roster.resubscribe-awaiting-link-edge reason=never-accepted address={address}"
                        :address (prin1-to-string (zettel-workspace-connect-connection-address live))))
     ((and (fboundp 'zettel-workspace-link-departing-p)
           (zettel-workspace-link-departing-p live planned-on))
      (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                        "elisp.roster.resubscribe-awaiting-link-edge reason=daemon-departing address={address}"
                        :address (prin1-to-string (zettel-workspace-connect-connection-address live))))
     (t
      (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                        "elisp.roster.resubscribed-on-loss address={address}"
                        :address (prin1-to-string (zettel-workspace-connect-connection-address live)))
      (zettel-workspace-roster-subscribe live)))))

;;;; ---- The subscription -------------------------------------------------

(defun zettel-workspace-roster-subscribe (conn)
  "Subscribe to the roster on CONN, replacing any stream already standing.
SUBSCRIBED IS AN ACCEPTANCE: `elisp.roster.subscribed' is written from the
transport's ON-OPEN — the daemon's HTTP 200 header block — and not from
the spawn, because a roster stream that was never accepted will never
deliver the tabs."
  (when zettel-workspace-roster--stream
    (zettel-workspace--log '(:zettel-workspace-central "the roster stream spans workspaces")
                     "elisp.roster.subscribe: cancelling prior stream")
    (zettel-workspace-connect-stream-cancel zettel-workspace-roster--stream)
    (setq zettel-workspace-roster--stream nil))
  ;; THE CLOSE AND THE ACCEPTANCE NAME THEIR OWN STREAM, so a close that
  ;; lands after a re-subscription is recognized as stale.
  (let (stream)
    (setq stream
          (zettel-workspace-rpc-watch-workspace-roster
           conn (lambda (push) (zettel-workspace-roster-on-push push stream))
           (lambda (reason) (zettel-workspace-roster-on-close reason stream))
           (lambda ()
             (setq zettel-workspace-roster--accepted stream)
             ;; THE STREAM IS KEYED TO ITS DAEMON AT ITS ACCEPTANCE, before
             ;; any push it carries (`zettel-workspace-roster--view-address').
             (puthash stream (prin1-to-string (zettel-workspace-connect-connection-address conn))
                      zettel-workspace-roster--stream-addresses)
             (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                               "elisp.roster.subscribed method={method} address={address}"
                               :method (prin1-to-string "WatchWorkspaceRoster")
                               :address (prin1-to-string (zettel-workspace-connect-connection-address conn))))))
    (setq zettel-workspace-roster--stream stream
          zettel-workspace-roster--stream-conn conn))
  (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                    "elisp.roster.subscribe: opened")
  zettel-workspace-roster--stream)

(defun zettel-workspace-roster-on-link-up (conn)
  "Subscribe on CONN when the daemon link comes up.
Registered on `zettel-workspace-link-up-functions', which runs again after a
link-down/up, so the re-subscription is the same act as the first."
  (zettel-workspace--log '(:zettel-workspace-central "the roster stream spans workspaces")
                   "elisp.roster.link-up: subscribing")
  (zettel-workspace-roster-subscribe conn))

(defun zettel-workspace-roster-on-link-down (_conn)
  "Forget the roster stream when the link goes down.
The last view is KEPT: it is the newest thing anyone knows, and blanking
the tab bar on a reconnect would be a worse lie than a stale paint."
  (setq zettel-workspace-roster--stream nil
        zettel-workspace-roster--stream-conn nil)
  (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                    "elisp.roster.link-down: stream forgotten view-kept={view_kept}"
                    :view_kept (if zettel-workspace-roster-view "t" "nil")))

(defun zettel-workspace-roster-on-link-handover (_old new)
  "Move the roster onto NEW, the successor daemon, the moment it is ACCEPTED.
Registered on `zettel-workspace-link-handover-functions'.

THE ROSTER IS DAEMON-WIDE, SO IT FOLLOWS THE NEWEST DAEMON, NOT THE LAST
ONE TO EXIT.  Per-workspace streams stay on whichever daemon still serves
each workspace, but the roster rides one connection, and it used to stay
on the outgoing daemon until that daemon dropped its stream.  A handover
that never finished never dropped it: on 2026-10-12 the outgoing daemon
kept one workspace for nine hours, a relaunched Emacs attached to it, and
every roster it pushed carried a field the deploy\='s own elisp had
retired -- each push was refused whole, and no workspace loaded.  The
successor is the daemon the deploy reloaded this Emacs for, and both
read the one registry, so its roster is the one this Emacs can read."
  (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                    "elisp.roster.resubscribed-on-handover address={address}"
                    :address (prin1-to-string (zettel-workspace-connect-connection-address new)))
  (zettel-workspace-roster-subscribe new))

(defun zettel-workspace-roster-on-link-promote (_old new)
  "Re-subscribe the roster on NEW when the successor is PROMOTED to primary.
A promotion fires no up hooks -- by design, because every workspace was
already adopted onto the successor and re-registering the fleet would be
a lie.  The ROSTER is not adopted, though: a stream that rode the OLD
connection dies with it, so without this re-subscription Emacs comes out
of every blue-green rollout with no roster stream at all and the tabs stop
reconciling.  A roster already moved onto NEW at the handover
\=(`zettel-workspace-roster-on-link-handover') is left standing."
  (if (and zettel-workspace-roster--stream (eq zettel-workspace-roster--stream-conn new))
      (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                        "elisp.roster.promotion-kept-stream address={address}"
                        :address (prin1-to-string (zettel-workspace-connect-connection-address new)))
    (zettel-workspace--info '(:zettel-workspace-central "the roster stream spans workspaces")
                      "elisp.roster.resubscribed-on-promotion address={address}"
                      :address (prin1-to-string (zettel-workspace-connect-connection-address new)))
    (zettel-workspace-roster-subscribe new)))

(add-hook 'zettel-workspace-link-up-functions #'zettel-workspace-roster-on-link-up)
(add-hook 'zettel-workspace-link-promote-functions #'zettel-workspace-roster-on-link-promote)
(add-hook 'zettel-workspace-link-handover-functions #'zettel-workspace-roster-on-link-handover)
(add-hook 'zettel-workspace-link-down-functions #'zettel-workspace-roster-on-link-down)

(provide 'zettel-workspace-roster)
;;; roster.el ends here
