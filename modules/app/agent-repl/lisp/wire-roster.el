;;; wire-roster.el --- protojson codec for the workspace roster -*- lexical-binding: t; -*-

;;; Commentary:

;; THE SIDEBAR'S STREAM, DECODED.  WatchWorkspaceRoster is THE ONE GLOBAL
;; STREAM: it carries no workspace, every client watches the same roster, and
;; the daemon's stream order is the only order.  Its response wraps one
;; `frontend.v1.RosterPush': the roster's four streams (the workspaces, the
;; merge queue, the Recently Merged summary and the closed rows), each
;; absent when unchanged, with the workspaces stream's rows carried apart from
;; its tree and only when they changed, under a whole or change basis.  A
;; merged workspace is in no stream: its row is paged by
;; `agentrepl.v1.ListMergedWorkspaces', whose codec is also here.
;;
;; THE MESSAGE TREE IS THE UI TREE, and the decode preserves it exactly:
;; every drawn box is one message and every message is one plist, nesting
;; equal.  Nothing is flattened for convenience — a consumer that wants the
;; row's `WorkspaceRef' reaches through `RosterRowWorkspace', because that is
;; where the contract puts it, and a flattening here would be a second,
;; drifting spelling of the tree.
;;
;; Emacs decodes this stream but NEVER builds one: the sidebar is
;; daemon-resolved and Emacs's contribution to it is two verbs elsewhere
;; (RegisterWorkspace, SelectWorkspace).
;;
;; The shared primitives and the elisp shape live in `wire-common.el'.

;;; Code:

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function agent-repl-wire--check-keys "wire-common")
(declare-function agent-repl-wire--decode-bool "wire-common")
(declare-function agent-repl-wire--decode-double "wire-common")
(declare-function agent-repl-wire--decode-empty "wire-common")
(declare-function agent-repl-wire--decode-int64 "wire-common")
(declare-function agent-repl-wire--decode-uint32 "wire-common")
(declare-function agent-repl-wire--decode-optional-uint32 "wire-common")
(declare-function agent-repl-wire--decode-uint64 "wire-common")
(declare-function agent-repl-wire--decode-message "wire-common")
(declare-function agent-repl-wire--decode-oneof "wire-common")
(declare-function agent-repl-wire--decode-oneof-message "wire-common")
(declare-function agent-repl-wire--decode-optional-message "wire-common")
(declare-function agent-repl-wire--decode-optional-string "wire-common")
(declare-function agent-repl-wire--decode-optional-int64 "wire-common")
(declare-function agent-repl-wire--decode-repeated "wire-common")
(declare-function agent-repl-wire--decode-string "wire-common")
(declare-function agent-repl-wire--decode-required-string "wire-common")
(declare-function agent-repl-wire--decoded "wire-common")
(declare-function agent-repl-wire-decode-daemon-stream-ending "wire-common")
(declare-function agent-repl-wire-decode-feed-id "wire-common")
(declare-function agent-repl-wire--encode-empty "wire-common")
(declare-function agent-repl-wire--encoded "wire-common")
(declare-function agent-repl-wire--fail "wire-common")
(declare-function agent-repl-wire--object "wire-common")
(declare-function agent-repl-wire--present-p "wire-common")
(declare-function agent-repl-wire--raw "wire-common")
(declare-function agent-repl-wire-decode-repository-ref "wire-common")
(declare-function agent-repl-wire-encode-repository-ref "wire-common")
(declare-function agent-repl-wire--encode-oneof "wire-common")
(declare-function agent-repl-wire-decode-workspace-ref "wire-common")

;; wire-common.el is loaded immediately before this file by config.el's
;; module list; that ordering is the dependency, as it is everywhere else in
;; this module (no file here `require's a sibling).

;;;; ---- Leaves ----

(defun agent-repl-wire-decode-roster-label (value)
  "Decode VALUE as `RosterLabel', a plist `(:text)'.
DISPLAY ONLY — the repo key or task id beside the header is the identity."
  (let ((object (agent-repl-wire--object "RosterLabel" value)))
    (agent-repl-wire--check-keys "RosterLabel" object '(text))
    (agent-repl-wire--decoded
     "RosterLabel"
     (list :text (agent-repl-wire--decode-string "RosterLabel" 'text object)))))

(defun agent-repl-wire-decode-roster-section-count (value)
  "Decode VALUE as `RosterSectionCount', a plist `(:workspaces)'.
How many workspaces the section holds; the webview draws it while folded."
  (let ((object (agent-repl-wire--object "RosterSectionCount" value)))
    (agent-repl-wire--check-keys "RosterSectionCount" object '(workspaces))
    (agent-repl-wire--decoded
     "RosterSectionCount"
     (list :workspaces (agent-repl-wire--decode-uint32
                        "RosterSectionCount" 'workspaces object)))))

(defun agent-repl-wire-decode-roster-open-count (value)
  "Decode VALUE as `RosterOpenCount', a plist `(:workspaces :unfolded)'.
How many rows a part of the open-workspaces section lists, and how many
of them no fold hides; the webview draws it.  Decoded because the codec
refuses unknown fields."
  (let ((object (agent-repl-wire--object "RosterOpenCount" value)))
    (agent-repl-wire--check-keys "RosterOpenCount" object '(workspaces unfolded))
    (agent-repl-wire--decoded
     "RosterOpenCount"
     (list :workspaces (agent-repl-wire--decode-uint32
                        "RosterOpenCount" 'workspaces object)
           :unfolded (agent-repl-wire--decode-uint32
                      "RosterOpenCount" 'unfolded object)))))

(defun agent-repl-wire-decode-roster-fold-hides (value)
  "Decode VALUE as `RosterFoldHides', a plist `(:workspaces N)'.
The fold indicator of a collapsed space (a repository's, a
subsection's, or an open row's children): how many workspaces its fold
hides, at every depth, never 0.  The webview draws it.  Decoded because
the codec refuses unknown fields."
  (let ((object (agent-repl-wire--object "RosterFoldHides" value)))
    (agent-repl-wire--check-keys "RosterFoldHides" object '(workspaces))
    (let ((workspaces (agent-repl-wire--decode-uint32 "RosterFoldHides" 'workspaces object)))
      (when (zerop workspaces)
        (agent-repl-wire--fail "RosterFoldHides" 'workspaces "a fold indicator hides at least one workspace"))
      (agent-repl-wire--decoded "RosterFoldHides" (list :workspaces workspaces)))))

(defun agent-repl-wire-roster--decode-repository-name (message value)
  "Decode VALUE as MESSAGE, a repository message whose only field is `name'.
Answers the plist `(:name NAME)'.  Every roster message that names a
repository as its section is headed and carries nothing else (a row's
repository) shares this one shape.  A repository block's divider also
names the main workspace its name selects, so it decodes its own two
fields (`agent-repl-wire-decode-roster-open-row-repository-divider')."
  (let ((object (agent-repl-wire--object message value)))
    (agent-repl-wire--check-keys message object '(name))
    (agent-repl-wire--decoded
     message
     (list :name (agent-repl-wire--decode-string message 'name object)))))

(defun agent-repl-wire-decode-roster-row-repository (value)
  "Decode VALUE as `RosterRowRepository', a plist `(:name NAME)'.
The repository the row's workspace belongs to, as its section is headed."
  (agent-repl-wire-roster--decode-repository-name "RosterRowRepository" value))

(defun agent-repl-wire-decode-roster-row-name (value)
  "Decode VALUE as `RosterRowName', a plist `(:text :prefix)'.
Never an identity or a join key: names collide across repos.  `:text' is
the registry's slug alone; `:prefix' is the marks drawn before it
\=(`agent-repl-wire-decode-workspace-name-prefix'), nil when it wears none."
  (let ((object (agent-repl-wire--object "RosterRowName" value)))
    (agent-repl-wire--check-keys "RosterRowName" object '(text prefix))
    (agent-repl-wire--decoded
     "RosterRowName"
     (list :text (agent-repl-wire--decode-string "RosterRowName" 'text object)
           :prefix (agent-repl-wire--decode-optional-message
                    "RosterRowName" 'prefix object
                    #'agent-repl-wire-decode-workspace-name-prefix)))))

(defconst agent-repl-wire--workspace-name-priority-arms
  (mapcar (lambda (level)
            (list (intern level) level
                  (lambda (value)
                    (agent-repl-wire--decode-empty
                     (concat "WorkspaceNamePriority" (upcase level)) value))))
          '("p05" "p1" "p2" "p3"))
  "The arms of `WorkspaceNamePriority.level', each decoded as its level string.
The level string is the arm's own name, which is also the picture's file
name (`images/<level>.png') and a member of `agent-repl-priority-levels'.")

(defun agent-repl-wire-decode-workspace-name-priority (value)
  "Decode VALUE as `WorkspaceNamePriority', its level string.
The level is the set arm's name
\(`agent-repl-wire--workspace-name-priority-arms')."
  (let ((object (agent-repl-wire--object "WorkspaceNamePriority" value)))
    (agent-repl-wire--check-keys "WorkspaceNamePriority" object '(p05 p1 p2 p3))
    (plist-get (agent-repl-wire--decode-oneof
                "WorkspaceNamePriority" "level" object
                agent-repl-wire--workspace-name-priority-arms)
               :arm)))

(defun agent-repl-wire-decode-workspace-name-emoji-ack (value)
  "Decode VALUE as `WorkspaceNameEmojiAck', its glyph text.
The thumbs up the daemon puts before an emoji-ack workspace\='s name."
  (let ((object (agent-repl-wire--object "WorkspaceNameEmojiAck" value)))
    (agent-repl-wire--check-keys "WorkspaceNameEmojiAck" object '(text))
    (agent-repl-wire--decode-string "WorkspaceNameEmojiAck" 'text object)))

(defun agent-repl-wire-decode-workspace-name-prefix (value)
  "Decode VALUE as `WorkspaceNamePrefix'.
A plist `(:priority LEVEL :emoji-ack GLYPH)': the marks drawn before a
workspace's name, in drawn order (the proto's field order).  LEVEL is the
priority icon's level string (\"p05\" \"p1\" \"p2\" \"p3\"), nil when
unprioritized; GLYPH is the emoji-ack glyph\='s text, nil for a workspace
the emoji-ack system did not create.  A set prefix carrying no mark is
malformed: the daemon leaves it unset instead."
  (let ((object (agent-repl-wire--object "WorkspaceNamePrefix" value)))
    (agent-repl-wire--check-keys "WorkspaceNamePrefix" object '(priority emojiAck))
    (let ((priority (agent-repl-wire--decode-optional-message
                     "WorkspaceNamePrefix" 'priority object
                     #'agent-repl-wire-decode-workspace-name-priority))
          (emoji-ack (agent-repl-wire--decode-optional-message
                      "WorkspaceNamePrefix" 'emojiAck object
                      #'agent-repl-wire-decode-workspace-name-emoji-ack)))
      (unless (or priority emoji-ack)
        (agent-repl-wire--fail "WorkspaceNamePrefix" 'priority
                               "a set prefix carries at least one mark"))
      (agent-repl-wire--decoded "WorkspaceNamePrefix"
                                (list :priority priority :emoji-ack emoji-ack)))))

(defun agent-repl-wire-decode-roster-row-current (value)
  "Decode VALUE as `RosterRowCurrent', a plist `(:current)'.
Redundant with a comparison against the roster's `current' and
deliberately so: the resolver states it once."
  (let ((object (agent-repl-wire--object "RosterRowCurrent" value)))
    (agent-repl-wire--check-keys "RosterRowCurrent" object '(current))
    (agent-repl-wire--decoded
     "RosterRowCurrent"
     (list :current (agent-repl-wire--decode-bool
                     "RosterRowCurrent" 'current object)))))

(defun agent-repl-wire-decode-roster-row-closed (value)
  "Decode VALUE as `RosterRowClosed', a plist `(:closed)'.
Closed is ORTHOGONAL to the lifecycle, which is why it is not a status arm."
  (let ((object (agent-repl-wire--object "RosterRowClosed" value)))
    (agent-repl-wire--check-keys "RosterRowClosed" object '(closed))
    (agent-repl-wire--decoded
     "RosterRowClosed"
     (list :closed (agent-repl-wire--decode-bool
                    "RosterRowClosed" 'closed object)))))

(defun agent-repl-wire-decode-roster-row-attention (value)
  "Decode VALUE as `RosterRowAttention' and return t.
The message is EMPTY and PRESENCE IS THE FACT, so the decoded value must
be something other than nil — nil is how the optional field's absence is
spelled, and an empty message decodes to nil everywhere else."
  (agent-repl-wire--decode-empty "RosterRowAttention" value)
  t)

(defun agent-repl-wire-decode-roster-row-viewed (value)
  "Decode VALUE as `RosterRowViewed' and return t.
The DISPLAY MODE marker: present is PARTIAL and absent is FULL.  The
message is EMPTY and PRESENCE IS THE FACT, exactly as for the attention
marker above, so the decoded value must be something other than nil.

EMACS DRAWS FROM IT.  The daemon is the single source of the mode: the
tab bar reads it back (`agent-repl-roster-viewed-for-ws') exactly as the
webapp sidebar does, so the two surfaces cannot disagree.  Emacs only
REPORTS the user\='s interaction that raises it
\(`agent-repl-host-report-interaction'), and the row\='s next status
change lowers it."
  (agent-repl-wire--decode-empty "RosterRowViewed" value)
  t)

(defconst agent-repl-wire-roster-row-idle-async-unread-arms
  '((done :done agent-repl-wire-decode-roster-row-status-done)
    (interrupted :interrupted agent-repl-wire-decode-roster-row-status-interrupted)
    (turnFailed :turn-failed agent-repl-wire-decode-roster-row-status-turn-failed))
  "`RosterRowIdleAsyncUnread.turn_end''s arm table: (WIRE-KEY ARM-KEYWORD DECODER).
Each arm is the turn end's own status arm message, so its keyword is the
status arm keyword the tab bar\='s palette is keyed by.")

(defun agent-repl-wire-decode-roster-row-idle-async-unread (value)
  "Decode VALUE as `RosterRowIdleAsyncUnread' and return the turn end\='s arm.
The UNREAD-TURN-END marker of an `idle_async' row: the result of that turn
end stands unread under the background.  Returns `:done', `:interrupted'
or `:turn-failed', the status arm keyword the turn end draws once the
background ends.  An unset oneof is refused: the producer always names
the turn end, and a color guessed here would be a second answer to a
question only the daemon answers."
  (let ((object (agent-repl-wire--object "RosterRowIdleAsyncUnread" value)))
    (agent-repl-wire--check-keys
     "RosterRowIdleAsyncUnread" object
     (mapcar #'car agent-repl-wire-roster-row-idle-async-unread-arms))
    (plist-get (agent-repl-wire--decode-oneof
                "RosterRowIdleAsyncUnread" 'turn_end object
                agent-repl-wire-roster-row-idle-async-unread-arms)
               :arm)))

(defun agent-repl-wire-decode-roster-row-page-loaded (value)
  "Decode VALUE as the empty message `RosterRowPageLoaded'."
  (agent-repl-wire--decode-empty "RosterRowPageLoaded" value))

(defun agent-repl-wire-decode-roster-row-page-unloaded (value)
  "Decode VALUE as the empty message `RosterRowPageUnloaded'."
  (agent-repl-wire--decode-empty "RosterRowPageUnloaded" value))

(defun agent-repl-wire-decode-roster-row-page (value)
  "Decode VALUE as `RosterRowPage' and return its arm, `:loaded' or `:unloaded'.
The daemon\='s PAGE VERDICT: whether this editor holds the workspace\='s
page.  The editor loads and unloads the page to match (`page-unload.el')
and decides nothing itself beyond the cold gate\='s hold-back."
  (let ((object (agent-repl-wire--object "RosterRowPage" value)))
    (agent-repl-wire--check-keys "RosterRowPage" object '(loaded unloaded))
    (plist-get (agent-repl-wire--decode-oneof
                "RosterRowPage" 'page object
                '((loaded :loaded agent-repl-wire-decode-roster-row-page-loaded)
                  (unloaded :unloaded agent-repl-wire-decode-roster-row-page-unloaded)))
               :arm)))

(defun agent-repl-wire-decode-roster-row-reviving (value)
  "Decode VALUE as `RosterRowReviving' and return t.
The REVIVING marker: the daemon is bringing this parked workspace's
session back up.  EMPTY, and PRESENCE IS THE FACT, as for the markers
above.

EMACS DECODES IT AND DRAWS NOTHING FROM IT.  The marker is the webapp
sidebar's shimmer and not a status arm, so the tab-bar's status (which
is the arm) is unaffected.  It is decoded because the codec refuses
unknown fields, and refusing this one would drop every roster push."
  (agent-repl-wire--decode-empty "RosterRowReviving" value)
  t)

(defun agent-repl-wire-decode-roster-row-detached-live (value)
  "Decode VALUE as `RosterRowDetachedLive' and return t.
The DETACHED-WORK marker: detached (background) work runs in this
workspace right now, on whatever status arm the row stands.  EMPTY, and
PRESENCE IS THE FACT, as for the markers above.  Emacs draws nothing
from it: it is decoded because the codec refuses unknown fields."
  (agent-repl-wire--decode-empty "RosterRowDetachedLive" value)
  t)

(defun agent-repl-wire-decode-roster-row-one-shot (value)
  "Decode VALUE as `RosterRowOneShot' and return t.
The ONE-SHOT mark: the workspace was created as a one-shot.  EMPTY, and
PRESENCE IS THE FACT, as for the markers above.  Which status arms draw
its glyph is the shared vocabulary's `one_shot_glyph_arms'."
  (agent-repl-wire--decode-empty "RosterRowOneShot" value)
  t)

(defun agent-repl-wire-decode-roster-row-merge-paused (value)
  "Decode VALUE as `RosterRowMergePaused' and return t.
The MERGE-PAUSED marker: the merge queue holding the row\='s merge is
paused.  EMPTY, and PRESENCE IS THE FACT, as for the markers above.

EMACS DECODES IT AND DRAWS NOTHING FROM IT.  The marker inks amber the
webapp sidebar\='s merge indicators, and the tab bar is outside that
ruling.  It is decoded because the codec refuses unknown fields, and
refusing this one would drop every roster push."
  (agent-repl-wire--decode-empty "RosterRowMergePaused" value)
  t)

(defun agent-repl-wire-decode-roster-row-merge-turn (value)
  "Decode VALUE as `RosterRowMergeTurn' and return t.
The MERGE-TURN marker: the workspace\='s own merge is in flight and its
session runs a turn, which the row\='s status arm draws.  EMPTY, and
PRESENCE IS THE FACT, as for the markers above.

EMACS DECODES IT AND DRAWS NOTHING FROM IT.  The marker keeps the merge
glyph on the webapp sidebar\='s row, and the tab wears the turn\='s color
(owner request, 2026-11-15).  It is decoded because the codec refuses
unknown fields, and refusing this one would drop every roster push."
  (agent-repl-wire--decode-empty "RosterRowMergeTurn" value)
  t)

(defconst agent-repl-wire--roster-row-visibility-arms
  '((notVisible :not-visible agent-repl-wire-decode-roster-visibility-not-visible)
    (unselectedVisible :unselected-visible
                       agent-repl-wire-decode-roster-visibility-unselected-visible)
    (selected :selected agent-repl-wire-decode-roster-visibility-selected))
  "The arms of `RosterRowVisibility.visibility', as (WIRE ARM DECODER).")

(defun agent-repl-wire-decode-roster-visibility-not-visible (value)
  "Decode VALUE as the empty `RosterVisibilityNotVisible' and return t."
  (agent-repl-wire--decode-empty "RosterVisibilityNotVisible" value)
  t)

(defun agent-repl-wire-decode-roster-visibility-unselected-visible (value)
  "Decode VALUE as the empty `RosterVisibilityUnselectedVisible' and return t."
  (agent-repl-wire--decode-empty "RosterVisibilityUnselectedVisible" value)
  t)

(defun agent-repl-wire-decode-roster-visibility-selected (value)
  "Decode VALUE as the empty `RosterVisibilitySelected' and return t."
  (agent-repl-wire--decode-empty "RosterVisibilitySelected" value)
  t)

(defun agent-repl-wire-decode-roster-row-visibility (value)
  "Decode VALUE as `RosterRowVisibility' and return its arm.
The arm is `:not-visible', `:unselected-visible' or `:selected'.  The
daemon decides it (`wsm.Workspace.Visibility') and Emacs holds a
workspace -- a perspective, a composer, a host stream and a page -- exactly
while it is not `:not-visible' (`agent-repl-roster-row-visible-p').  Rows
and threads carry the one message alike.  An unset arm is a contract
breach, never a default."
  (plist-get (agent-repl-wire--decode-oneof-message
              "RosterRowVisibility" 'visibility value
              agent-repl-wire--roster-row-visibility-arms)
             :arm))

(defun agent-repl-wire-decode-roster-row-open-owned-pull-request (value)
  "Decode VALUE as `RosterRowOpenOwnedPullRequest' and return t.
The OPEN-OWNED-PULL-REQUEST marker: the workspace owns a pull request
that is still open.  EMPTY, and PRESENCE IS THE FACT, as for the markers
above.

EMACS DECODES IT AND DRAWS NOTHING FROM IT.  The marker inks green the
duration of the webapp sidebar\='s open row (owner request, 2026-11-19).
It is decoded because the codec refuses unknown fields, and refusing this
one dropped every roster push (deploy of 2026-11-20 06:29Z)."
  (agent-repl-wire--decode-empty "RosterRowOpenOwnedPullRequest" value)
  t)

(defun agent-repl-wire-decode-roster-row-context-heat (value)
  "Decode VALUE as `RosterRowContextHeat' and return its window fill.
The CONTEXT-HEAT marker: the workspace's context holds at least 400,000
tokens, and `windowFill' is the fraction of the window it fills.

EMACS DECODES IT AND DRAWS NOTHING FROM IT.  The webapp sidebar inks the
open row's duration by it.  It is decoded because the codec refuses
unknown fields."
  (let ((object (agent-repl-wire--object "RosterRowContextHeat" value)))
    (agent-repl-wire--check-keys "RosterRowContextHeat" object '(windowFill))
    (agent-repl-wire--decode-double "RosterRowContextHeat" 'windowFill object)))

(defun agent-repl-wire-decode-roster-row-opening (value)
  "Decode VALUE as `RosterRowOpening' and return t.
The OPENING marker: the editor is opening this workspace, whose status
is `inactive' while it stands.  EMPTY, and PRESENCE IS THE FACT, as for
the markers above.  Emacs draws nothing from it: it is the webapp
sidebar's not-selectable row, decoded because the codec refuses unknown
fields."
  (agent-repl-wire--decode-empty "RosterRowOpening" value)
  t)

(defun agent-repl-wire-decode-roster-row-click-select (value)
  "Decode VALUE as the empty `RosterRowClickSelect' and return t."
  (agent-repl-wire--decode-empty "RosterRowClickSelect" value)
  t)

(defun agent-repl-wire-decode-roster-row-click-show (value)
  "Decode VALUE as the empty `RosterRowClickShow' and return t."
  (agent-repl-wire--decode-empty "RosterRowClickShow" value)
  t)

(defun agent-repl-wire-decode-roster-row-click-reopen-revert (value)
  "Decode VALUE as the empty `RosterRowClickReopenRevert' and return t."
  (agent-repl-wire--decode-empty "RosterRowClickReopenRevert" value)
  t)

(defun agent-repl-wire-decode-roster-row-click-reopen (value)
  "Decode VALUE as `RosterRowClickReopen', a plist `(:revert REVERT)'.
REVERT is t for a workspace whose merge landed, which the click may
reopen to revert that merge, and nil for one that closed without merging."
  (let ((object (agent-repl-wire--object "RosterRowClickReopen" value)))
    (agent-repl-wire--check-keys "RosterRowClickReopen" object '(revert))
    (agent-repl-wire--decoded
     "RosterRowClickReopen"
     (list :revert (agent-repl-wire--decode-optional-message
                    "RosterRowClickReopen" 'revert object
                    #'agent-repl-wire-decode-roster-row-click-reopen-revert)))))

(defconst agent-repl-wire--roster-row-click-arms
  '((select :select agent-repl-wire-decode-roster-row-click-select)
    (show :show agent-repl-wire-decode-roster-row-click-show)
    (reopen :reopen agent-repl-wire-decode-roster-row-click-reopen))
  "The arms of `RosterRowClick.click', as (WIRE ARM DECODER).")

(defun agent-repl-wire-decode-roster-row-click (value)
  "Decode VALUE as `RosterRowClick', a plist `(:arm ARM :value VALUE)'.
What a click on the row does in the webapp sidebar: ARM is `:select',
`:show' or `:reopen', and VALUE that arm's decoded message.  EMACS
DECODES IT AND DRAWS NOTHING FROM IT: it is decoded because the codec
refuses unknown fields, and refusing this one would drop every roster
push.  An unset arm is a contract breach, never a default."
  (agent-repl-wire--decode-oneof-message
   "RosterRowClick" 'click value agent-repl-wire--roster-row-click-arms))

(defun agent-repl-wire-decode-roster-row-availability-pending (value)
  "Decode VALUE as the empty `RosterRowAvailabilityPending'.
The daemon is still bringing the session up: the workspace is not opened."
  (agent-repl-wire--decode-empty "RosterRowAvailabilityPending" value))

(defun agent-repl-wire-decode-roster-row-availability-available (value)
  "Decode VALUE as the empty `RosterRowAvailabilityAvailable'.
The workspace's shim link has connected: the workspace is opened."
  (agent-repl-wire--decode-empty "RosterRowAvailabilityAvailable" value))

(defun agent-repl-wire-decode-roster-row-availability-unavailable (value)
  "Decode VALUE as the empty `RosterRowAvailabilityUnavailable'.
The bring-up ended without a session: the workspace is opened and draws
its start failure."
  (agent-repl-wire--decode-empty "RosterRowAvailabilityUnavailable" value))

(defconst agent-repl-wire-roster-row-availability-arms
  '((pending :pending agent-repl-wire-decode-roster-row-availability-pending)
    (available :available agent-repl-wire-decode-roster-row-availability-available)
    (unavailable :unavailable agent-repl-wire-decode-roster-row-availability-unavailable))
  "`RosterRowAvailability.availability''s arm table.
Each entry is (WIRE-KEY ARM-KEYWORD DECODER).")

(defun agent-repl-wire-decode-roster-row-availability (value)
  "Decode VALUE as `RosterRowAvailability', a plist `(:arm ARM :value nil)'.
Whether the daemon has this workspace's session to offer: the roster opens
a workspace's tab only once its row leaves `:pending'.  AN UNSET ONEOF IS
INVALID and is rejected loudly, as for the status."
  (agent-repl-wire--decoded
   "RosterRowAvailability"
   (agent-repl-wire--decode-oneof-message
    "RosterRowAvailability" 'availability value
    agent-repl-wire-roster-row-availability-arms)))

(defun agent-repl-wire-roster--decode-instant (message value)
  "Decode VALUE as MESSAGE, an instant message whose only field is `atMs'.
Answers the plist `(:at-ms)'.  Every roster instant (the durable last
selection, the durable last turn end and each when-column arm) shares
this one shape."
  (let ((object (agent-repl-wire--object message value)))
    (agent-repl-wire--check-keys message object '(atMs))
    (agent-repl-wire--decoded
     message
     (list :at-ms (agent-repl-wire--decode-int64 message 'atMs object)))))

(defun agent-repl-wire-decode-roster-row-last-selected (value)
  "Decode VALUE as `RosterRowLastSelected', a plist `(:at-ms)'.
The DURABLE instant the user last selected the workspace, epoch
MILLISECONDS, read from the daemon's record so it survives an Emacs
restart.  Emacs orders by it and never draws it
\(`agent-repl-roster-selection-recency-order'); the when-column is
`RosterRowWhen'."
  (agent-repl-wire-roster--decode-instant "RosterRowLastSelected" value))

(defun agent-repl-wire-decode-roster-row-last-interacted (value)
  "Decode VALUE as `RosterRowLastInteracted', a plist `(:at-ms)'.
The DURABLE instant the user last interacted with the workspace, epoch
MILLISECONDS: the recency the daemon keeps from the user\='s interactions
alone, which a selection does not move.  Emacs orders by it and never
draws it \(`agent-repl-roster-selection-recency-order')."
  (agent-repl-wire-roster--decode-instant "RosterRowLastInteracted" value))

(defun agent-repl-wire-decode-roster-row-last-turn-ended (value)
  "Decode VALUE as `RosterRowLastTurnEnded', a plist `(:at-ms)'.
The DURABLE instant the workspace's most recent turn closed, epoch
MILLISECONDS, read from the daemon's turn record so it survives an Emacs
restart.  Emacs orders by it and never draws it
\(`agent-repl-roster-last-finished-name')."
  (agent-repl-wire-roster--decode-instant "RosterRowLastTurnEnded" value))

(defun agent-repl-wire-decode-roster-row-last-turn-boundary (value)
  "Decode VALUE as `RosterRowLastTurnBoundary', a plist `(:at-ms)'.
The instant one of the workspace's turns most recently STARTED or ENDED,
whichever is newer, epoch MILLISECONDS, as the daemon resolves it.  Emacs
orders by it and never draws it: the one-line tab bar keeps the tabs
whose turns moved most recently (`agent-repl--tabline-recency-keep')."
  (agent-repl-wire-roster--decode-instant "RosterRowLastTurnBoundary" value))

(defun agent-repl-wire-decode-roster-row-last-turn-started (value)
  "Decode VALUE as `RosterRowLastTurnStarted', a plist `(:at-ms)'.
The instant the workspace's most recent turn STARTED, running or closed,
epoch MILLISECONDS, as the daemon resolves it.  Emacs orders by it and
never draws it (`agent-repl-roster-last-started-name')."
  (agent-repl-wire-roster--decode-instant "RosterRowLastTurnStarted" value))

(defun agent-repl-wire-decode-roster-row-last-updated (value)
  "Decode VALUE as `RosterRowLastUpdated', a plist `(:at-ms)'.
The instant the workspace was LAST UPDATED, epoch MILLISECONDS: the
latest of its lifecycle instants and of its last status change, resolved
by the daemon.  Every row carries it.  Emacs orders by it and never
draws it \(`agent-repl--switch-curated')."
  (agent-repl-wire-roster--decode-instant "RosterRowLastUpdated" value))

;;;; ---- The close record ----

(defun agent-repl-wire-decode-roster-row-closure-by-user (value)
  "Decode VALUE as the empty `RosterRowClosureByUser': the user closed it."
  (agent-repl-wire--decode-empty "RosterRowClosureByUser" value))

(defun agent-repl-wire-decode-roster-row-closure-by-agent (value)
  "Decode VALUE as the empty `RosterRowClosureByAgent': an agent closed it."
  (agent-repl-wire--decode-empty "RosterRowClosureByAgent" value))

(defun agent-repl-wire-decode-roster-row-closure-by-merge (value)
  "Decode VALUE as the empty `RosterRowClosureByMerge': its merge closed it."
  (agent-repl-wire--decode-empty "RosterRowClosureByMerge" value))

(defun agent-repl-wire-decode-roster-row-closure-by-daemon (value)
  "Decode VALUE as the empty `RosterRowClosureByDaemon': the daemon closed it."
  (agent-repl-wire--decode-empty "RosterRowClosureByDaemon" value))

(defconst agent-repl-wire-roster-row-closure-by-arms
  '((user :user agent-repl-wire-decode-roster-row-closure-by-user)
    (agent :agent agent-repl-wire-decode-roster-row-closure-by-agent)
    (merge :merge agent-repl-wire-decode-roster-row-closure-by-merge)
    (daemon :daemon agent-repl-wire-decode-roster-row-closure-by-daemon))
  "`RosterRowClosure.by''s arm table: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun agent-repl-wire-decode-roster-row-closure (value)
  "Decode VALUE as `RosterRowClosure', a plist `(:at-ms MS :by ONEOF)'.
The DURABLE instant the workspace was closed, epoch MILLISECONDS, and who
closed it, read from the daemon's record so it survives an Emacs restart.
Emacs filters and orders by it and never draws it (the `SPC p p'
switcher offers the workspaces the user most recently closed).  AN UNSET
`by' IS INVALID and is rejected loudly."
  (let ((object (agent-repl-wire--object "RosterRowClosure" value)))
    (agent-repl-wire--check-keys
     "RosterRowClosure" object
     (cons 'atMs (mapcar #'car agent-repl-wire-roster-row-closure-by-arms)))
    (agent-repl-wire--decoded
     "RosterRowClosure"
     (list :at-ms (agent-repl-wire--decode-int64 "RosterRowClosure" 'atMs object)
           :by (agent-repl-wire--decode-oneof
                "RosterRowClosure" 'by object
                agent-repl-wire-roster-row-closure-by-arms)))))

;;;; ---- The when column ----
;;
;; REGRESSION WATCH (2026-09-15): this strict decoder rejects the whole
;; WatchWorkspaceRoster push on an unknown `shown' arm, which blanks the roster
;; and drops every tab to a stale blue status.  When the daemon adds a `when'
;; arm, it MUST be added to `agent-repl-wire-roster-row-when-arms' in the same
;; change, or the tab bar goes dark.  The decode and the allow-list both read
;; that one table, so they cannot disagree with each other.

(defun agent-repl-wire-decode-roster-row-when-merged (value)
  "Decode VALUE as `RosterRowWhenMerged', a plist `(:at-ms)'."
  (agent-repl-wire-roster--decode-instant "RosterRowWhenMerged" value))

(defun agent-repl-wire-roster--decode-started-at (message value)
  "Decode VALUE as MESSAGE, a start message whose only field is `startedAtMs'.
Answers the plist `(:started-at-ms)'.  Every counting when-column arm (a
sync merge and a running turn) shares this one shape."
  (let ((object (agent-repl-wire--object message value)))
    (agent-repl-wire--check-keys message object '(startedAtMs))
    (agent-repl-wire--decoded
     message
     (list :started-at-ms (agent-repl-wire--decode-int64 message 'startedAtMs object)))))

(defun agent-repl-wire-decode-roster-row-when-turn-running (value)
  "Decode VALUE as `RosterRowWhenTurnRunning', a plist `(:started-at-ms)'.
The instant the running turn started, exactly the footer clock's."
  (agent-repl-wire-roster--decode-started-at "RosterRowWhenTurnRunning" value))

(defun agent-repl-wire-decode-roster-row-when-sync-merging (value)
  "Decode VALUE as `RosterRowWhenSyncMerging', a plist `(:started-at-ms)'.
The instant the workspace's sync merge joined its repository's queue."
  (agent-repl-wire-roster--decode-started-at "RosterRowWhenSyncMerging" value))

(defun agent-repl-wire-decode-roster-row-when-no-turn-running (value)
  "Decode VALUE as `RosterRowWhenNoTurnRunning'.
A plist `(:last-turn-ended-at-ms)': the durable instant the workspace's
last turn ended, epoch MILLISECONDS,
nil when no turn of the workspace has ended."
  (let ((object (agent-repl-wire--object "RosterRowWhenNoTurnRunning" value)))
    (agent-repl-wire--check-keys "RosterRowWhenNoTurnRunning" object '(lastTurnEndedAtMs))
    (agent-repl-wire--decoded
     "RosterRowWhenNoTurnRunning"
     (list :last-turn-ended-at-ms
           (agent-repl-wire--decode-optional-int64
            "RosterRowWhenNoTurnRunning" 'lastTurnEndedAtMs object)))))

(defun agent-repl-wire-decode-roster-row-when-backlogged-cache (value)
  "Decode VALUE as `RosterRowWhenBackloggedCache', a plist `(:lapses-at-ms)'.
When the backlogged workspace's prompt cache lapses, epoch MILLISECONDS."
  (let ((object (agent-repl-wire--object "RosterRowWhenBackloggedCache" value)))
    (agent-repl-wire--check-keys "RosterRowWhenBackloggedCache" object '(lapsesAtMs))
    (agent-repl-wire--decoded
     "RosterRowWhenBackloggedCache"
     (list :lapses-at-ms (agent-repl-wire--decode-int64
                          "RosterRowWhenBackloggedCache" 'lapsesAtMs object)))))

(defun agent-repl-wire-decode-roster-row-when-backlogged (value)
  "Decode VALUE as `RosterRowWhenBacklogged', a plist `(:at-ms :cache)'.
The instant the workspace was moved into the backlog, and the lapse
of its prompt cache when the daemon knows it (nil otherwise).  Emacs
draws no backlogged row, but the roster push carries them, so this
decodes them whole."
  (let ((object (agent-repl-wire--object "RosterRowWhenBacklogged" value)))
    (agent-repl-wire--check-keys "RosterRowWhenBacklogged" object '(atMs cache))
    (agent-repl-wire--decoded
     "RosterRowWhenBacklogged"
     (list :at-ms (agent-repl-wire--decode-int64 "RosterRowWhenBacklogged" 'atMs object)
           :cache (agent-repl-wire--decode-optional-message
                   "RosterRowWhenBacklogged" 'cache object
                   #'agent-repl-wire-decode-roster-row-when-backlogged-cache)))))

(defconst agent-repl-wire-roster-row-when-arms
  '((syncMerging :sync-merging agent-repl-wire-decode-roster-row-when-sync-merging)
    (turnRunning :turn-running agent-repl-wire-decode-roster-row-when-turn-running)
    (noTurnRunning :no-turn-running agent-repl-wire-decode-roster-row-when-no-turn-running)
    (merged :merged agent-repl-wire-decode-roster-row-when-merged)
    (backlogged :backlogged agent-repl-wire-decode-roster-row-when-backlogged))
  "`RosterRowWhen.shown''s arm table: (WIRE-KEY ARM-KEYWORD DECODER).
The ONE list of the when-column's arms: the oneof decode and the key
allow-list both read it.")

(defun agent-repl-wire-decode-roster-row-when-shown (value)
  "Decode `RosterRowWhen''s `shown' oneof from the object VALUE.
NEVER UNSET: every row has an arm to draw, `noTurnRunning' at the least."
  (agent-repl-wire--decode-oneof
   "RosterRowWhen" 'shown value agent-repl-wire-roster-row-when-arms))

(defun agent-repl-wire-decode-roster-row-when (value)
  "Decode VALUE as `RosterRowWhen': the oneof plist."
  (let ((object (agent-repl-wire--object "RosterRowWhen" value)))
    (agent-repl-wire--check-keys "RosterRowWhen" object
                                 (mapcar #'car agent-repl-wire-roster-row-when-arms))
    (agent-repl-wire--decoded
     "RosterRowWhen" (agent-repl-wire-decode-roster-row-when-shown object))))

;;;; ---- The detail panel ----

(defun agent-repl-wire-decode-roster-row-detail-branch (value)
  "Decode VALUE as `RosterRowDetailBranch', a plist `(:name)'."
  (let ((object (agent-repl-wire--object "RosterRowDetailBranch" value)))
    (agent-repl-wire--check-keys "RosterRowDetailBranch" object '(name))
    (agent-repl-wire--decoded
     "RosterRowDetailBranch"
     (list :name (agent-repl-wire--decode-string
                  "RosterRowDetailBranch" 'name object)))))

(defun agent-repl-wire-decode-roster-row-detail-parent-branch (value)
  "Decode VALUE as `RosterRowDetailParentBranch', a plist `(:name)'."
  (let ((object (agent-repl-wire--object "RosterRowDetailParentBranch" value)))
    (agent-repl-wire--check-keys "RosterRowDetailParentBranch" object '(name))
    (agent-repl-wire--decoded
     "RosterRowDetailParentBranch"
     (list :name (agent-repl-wire--decode-string
                  "RosterRowDetailParentBranch" 'name object)))))

(defun agent-repl-wire-decode-roster-row-detail-summary (value)
  "Decode VALUE as `RosterRowDetailSummary', a plist `(:text)'."
  (let ((object (agent-repl-wire--object "RosterRowDetailSummary" value)))
    (agent-repl-wire--check-keys "RosterRowDetailSummary" object '(text))
    (agent-repl-wire--decoded
     "RosterRowDetailSummary"
     (list :text (agent-repl-wire--decode-string
                  "RosterRowDetailSummary" 'text object)))))

(defun agent-repl-wire-decode-roster-row-detail-commits (value)
  "Decode VALUE as `RosterRowDetailCommits', a plist `(:count)'.
The count is how many commits the workspace's branch holds beyond its
merge-base with its parent branch; zero is a real count, which protojson
omits."
  (let ((object (agent-repl-wire--object "RosterRowDetailCommits" value)))
    (agent-repl-wire--check-keys "RosterRowDetailCommits" object '(count))
    (agent-repl-wire--decoded
     "RosterRowDetailCommits"
     (list :count (agent-repl-wire--decode-uint32
                   "RosterRowDetailCommits" 'count object)))))

(defun agent-repl-wire-decode-roster-row-detail-child-receded (value)
  "Decode VALUE as `RosterRowDetailChildReceded' and return t.
EMPTY, and PRESENCE IS THE FACT: the child's own row recedes."
  (agent-repl-wire--decode-empty "RosterRowDetailChildReceded" value)
  t)

(defun agent-repl-wire-decode-roster-row-detail-child (value)
  "Decode VALUE as `RosterRowDetailChild', a plist `(:workspace :name :receded)'.
The workspace ref is required; `receded' is PRESENT OR ABSENT, presence
being the fact that the child's own row recedes."
  (let ((object (agent-repl-wire--object "RosterRowDetailChild" value)))
    (agent-repl-wire--check-keys "RosterRowDetailChild" object '(workspace name receded))
    (agent-repl-wire--decoded
     "RosterRowDetailChild"
     (list :workspace (agent-repl-wire--decode-message
                       "RosterRowDetailChild" 'workspace object
                       #'agent-repl-wire-decode-workspace-ref)
           :name (agent-repl-wire--decode-string
                  "RosterRowDetailChild" 'name object)
           :receded (agent-repl-wire--decode-optional-message
                     "RosterRowDetailChild" 'receded object
                     #'agent-repl-wire-decode-roster-row-detail-child-receded)))))

(defun agent-repl-wire-decode-roster-row-detail (value)
  "Decode VALUE as `RosterRowDetail', a plist of its lines.
Each line is PRESENT OR ABSENT BY MESSAGE PRESENCE rather than by an empty
string — the proto says so at the message — so an absent line decodes to
nil and is omitted, never rendered blank.  This is the one place in the
roster where an absent message field is not a breach.  `children' is a
repeated field: absent (protojson omits an empty list) decodes to nil."
  (let ((object (agent-repl-wire--object "RosterRowDetail" value)))
    (agent-repl-wire--check-keys "RosterRowDetail" object
                                 '(branch parentBranch summary commits children))
    (agent-repl-wire--decoded
     "RosterRowDetail"
     (list :branch (agent-repl-wire--decode-optional-message
                    "RosterRowDetail" 'branch object
                    #'agent-repl-wire-decode-roster-row-detail-branch)
           :parent-branch (agent-repl-wire--decode-optional-message
                           "RosterRowDetail" 'parentBranch object
                           #'agent-repl-wire-decode-roster-row-detail-parent-branch)
           :summary (agent-repl-wire--decode-optional-message
                     "RosterRowDetail" 'summary object
                     #'agent-repl-wire-decode-roster-row-detail-summary)
           :commits (agent-repl-wire--decode-optional-message
                     "RosterRowDetail" 'commits object
                     #'agent-repl-wire-decode-roster-row-detail-commits)
           :children (agent-repl-wire--decode-repeated
                      "RosterRowDetail" 'children object
                      #'agent-repl-wire-decode-roster-row-detail-child)))))

;;;; ---- The 23 status arms ----
;;
;; Each is EMPTY BY DESIGN: being set is the entire assertion, and a payload
;; would be a second place for the status to disagree with itself.

(defun agent-repl-wire-decode-roster-row-status-submitting (value)
  "Decode VALUE as the empty `RosterRowStatusSubmitting'.
The prompt\='s wait on the vendor has outlived the daemon\='s vendor-wait
hold: inside the hold the daemon sends `thinking\=' instead, so the arm is
drawn as it arrives."
  (agent-repl-wire--decode-empty "RosterRowStatusSubmitting" value))

(defun agent-repl-wire-decode-roster-row-status-thinking (value)
  "Decode VALUE as the empty `RosterRowStatusThinking'."
  (agent-repl-wire--decode-empty "RosterRowStatusThinking" value))

(defun agent-repl-wire-decode-roster-row-status-awaiting-response (value)
  "Decode VALUE as the empty `RosterRowStatusAwaitingResponse'.
A turn runs and its current request to the vendor API has not been
answered past the daemon\='s vendor-wait hold: the footer\='s `working ·
waiting\=' step with its `awaiting_response\=' reason.  Inside the hold the
daemon sends `thinking\=' instead."
  (agent-repl-wire--decode-empty "RosterRowStatusAwaitingResponse" value))

(defun agent-repl-wire-decode-roster-row-status-vendor-silent (value)
  "Decode VALUE as the empty `RosterRowStatusVendorSilent'.
A turn runs but the vendor has been silent past the daemon's
vendor-silence threshold: the footer's `working · waiting' step with
its `silent' reason."
  (agent-repl-wire--decode-empty "RosterRowStatusVendorSilent" value))

(defun agent-repl-wire-decode-roster-row-status-clearing (value)
  "Decode VALUE as the empty `RosterRowStatusClearing'."
  (agent-repl-wire--decode-empty "RosterRowStatusClearing" value))

(defun agent-repl-wire-decode-roster-row-status-compacting (value)
  "Decode VALUE as the empty `RosterRowStatusCompacting'."
  (agent-repl-wire--decode-empty "RosterRowStatusCompacting" value))

(defun agent-repl-wire-decode-roster-row-status-permission (value)
  "Decode VALUE as the empty `RosterRowStatusPermission'."
  (agent-repl-wire--decode-empty "RosterRowStatusPermission" value))

(defun agent-repl-wire-decode-roster-row-status-question (value)
  "Decode VALUE as the empty `RosterRowStatusQuestion'.
A question batch waits on the user's answers: a question gate."
  (agent-repl-wire--decode-empty "RosterRowStatusQuestion" value))

(defun agent-repl-wire-decode-roster-row-status-done (value)
  "Decode VALUE as the empty `RosterRowStatusDone'."
  (agent-repl-wire--decode-empty "RosterRowStatusDone" value))

(defun agent-repl-wire-decode-roster-row-status-interrupted (value)
  "Decode VALUE as the empty `RosterRowStatusInterrupted'."
  (agent-repl-wire--decode-empty "RosterRowStatusInterrupted" value))

(defun agent-repl-wire-decode-roster-row-status-turn-failed (value)
  "Decode VALUE as the empty `RosterRowStatusTurnFailed'.
The last turn ended by failing: a turn end like done and interrupted,
with the same read rule, drawn blue."
  (agent-repl-wire--decode-empty "RosterRowStatusTurnFailed" value))

(defun agent-repl-wire-decode-roster-row-status-ready (value)
  "Decode VALUE as the empty `RosterRowStatusReady'.
BOTH the idle and ready render states resolve here."
  (agent-repl-wire--decode-empty "RosterRowStatusReady" value))

(defun agent-repl-wire-decode-roster-row-status-idle-async (value)
  "Decode VALUE as the empty `RosterRowStatusIdleAsync'."
  (agent-repl-wire--decode-empty "RosterRowStatusIdleAsync" value))

(defun agent-repl-wire-decode-roster-row-status-vendor-blocked (value)
  "Decode VALUE as the empty `RosterRowStatusVendorBlocked'."
  (agent-repl-wire--decode-empty "RosterRowStatusVendorBlocked" value))

(defun agent-repl-wire-decode-roster-row-status-turn-died (value)
  "Decode VALUE as the empty `RosterRowStatusTurnDied'.
The last turn died with agent-repl's own machinery (its vendor query, or
the agent process): an agent-repl fault, standing until the next turn."
  (agent-repl-wire--decode-empty "RosterRowStatusTurnDied" value))

(defun agent-repl-wire-decode-roster-row-status-vendor-fault (value)
  "Decode VALUE as the empty `RosterRowStatusVendorFault'.
The vendor will not start while agent-repl serves: a vendor fault."
  (agent-repl-wire--decode-empty "RosterRowStatusVendorFault" value))

(defun agent-repl-wire-decode-roster-row-status-network-fault (value)
  "Decode VALUE as the empty `RosterRowStatusNetworkFault'.
This machine cannot reach the network: a network fault."
  (agent-repl-wire--decode-empty "RosterRowStatusNetworkFault" value))

(defun agent-repl-wire-decode-roster-row-status-api-retrying (value)
  "Decode VALUE as the empty `RosterRowStatusApiRetrying'."
  (agent-repl-wire--decode-empty "RosterRowStatusApiRetrying" value))

(defun agent-repl-wire-decode-roster-row-status-closing (value)
  "Decode VALUE as the empty `RosterRowStatusClosing'.
A close of the workspace was refused: the footer's `closing' status."
  (agent-repl-wire--decode-empty "RosterRowStatusClosing" value))

(defun agent-repl-wire-decode-roster-row-status-daemon-impaired (value)
  "Decode VALUE as the empty `RosterRowStatusDaemonImpaired'.
The daemon itself cannot serve the workspace: an agent-repl fault."
  (agent-repl-wire--decode-empty "RosterRowStatusDaemonImpaired" value))

(defun agent-repl-wire-decode-roster-row-status-waiting (value)
  "Decode VALUE as the empty `RosterRowStatusWaiting'.
The session waits on an interrupt landing; a permission, a question or
a cold gate has its own arm."
  (agent-repl-wire--decode-empty "RosterRowStatusWaiting" value))

(defun agent-repl-wire-decode-roster-row-status-init (value)
  "Decode VALUE as the empty `RosterRowStatusInit'."
  (agent-repl-wire--decode-empty "RosterRowStatusInit" value))

(defun agent-repl-wire-decode-roster-row-status-severed (value)
  "Decode VALUE as the empty `RosterRowStatusSevered'."
  (agent-repl-wire--decode-empty "RosterRowStatusSevered" value))

(defun agent-repl-wire-decode-roster-row-status-start-failed (value)
  "Decode VALUE as the empty `RosterRowStatusStartFailed'."
  (agent-repl-wire--decode-empty "RosterRowStatusStartFailed" value))

(defun agent-repl-wire-decode-roster-row-status-degraded (value)
  "Decode VALUE as the empty `RosterRowStatusDegraded'."
  (agent-repl-wire--decode-empty "RosterRowStatusDegraded" value))

(defun agent-repl-wire-decode-roster-row-status-dead (value)
  "Decode VALUE as the empty `RosterRowStatusDead'."
  (agent-repl-wire--decode-empty "RosterRowStatusDead" value))

(defun agent-repl-wire-decode-roster-row-status-merging (value)
  "Decode VALUE as the empty `RosterRowStatusMerging'."
  (agent-repl-wire--decode-empty "RosterRowStatusMerging" value))

(defun agent-repl-wire-decode-roster-row-status-merge-queued (value)
  "Decode VALUE as the empty `RosterRowStatusMergeQueued'."
  (agent-repl-wire--decode-empty "RosterRowStatusMergeQueued" value))

(defun agent-repl-wire-decode-roster-row-status-merge-failed (value)
  "Decode VALUE as the empty `RosterRowStatusMergeFailed'."
  (agent-repl-wire--decode-empty "RosterRowStatusMergeFailed" value))

(defun agent-repl-wire-decode-roster-row-status-merged (value)
  "Decode VALUE as the empty `RosterRowStatusMerged'."
  (agent-repl-wire--decode-empty "RosterRowStatusMerged" value))

(defun agent-repl-wire-decode-roster-row-status-none (value)
  "Decode VALUE as the empty `RosterRowStatusNone'.
Distinct from an unset oneof: \"the resolver looked and there is none\" is
an assertion, where an unset oneof is the absence of one."
  (agent-repl-wire--decode-empty "RosterRowStatusNone" value))

(defun agent-repl-wire-decode-roster-row-status-inactive (value)
  "Decode VALUE as the empty `RosterRowStatusInactive'."
  (agent-repl-wire--decode-empty "RosterRowStatusInactive" value))

(defun agent-repl-wire-decode-roster-row-status-cold-gate (value)
  "Decode VALUE as the empty `RosterRowStatusColdGate'.
The session is parked on its cold gate's answer."
  (agent-repl-wire--decode-empty "RosterRowStatusColdGate" value))

(defconst agent-repl-wire-roster-row-status-arms
  '((submitting :submitting agent-repl-wire-decode-roster-row-status-submitting)
    (thinking :thinking agent-repl-wire-decode-roster-row-status-thinking)
    (awaitingResponse :awaiting-response
                      agent-repl-wire-decode-roster-row-status-awaiting-response)
    (vendorSilent :vendor-silent
                  agent-repl-wire-decode-roster-row-status-vendor-silent)
    (clearing :clearing agent-repl-wire-decode-roster-row-status-clearing)
    (compacting :compacting agent-repl-wire-decode-roster-row-status-compacting)
    (permission :permission agent-repl-wire-decode-roster-row-status-permission)
    (question :question agent-repl-wire-decode-roster-row-status-question)
    (done :done agent-repl-wire-decode-roster-row-status-done)
    (interrupted :interrupted agent-repl-wire-decode-roster-row-status-interrupted)
    (turnFailed :turn-failed agent-repl-wire-decode-roster-row-status-turn-failed)
    (ready :ready agent-repl-wire-decode-roster-row-status-ready)
    (idleAsync :idle-async agent-repl-wire-decode-roster-row-status-idle-async)
    (vendorBlocked :vendor-blocked
                   agent-repl-wire-decode-roster-row-status-vendor-blocked)
    (vendorFault :vendor-fault
                 agent-repl-wire-decode-roster-row-status-vendor-fault)
    (networkFault :network-fault
                  agent-repl-wire-decode-roster-row-status-network-fault)
    (apiRetrying :api-retrying
                 agent-repl-wire-decode-roster-row-status-api-retrying)
    (closing :closing agent-repl-wire-decode-roster-row-status-closing)
    (daemonImpaired :daemon-impaired
                    agent-repl-wire-decode-roster-row-status-daemon-impaired)
    (waiting :waiting agent-repl-wire-decode-roster-row-status-waiting)
    (coldGate :cold-gate agent-repl-wire-decode-roster-row-status-cold-gate)
    (init :init agent-repl-wire-decode-roster-row-status-init)
    (severed :severed agent-repl-wire-decode-roster-row-status-severed)
    (startFailed :start-failed agent-repl-wire-decode-roster-row-status-start-failed)
    (degraded :degraded agent-repl-wire-decode-roster-row-status-degraded)
    (dead :dead agent-repl-wire-decode-roster-row-status-dead)
    (turnDied :turn-died agent-repl-wire-decode-roster-row-status-turn-died)
    (merging :merging agent-repl-wire-decode-roster-row-status-merging)
    (mergeQueued :merge-queued agent-repl-wire-decode-roster-row-status-merge-queued)
    (mergeFailed :merge-failed agent-repl-wire-decode-roster-row-status-merge-failed)
    (merged :merged agent-repl-wire-decode-roster-row-status-merged)
    (none :none agent-repl-wire-decode-roster-row-status-none)
    (inactive :inactive agent-repl-wire-decode-roster-row-status-inactive))
  "`RosterRow.status''s arm table: (WIRE-KEY ARM-KEYWORD DECODER).
The whole declared vocabulary, in the proto's own order.  A test pins it
against the checked-in Go bindings, so an arm landed in the contract
without a decoder here fails loudly instead of decoding as an unknown
field at some later push.")

(defconst agent-repl-wire-roster-row-status-keywords
  (mapcar #'cadr agent-repl-wire-roster-row-status-arms)
  "Every `RosterRow.status' arm keyword, in the proto's order.
status.el's color table is asserted row for row against this list.")

;;;; ---- RosterRow ----

(defun agent-repl-wire-decode-roster-row-workspace-workspace (value)
  "Decode `RosterRowWorkspace''s `workspace' field VALUE as a WorkspaceRef."
  (agent-repl-wire-decode-workspace-ref value))

(defun agent-repl-wire-decode-roster-row-workspace (value)
  "Decode VALUE as `RosterRowWorkspace', a plist `(:workspace REF)'.
The join key every gesture on the row travels back with."
  (let ((object (agent-repl-wire--object "RosterRowWorkspace" value)))
    (agent-repl-wire--check-keys "RosterRowWorkspace" object '(workspace))
    (agent-repl-wire--decoded
     "RosterRowWorkspace"
     (list :workspace (agent-repl-wire--decode-message
                       "RosterRowWorkspace" 'workspace object
                       #'agent-repl-wire-decode-roster-row-workspace-workspace)))))

(defun agent-repl-wire-decode-roster-row-status (value)
  "Decode `RosterRow''s `status' oneof from the object VALUE.
AN UNSET ONEOF IS INVALID and is rejected LOUDLY: a row with no lifecycle
is a contract breach, not a default dot.  Two arms set is the same breach
from the other side, and an arm this build does not know is refused as an
unknown field by the row's key check."
  (agent-repl-wire--decode-oneof
   "RosterRow" 'status value agent-repl-wire-roster-row-status-arms))

(defconst agent-repl-wire--roster-row-keys
  (append '(workspace attention viewed idleAsyncUnread reviving page detachedLive oneShot opening click mergePaused mergeTurn openOwnedPullRequest contextHeat visibility lastSelected lastInteracted lastTurnEnded lastTurnBoundary lastTurnStarted closure lastUpdated availability name repository current when detail closed)
          (mapcar #'car agent-repl-wire-roster-row-status-arms))
  "Every key `RosterRow' may carry: its own fields plus the 22 status arms.")

(defconst agent-repl-wire--roster-row-identity-keys '(workspace)
  "The one field of a `RosterRow' inside the workspaces tree on the wire.
A named constant rather than a literal list at the check, because this
decoder narrows `RosterRow' on purpose
\(`agent-repl-wire-decode-roster-row-identity').")

(defun agent-repl-wire-decode-roster-row-identity (value)
  "Decode VALUE as a `RosterRow' that carries its identity alone.
Returns `(:workspace W)'.  THIS IS THE FORM A ROW TAKES INSIDE THE
WORKSPACES TREE ON THE WIRE (`frontend.v1.RosterPush'): the tree states
structure, and each row\='s content rides in the push\='s `rows', joined by
this identity (`agent-repl-roster--join-tree').  Any other field on such a
row is a breach, never ignored."
  (let ((object (agent-repl-wire--object "RosterRow" value)))
    (agent-repl-wire--check-keys "RosterRow" object agent-repl-wire--roster-row-identity-keys)
    (agent-repl-wire--decoded
     "RosterRow"
     (list :workspace (agent-repl-wire--decode-message
                       "RosterRow" 'workspace object
                       #'agent-repl-wire-decode-roster-row-workspace)))))

(defun agent-repl-wire-decode-roster-row (value)
  "Decode VALUE as `RosterRow'.
Returns `(:workspace W :attention A :viewed V
:idle-async-unread IU :reviving R :page PAGE
:detached-live DL :one-shot OS :opening O :click CLICK
:merge-paused MP :merge-turn MT :open-owned-pull-request OP
:context-heat CH :visibility VIS
:last-selected L :last-interacted LI :last-turn-ended LT
:last-turn-boundary LB :last-turn-started LS :closure CL
:last-updated LU
:availability AV
:name N :repository REPO :status
S :current C :when WHEN :detail D :closed CLOSED)', with the message tree
preserved as the contract spells it.  A row carries no family: each list
nests its rows in its own row type (`RosterOpenRow')."
  (let ((object (agent-repl-wire--object "RosterRow" value)))
    (agent-repl-wire--check-keys "RosterRow" object agent-repl-wire--roster-row-keys)
    (agent-repl-wire--decoded
     "RosterRow"
     (agent-repl-wire--check-roster-row-idle-async-unread
     (list :workspace (agent-repl-wire--decode-message
                       "RosterRow" 'workspace object
                       #'agent-repl-wire-decode-roster-row-workspace)
           :attention (agent-repl-wire--decode-optional-message
                       "RosterRow" 'attention object
                       #'agent-repl-wire-decode-roster-row-attention)
           :viewed (agent-repl-wire--decode-optional-message
                    "RosterRow" 'viewed object
                    #'agent-repl-wire-decode-roster-row-viewed)
           :idle-async-unread (agent-repl-wire--decode-optional-message
                               "RosterRow" 'idleAsyncUnread object
                               #'agent-repl-wire-decode-roster-row-idle-async-unread)
           :reviving (agent-repl-wire--decode-optional-message
                      "RosterRow" 'reviving object
                      #'agent-repl-wire-decode-roster-row-reviving)
           :page (agent-repl-wire--decode-message
                  "RosterRow" 'page object
                  #'agent-repl-wire-decode-roster-row-page)
           :detached-live (agent-repl-wire--decode-optional-message
                           "RosterRow" 'detachedLive object
                           #'agent-repl-wire-decode-roster-row-detached-live)
           :one-shot (agent-repl-wire--decode-optional-message
                      "RosterRow" 'oneShot object
                      #'agent-repl-wire-decode-roster-row-one-shot)
           :opening (agent-repl-wire--decode-optional-message
                     "RosterRow" 'opening object
                     #'agent-repl-wire-decode-roster-row-opening)
           :click (agent-repl-wire--decode-message
                   "RosterRow" 'click object
                   #'agent-repl-wire-decode-roster-row-click)
           :merge-paused (agent-repl-wire--decode-optional-message
                          "RosterRow" 'mergePaused object
                          #'agent-repl-wire-decode-roster-row-merge-paused)
           :merge-turn (agent-repl-wire--decode-optional-message
                        "RosterRow" 'mergeTurn object
                        #'agent-repl-wire-decode-roster-row-merge-turn)
           :open-owned-pull-request
           (agent-repl-wire--decode-optional-message
            "RosterRow" 'openOwnedPullRequest object
            #'agent-repl-wire-decode-roster-row-open-owned-pull-request)
           :context-heat
           (agent-repl-wire--decode-optional-message
            "RosterRow" 'contextHeat object
            #'agent-repl-wire-decode-roster-row-context-heat)
           :visibility (agent-repl-wire--decode-message
                        "RosterRow" 'visibility object
                        #'agent-repl-wire-decode-roster-row-visibility)
           :last-selected (agent-repl-wire--decode-optional-message
                           "RosterRow" 'lastSelected object
                           #'agent-repl-wire-decode-roster-row-last-selected)
           :last-interacted (agent-repl-wire--decode-optional-message
                             "RosterRow" 'lastInteracted object
                             #'agent-repl-wire-decode-roster-row-last-interacted)
           :last-turn-ended (agent-repl-wire--decode-optional-message
                             "RosterRow" 'lastTurnEnded object
                             #'agent-repl-wire-decode-roster-row-last-turn-ended)
           :last-turn-boundary (agent-repl-wire--decode-optional-message
                                "RosterRow" 'lastTurnBoundary object
                                #'agent-repl-wire-decode-roster-row-last-turn-boundary)
           :last-turn-started (agent-repl-wire--decode-optional-message
                               "RosterRow" 'lastTurnStarted object
                               #'agent-repl-wire-decode-roster-row-last-turn-started)
           :closure (agent-repl-wire--decode-optional-message
                     "RosterRow" 'closure object
                     #'agent-repl-wire-decode-roster-row-closure)
           :last-updated (agent-repl-wire--decode-message
                          "RosterRow" 'lastUpdated object
                          #'agent-repl-wire-decode-roster-row-last-updated)
           :availability (agent-repl-wire--decode-message
                          "RosterRow" 'availability object
                          #'agent-repl-wire-decode-roster-row-availability)
           :name (agent-repl-wire--decode-message
                  "RosterRow" 'name object
                  #'agent-repl-wire-decode-roster-row-name)
           :repository (agent-repl-wire--decode-optional-message
                        "RosterRow" 'repository object
                        #'agent-repl-wire-decode-roster-row-repository)
           :status (agent-repl-wire-decode-roster-row-status object)
           :current (agent-repl-wire--decode-message
                     "RosterRow" 'current object
                     #'agent-repl-wire-decode-roster-row-current)
           :when (agent-repl-wire--decode-message
                  "RosterRow" 'when object
                  #'agent-repl-wire-decode-roster-row-when)
           :detail (agent-repl-wire--decode-message
                    "RosterRow" 'detail object
                    #'agent-repl-wire-decode-roster-row-detail)
           :closed (agent-repl-wire--decode-message
                    "RosterRow" 'closed object
                    #'agent-repl-wire-decode-roster-row-closed))))))

(defun agent-repl-wire--check-roster-row-idle-async-unread (row)
  "Return the decoded ROW, refusing an unread-turn-end marker off `idle_async'.
`RosterRowIdleAsyncUnread' stands only on an `idle_async' row; one on any
other arm is a contract breach, refused loudly rather than drawn."
  (let ((end (plist-get row :idle-async-unread))
        (arm (plist-get (plist-get row :status) :arm)))
    (when (and end (not (eq arm :idle-async)))
      (agent-repl-wire--fail
       "RosterRow" 'idle_async_unread
       (format "the marker (turn end %s) stands on status %s, and only an idle_async row may carry it"
               end arm)))
    row))

;;;; ---- The lists' rows ----
;;
;; EACH LIST WRAPS THE SHARED ROW IN ITS OWN ROW TYPE: an open row states its
;; tab and nests its open family, and a backlogged, a merged or a closed row
;; stands alone.  The roster lists every workspace in
;; exactly one of them.

(defun agent-repl-wire--decode-row-list (message-name value decode-row)
  "Decode VALUE as MESSAGE-NAME, one list's rows: a plist `(:rows LIST)'.
Every such message (`RosterBacklogRows', `RosterMergedRows',
`RosterClosedRows') is one repeated `rows' field in drawn order, each
element decoded by DECODE-ROW."
  (let ((object (agent-repl-wire--object message-name value)))
    (agent-repl-wire--check-keys message-name object '(rows))
    (agent-repl-wire--decoded
     message-name
     (list :rows (agent-repl-wire--decode-repeated message-name 'rows object decode-row)))))

(defun agent-repl-wire-decode-roster-open-row-tab-numbered (value)
  "Decode VALUE as `RosterOpenRowTabNumbered', a plist `(:number N)'.
N counts from 1 in the Open section's walk, with no gap."
  (let ((object (agent-repl-wire--object "RosterOpenRowTabNumbered" value)))
    (agent-repl-wire--check-keys "RosterOpenRowTabNumbered" object '(number))
    (agent-repl-wire--decoded
     "RosterOpenRowTabNumbered"
     (list :number (agent-repl-wire--decode-uint32 "RosterOpenRowTabNumbered" 'number object)))))

(defun agent-repl-wire-decode-roster-open-row-tab-folded (value)
  "Decode VALUE as the empty message `RosterOpenRowTabFolded'."
  (agent-repl-wire--decode-empty "RosterOpenRowTabFolded" value))

(defun agent-repl-wire-decode-roster-open-row-tab-untabbed (value)
  "Decode VALUE as the empty message `RosterOpenRowTabUntabbed'."
  (agent-repl-wire--decode-empty "RosterOpenRowTabUntabbed" value))

(defun agent-repl-wire-decode-roster-open-row-tab-unnumbered (value)
  "Decode VALUE as the empty message `RosterOpenRowTabUnnumbered'."
  (agent-repl-wire--decode-empty "RosterOpenRowTabUnnumbered" value))

(defun agent-repl-wire-decode-roster-open-row-tab (value)
  "Decode VALUE as `RosterOpenRowTab', a plist `(:tab ARM)'.
THE ARM IS THE TAB: `:numbered' is drawn on the bar at its number,
`:unnumbered' (a drawn row outside the space the number keys are narrowed
to) is drawn on the bar with no number, `:folded' (a space's fold covers
it) is open but undrawn, and `:untabbed' \(a space's header whose lead
takes no tab) is open and never a tab at all: it is never drawn and takes
no number.  It is never unset: every open row states its tab."
  (let ((object (agent-repl-wire--object "RosterOpenRowTab" value)))
    (agent-repl-wire--check-keys "RosterOpenRowTab" object '(numbered folded untabbed unnumbered))
    (agent-repl-wire--decoded
     "RosterOpenRowTab"
     (list :tab (agent-repl-wire--decode-oneof
                 "RosterOpenRowTab" 'tab object
                 '((numbered :numbered agent-repl-wire-decode-roster-open-row-tab-numbered)
                   (folded :folded agent-repl-wire-decode-roster-open-row-tab-folded)
                   (untabbed :untabbed agent-repl-wire-decode-roster-open-row-tab-untabbed)
                   (unnumbered :unnumbered agent-repl-wire-decode-roster-open-row-tab-unnumbered)))))))

(defun agent-repl-wire-decode-roster-open-row-repository-divider (value)
  "Decode VALUE as `RosterOpenRowRepositoryDivider'.
The plist is `(:name NAME :main-workspace REF)': REF is the repository's
main workspace a click on the name selects, nil when the daemon names none."
  (let ((object (agent-repl-wire--object "RosterOpenRowRepositoryDivider" value)))
    (agent-repl-wire--check-keys "RosterOpenRowRepositoryDivider" object '(name mainWorkspace))
    (agent-repl-wire--decoded
     "RosterOpenRowRepositoryDivider"
     (list :name (agent-repl-wire--decode-string
                  "RosterOpenRowRepositoryDivider" 'name object)
           :main-workspace (agent-repl-wire--decode-optional-message
                            "RosterOpenRowRepositoryDivider" 'mainWorkspace object
                            #'agent-repl-wire-decode-workspace-ref)))))

(defun agent-repl-wire-decode-roster-open-row-children-collapsed (value)
  "Decode VALUE as the empty message `RosterOpenRowChildrenCollapsed'."
  (agent-repl-wire--decode-empty "RosterOpenRowChildrenCollapsed" value))

(defun agent-repl-wire-decode-roster-open-row-children-expanded (value)
  "Decode VALUE as `RosterOpenRowChildrenExpanded', returning nil.
The arm is the fact: a collapse may always be asked.  Its `collapse' oneof
(`collapsible', `holds_current') is the shape the build before spaces reads,
served beside the spaces for one release; this build asks every collapse
whatever it says, so each arm is checked empty and nothing is drawn from it."
  (let ((object (agent-repl-wire--object "RosterOpenRowChildrenExpanded" value)))
    (agent-repl-wire--check-keys "RosterOpenRowChildrenExpanded" object '(collapsible holdsCurrent))
    (dolist (cell object)
      (if (eq (car cell) 'collapsible)
          (agent-repl-wire--decode-empty "RosterOpenRowChildrenCollapsible" (cdr cell))
        (agent-repl-wire--decode-empty "RosterOpenRowChildrenHoldsCurrent" (cdr cell))))
    nil))

(defun agent-repl-wire-decode-roster-open-row-children-fold (value)
  "Decode VALUE as `RosterOpenRowChildrenFold', a plist `(:fold ARM)'.
`:collapsed' children have their tabs folded off the bar, `:expanded' are
listed."
  (let ((object (agent-repl-wire--object "RosterOpenRowChildrenFold" value)))
    (agent-repl-wire--check-keys "RosterOpenRowChildrenFold" object '(expanded collapsed))
    (agent-repl-wire--decoded
     "RosterOpenRowChildrenFold"
     (list :fold (agent-repl-wire--decode-oneof
                  "RosterOpenRowChildrenFold" 'fold object
                  '((expanded :expanded agent-repl-wire-decode-roster-open-row-children-expanded)
                    (collapsed :collapsed agent-repl-wire-decode-roster-open-row-children-collapsed)))))))

(defun agent-repl-wire-decode-roster-open-row-repository-block (value)
  "Decode VALUE as `RosterOpenRowRepositoryBlock'.
The plist is `(:repository REF :divider DIVIDER :rows ROWS)': one other
repository's children of an open row, ROWS each an open row in drawn order."
  (let ((object (agent-repl-wire--object "RosterOpenRowRepositoryBlock" value)))
    (agent-repl-wire--check-keys "RosterOpenRowRepositoryBlock" object '(repository divider rows))
    (agent-repl-wire--decoded
     "RosterOpenRowRepositoryBlock"
     (list :repository (agent-repl-wire--decode-message
                        "RosterOpenRowRepositoryBlock" 'repository object
                        #'agent-repl-wire-decode-repository-ref)
           :divider (agent-repl-wire--decode-message
                     "RosterOpenRowRepositoryBlock" 'divider object
                     #'agent-repl-wire-decode-roster-open-row-repository-divider)
           :rows (agent-repl-wire--decode-repeated
                  "RosterOpenRowRepositoryBlock" 'rows object
                  #'agent-repl-wire-decode-roster-open-row)))))

(defun agent-repl-wire-decode-roster-open-row-recency-gutter-older (value)
  "Decode VALUE as `RosterOpenRowRecencyGutterOlder', a plist `(:presses N)'.
`s-[' lands on the row's tab in N presses, from 1."
  (let ((object (agent-repl-wire--object "RosterOpenRowRecencyGutterOlder" value)))
    (agent-repl-wire--check-keys "RosterOpenRowRecencyGutterOlder" object '(presses))
    (agent-repl-wire--decoded
     "RosterOpenRowRecencyGutterOlder"
     (list :presses (agent-repl-wire--decode-uint32 "RosterOpenRowRecencyGutterOlder" 'presses object)))))

(defun agent-repl-wire-decode-roster-open-row-recency-gutter-newer (value)
  "Decode VALUE as `RosterOpenRowRecencyGutterNewer', a plist `(:presses N)'.
`s-]' lands on the row's tab in N presses, from 1."
  (let ((object (agent-repl-wire--object "RosterOpenRowRecencyGutterNewer" value)))
    (agent-repl-wire--check-keys "RosterOpenRowRecencyGutterNewer" object '(presses))
    (agent-repl-wire--decoded
     "RosterOpenRowRecencyGutterNewer"
     (list :presses (agent-repl-wire--decode-uint32 "RosterOpenRowRecencyGutterNewer" 'presses object)))))

(defun agent-repl-wire-decode-roster-open-row-recency-gutter (value)
  "Decode VALUE as `RosterOpenRowRecencyGutter', a plist `(:reach ONEOF)'.
The arm is the chord that reaches the row's tab in fewer presses: the
gutter the sidebar draws, from the reach Emacs itself reported
\(recency-reach.el)."
  (let ((object (agent-repl-wire--object "RosterOpenRowRecencyGutter" value)))
    (agent-repl-wire--check-keys "RosterOpenRowRecencyGutter" object '(older newer))
    (agent-repl-wire--decoded
     "RosterOpenRowRecencyGutter"
     (list :reach (agent-repl-wire--decode-oneof
                   "RosterOpenRowRecencyGutter" 'reach object
                   '((older :older agent-repl-wire-decode-roster-open-row-recency-gutter-older)
                     (newer :newer agent-repl-wire-decode-roster-open-row-recency-gutter-newer)))))))

(defun agent-repl-wire-decode-roster-open-row-space-name (value)
  "Decode VALUE as `RosterOpenRowSpaceName', a plist `(:text TEXT)'.
TEXT is the space's drawn name, never empty."
  (let ((object (agent-repl-wire--object "RosterOpenRowSpaceName" value)))
    (agent-repl-wire--check-keys "RosterOpenRowSpaceName" object '(text))
    (agent-repl-wire--decoded
     "RosterOpenRowSpaceName"
     (list :text (agent-repl-wire--decode-required-string "RosterOpenRowSpaceName" 'text object)))))

(defun agent-repl-wire-decode-roster-open-row-space-repository (value)
  "Decode VALUE as `RosterOpenRowSpaceRepository', `(:key KEY :divergence D)'.
KEY is the repository's `RosterRepoKey', the identity every repository
reader in Emacs takes; D its divergence, which only the webview draws."
  (let ((object (agent-repl-wire--object "RosterOpenRowSpaceRepository" value)))
    (agent-repl-wire--check-keys "RosterOpenRowSpaceRepository" object '(key divergence))
    (agent-repl-wire--decoded
     "RosterOpenRowSpaceRepository"
     (list :key (agent-repl-wire--decode-message
                 "RosterOpenRowSpaceRepository" 'key object
                 #'agent-repl-wire-decode-roster-repo-key)
           :divergence (agent-repl-wire--decode-message
                        "RosterOpenRowSpaceRepository" 'divergence object
                        #'agent-repl-wire-decode-roster-repo-divergence)))))

(defun agent-repl-wire--decode-space-subsection-key (message-name value)
  "Decode VALUE as MESSAGE-NAME, a space kind carrying one subsection key.
`RosterOpenRowSpaceSubsection' and `RosterOpenRowSpaceOneShots' share the
shape `(:key KEY)', KEY a `RosterSubsectionKey'."
  (let ((object (agent-repl-wire--object message-name value)))
    (agent-repl-wire--check-keys message-name object '(key))
    (agent-repl-wire--decoded
     message-name
     (list :key (agent-repl-wire--decode-message
                 message-name 'key object #'agent-repl-wire-decode-roster-subsection-key)))))

(defun agent-repl-wire-decode-roster-open-row-space-subsection (value)
  "Decode VALUE as `RosterOpenRowSpaceSubsection', a plist `(:key KEY)'."
  (agent-repl-wire--decode-space-subsection-key "RosterOpenRowSpaceSubsection" value))

(defun agent-repl-wire-decode-roster-open-row-space-one-shots (value)
  "Decode VALUE as `RosterOpenRowSpaceOneShots', a plist `(:key KEY)'."
  (agent-repl-wire--decode-space-subsection-key "RosterOpenRowSpaceOneShots" value))

(defun agent-repl-wire-decode-roster-open-row-space-merge-queue (value)
  "Decode VALUE as the empty message `RosterOpenRowSpaceMergeQueue'."
  (agent-repl-wire--decode-empty "RosterOpenRowSpaceMergeQueue" value))

(defun agent-repl-wire-decode-roster-open-row-space (value)
  "Decode VALUE as `RosterOpenRowSpace', a plist `(:name NAME :kind ARM)'.
The header of the space an open row's workspace leads.  NAME is the
space's drawn name (`agent-repl-wire-decode-roster-open-row-space-name');
ARM is its kind, exactly one of `:repository', `:subsection', `:one-shots'
and `:merge-queue', never unset."
  (let ((object (agent-repl-wire--object "RosterOpenRowSpace" value)))
    (agent-repl-wire--check-keys "RosterOpenRowSpace" object
                                 '(name repository subsection oneShots mergeQueue))
    (agent-repl-wire--decoded
     "RosterOpenRowSpace"
     (list :name (agent-repl-wire--decode-message
                  "RosterOpenRowSpace" 'name object
                  #'agent-repl-wire-decode-roster-open-row-space-name)
           :kind (agent-repl-wire--decode-oneof
                  "RosterOpenRowSpace" 'kind object
                  '((repository :repository agent-repl-wire-decode-roster-open-row-space-repository)
                    (subsection :subsection agent-repl-wire-decode-roster-open-row-space-subsection)
                    (oneShots :one-shots agent-repl-wire-decode-roster-open-row-space-one-shots)
                    (mergeQueue :merge-queue agent-repl-wire-decode-roster-open-row-space-merge-queue)))))))

;; Every arm of `RosterOpenRowFoldCover' is an empty message: the arm is the
;; row's standing under the folds.
(defun agent-repl-wire-decode-roster-open-row-fold-cover-uncovered (value)
  "Decode VALUE as the empty message `RosterOpenRowFoldCoverUncovered'."
  (agent-repl-wire--decode-empty "RosterOpenRowFoldCoverUncovered" value))

(defun agent-repl-wire-decode-roster-open-row-fold-cover-hidden (value)
  "Decode VALUE as the empty message `RosterOpenRowFoldCoverHidden'."
  (agent-repl-wire--decode-empty "RosterOpenRowFoldCoverHidden" value))

(defun agent-repl-wire-decode-roster-open-row-fold-cover-surfaced (value)
  "Decode VALUE as the empty message `RosterOpenRowFoldCoverSurfaced'."
  (agent-repl-wire--decode-empty "RosterOpenRowFoldCoverSurfaced" value))

(defun agent-repl-wire-decode-roster-open-row-fold-cover (value)
  "Decode VALUE as `RosterOpenRowFoldCover', a plist `(:cover ARM)'.
`:uncovered' rows no fold covers; `:hidden' rows a fold covers and hides;
`:surfaced' rows a fold covers and draws anyway."
  (let ((object (agent-repl-wire--object "RosterOpenRowFoldCover" value)))
    (agent-repl-wire--check-keys "RosterOpenRowFoldCover" object '(uncovered hidden surfaced))
    (agent-repl-wire--decoded
     "RosterOpenRowFoldCover"
     (list :cover (agent-repl-wire--decode-oneof
                   "RosterOpenRowFoldCover" 'cover object
                   '((uncovered :uncovered agent-repl-wire-decode-roster-open-row-fold-cover-uncovered)
                     (hidden :hidden agent-repl-wire-decode-roster-open-row-fold-cover-hidden)
                     (surfaced :surfaced agent-repl-wire-decode-roster-open-row-fold-cover-surfaced)))))))

(defun agent-repl-wire-decode-roster-open-row (value)
  "Decode VALUE as `RosterOpenRow'.  ITS ROW CARRIES ITS IDENTITY ALONE
\(`agent-repl-wire-decode-roster-row-identity'): the content is the push\='s.
The plist is `(:row ROW :tab TAB :children ROWS :repository-blocks BLOCKS
:children-fold FOLD :fold-cover COVER :recency-gutter GUTTER
:fold-hides HIDES :space SPACE)'.  CHILDREN are
the row's open children of its own repository, each itself an open row, in
drawn order; BLOCKS are
its children of other repositories, one `RosterOpenRowRepositoryBlock' per
repository, drawn after CHILDREN.  FOLD is set exactly when the row has a
child of either kind, and folds them all.  COVER is the row's standing under
the folds (`agent-repl-wire-decode-roster-open-row-fold-cover').  GUTTER is
the recency gutter (`agent-repl-wire-decode-roster-open-row-recency-gutter'),
nil when the recency walk reaches no tab of the row soon.  HIDES is the
row's fold indicator (`agent-repl-wire-decode-roster-fold-hides'), nil
unless its collapsed children fold hides a workspace.  SPACE is the space
the row's workspace leads, drawn as that space's header
\(`agent-repl-wire-decode-roster-open-row-space'), nil on an ordinary row:
EVERY SPACE IS ITS LEAD'S ROW, so the Open section is one tree of this
message."
  (let ((object (agent-repl-wire--object "RosterOpenRow" value)))
    (agent-repl-wire--check-keys "RosterOpenRow" object '(row tab children repositoryBlocks childrenFold foldCover recencyGutter foldHides space))
    (agent-repl-wire--decoded
     "RosterOpenRow"
     (list :row (agent-repl-wire--decode-message
                 "RosterOpenRow" 'row object #'agent-repl-wire-decode-roster-row-identity)
           :tab (agent-repl-wire--decode-message
                 "RosterOpenRow" 'tab object #'agent-repl-wire-decode-roster-open-row-tab)
           :children (agent-repl-wire--decode-repeated
                      "RosterOpenRow" 'children object #'agent-repl-wire-decode-roster-open-row)
           :repository-blocks (agent-repl-wire--decode-repeated
                               "RosterOpenRow" 'repositoryBlocks object
                               #'agent-repl-wire-decode-roster-open-row-repository-block)
           :children-fold (agent-repl-wire--decode-optional-message
                           "RosterOpenRow" 'childrenFold object
                           #'agent-repl-wire-decode-roster-open-row-children-fold)
           :fold-cover (agent-repl-wire--decode-message
                        "RosterOpenRow" 'foldCover object
                        #'agent-repl-wire-decode-roster-open-row-fold-cover)
           :recency-gutter (agent-repl-wire--decode-optional-message
                            "RosterOpenRow" 'recencyGutter object
                            #'agent-repl-wire-decode-roster-open-row-recency-gutter)
           :fold-hides (agent-repl-wire--decode-optional-message
                        "RosterOpenRow" 'foldHides object
                        #'agent-repl-wire-decode-roster-fold-hides)
           :space (agent-repl-wire--decode-optional-message
                   "RosterOpenRow" 'space object
                   #'agent-repl-wire-decode-roster-open-row-space)))))

(defun agent-repl-wire-roster--decode-key-number (message-name value)
  "Decode VALUE as MESSAGE-NAME, a row's key number `{number}', and return it.
The number a shown section's row takes from the number keys (B25), from 1."
  (let ((object (agent-repl-wire--object message-name value)))
    (agent-repl-wire--check-keys message-name object '(number))
    (agent-repl-wire--decode-uint32 message-name 'number object)))

(defun agent-repl-wire-decode-roster-backlog-row-key-number (value)
  "Decode VALUE as `RosterBacklogRowKeyNumber' and return its number."
  (agent-repl-wire-roster--decode-key-number "RosterBacklogRowKeyNumber" value))

(defun agent-repl-wire-decode-roster-merged-row-key-number (value)
  "Decode VALUE as `RosterMergedRowKeyNumber' and return its number."
  (agent-repl-wire-roster--decode-key-number "RosterMergedRowKeyNumber" value))

(defun agent-repl-wire-decode-roster-backlog-row (value)
  "Decode VALUE as `RosterBacklogRow', a plist `(:row ROW :key-number K)'.
ROW carries its identity alone (`agent-repl-wire-decode-roster-row-identity').
A backlogged row stands alone: a move into the backlog clears the
workspace's parent, so it has no family to nest.  K is the number
`M-<number>' selects the row by while the Backlog is the section shown
\(B25), nil while another section is."
  (let ((object (agent-repl-wire--object "RosterBacklogRow" value)))
    (agent-repl-wire--check-keys "RosterBacklogRow" object '(row keyNumber))
    (agent-repl-wire--decoded
     "RosterBacklogRow"
     (list :row (agent-repl-wire--decode-message
                 "RosterBacklogRow" 'row object #'agent-repl-wire-decode-roster-row-identity)
           :key-number (agent-repl-wire--decode-optional-message
                        "RosterBacklogRow" 'keyNumber object
                        #'agent-repl-wire-decode-roster-backlog-row-key-number)))))

(defun agent-repl-wire-decode-roster-backlog-rows (value)
  "Decode VALUE as `RosterBacklogRows', a plist `(:rows BACKLOG-ROWS)'."
  (agent-repl-wire--decode-row-list "RosterBacklogRows" value #'agent-repl-wire-decode-roster-backlog-row))

(defun agent-repl-wire-decode-roster-merged-row (value)
  "Decode VALUE as `RosterMergedRow', a plist `(:row ROW :key-number K)'.
It nests nothing.  K is the number `M-<number>' selects the row by while
Recently Merged is the section shown (B25), nil while another section is."
  (let ((object (agent-repl-wire--object "RosterMergedRow" value)))
    (agent-repl-wire--check-keys "RosterMergedRow" object '(row keyNumber))
    (agent-repl-wire--decoded
     "RosterMergedRow"
     (list :row (agent-repl-wire--decode-message
                 "RosterMergedRow" 'row object #'agent-repl-wire-decode-roster-row)
           :key-number (agent-repl-wire--decode-optional-message
                        "RosterMergedRow" 'keyNumber object
                        #'agent-repl-wire-decode-roster-merged-row-key-number)))))

(defun agent-repl-wire-decode-roster-merged-rows (value)
  "Decode VALUE as `RosterMergedRows', a plist `(:rows MERGED-ROWS)'."
  (agent-repl-wire--decode-row-list "RosterMergedRows" value #'agent-repl-wire-decode-roster-merged-row))

(defun agent-repl-wire-decode-roster-closed-row (value)
  "Decode VALUE as `RosterClosedRow', a plist `(:row ROW)'.  It nests nothing."
  (let ((object (agent-repl-wire--object "RosterClosedRow" value)))
    (agent-repl-wire--check-keys "RosterClosedRow" object '(row))
    (agent-repl-wire--decoded
     "RosterClosedRow"
     (list :row (agent-repl-wire--decode-message
                 "RosterClosedRow" 'row object #'agent-repl-wire-decode-roster-row)))))

(defun agent-repl-wire-decode-roster-closed-rows (value)
  "Decode VALUE as `RosterClosedRows', a plist `(:rows CLOSED-ROWS)'.
Every closed workspace that is not a recent merge, which no section draws
but the editor's switcher reaches."
  (agent-repl-wire--decode-row-list "RosterClosedRows" value #'agent-repl-wire-decode-roster-closed-row))

;;;; ---- Sections ----

(defun agent-repl-wire-decode-roster-section-header-label (value)
  "Decode `RosterSectionHeader''s `label' field VALUE as a RosterLabel."
  (agent-repl-wire-decode-roster-label value))

(defun agent-repl-wire-decode-roster-section-header-count (value)
  "Decode `RosterSectionHeader''s `count' field VALUE as a RosterSectionCount."
  (agent-repl-wire-decode-roster-section-count value))

(defun agent-repl-wire-decode-roster-section-header (value)
  "Decode VALUE as `RosterSectionHeader', a plist `(:label :count)'.
Fold state is WEBVIEW-LOCAL and is no element of this view."
  (let ((object (agent-repl-wire--object "RosterSectionHeader" value)))
    (agent-repl-wire--check-keys "RosterSectionHeader" object '(label count))
    (agent-repl-wire--decoded
     "RosterSectionHeader"
     (list :label (agent-repl-wire--decode-message
                   "RosterSectionHeader" 'label object
                   #'agent-repl-wire-decode-roster-section-header-label)
           :count (agent-repl-wire--decode-message
                   "RosterSectionHeader" 'count object
                   #'agent-repl-wire-decode-roster-section-header-count)))))

(defun agent-repl-wire-decode-roster-repo-key-repository (value)
  "Decode `RosterRepoKey''s `repository' field VALUE as a RepositoryRef."
  (agent-repl-wire-decode-repository-ref value))

(defun agent-repl-wire-decode-roster-repo-key (value)
  "Decode VALUE as `RosterRepoKey', a plist `(:repository REF)'.
The fold key and the join key — and the echo token CreateWorkspace takes
back."
  (let ((object (agent-repl-wire--object "RosterRepoKey" value)))
    (agent-repl-wire--check-keys "RosterRepoKey" object '(repository))
    (agent-repl-wire--decoded
     "RosterRepoKey"
     (list :repository (agent-repl-wire--decode-message
                        "RosterRepoKey" 'repository object
                        #'agent-repl-wire-decode-roster-repo-key-repository)))))

(defun agent-repl-wire-decode-roster-repo-divergence-pending (value)
  "Decode VALUE as the empty message `RosterRepoDivergencePending'."
  (agent-repl-wire--decode-empty "RosterRepoDivergencePending" value))

(defun agent-repl-wire-decode-roster-repo-divergence-counted (value)
  "Decode VALUE as `RosterRepoDivergenceCounted'.
A plist `(:branch :upstream :ahead :behind)'."
  (let ((object (agent-repl-wire--object "RosterRepoDivergenceCounted" value)))
    (agent-repl-wire--check-keys "RosterRepoDivergenceCounted" object
                                 '(branch upstream ahead behind))
    (agent-repl-wire--decoded
     "RosterRepoDivergenceCounted"
     (list :branch (agent-repl-wire--decode-string
                    "RosterRepoDivergenceCounted" 'branch object)
           :upstream (agent-repl-wire--decode-string
                      "RosterRepoDivergenceCounted" 'upstream object)
           :ahead (agent-repl-wire--decode-uint32
                   "RosterRepoDivergenceCounted" 'ahead object)
           :behind (agent-repl-wire--decode-uint32
                    "RosterRepoDivergenceCounted" 'behind object)))))

(defun agent-repl-wire-decode-roster-repo-divergence-no-upstream (value)
  "Decode VALUE as `RosterRepoDivergenceNoUpstream', a plist `(:branch)'."
  (let ((object (agent-repl-wire--object "RosterRepoDivergenceNoUpstream" value)))
    (agent-repl-wire--check-keys "RosterRepoDivergenceNoUpstream" object '(branch))
    (agent-repl-wire--decoded
     "RosterRepoDivergenceNoUpstream"
     (list :branch (agent-repl-wire--decode-string
                    "RosterRepoDivergenceNoUpstream" 'branch object)))))

(defun agent-repl-wire-decode-roster-repo-divergence-failed (value)
  "Decode VALUE as `RosterRepoDivergenceFailed', a plist `(:reason)'."
  (let ((object (agent-repl-wire--object "RosterRepoDivergenceFailed" value)))
    (agent-repl-wire--check-keys "RosterRepoDivergenceFailed" object '(reason))
    (agent-repl-wire--decoded
     "RosterRepoDivergenceFailed"
     (list :reason (agent-repl-wire--decode-string
                    "RosterRepoDivergenceFailed" 'reason object)))))

(defun agent-repl-wire-decode-roster-repo-divergence (value)
  "Decode VALUE as `RosterRepoDivergence', a plist `(:state)'.
The repository's primary branch against its upstream, which the webview
draws as the section label's hover.  Emacs draws nothing from it, but the
codec refuses unknown fields, so it is decoded and validated whole.  THE
ARM IS THE MEASUREMENT'S OUTCOME, and it is never unset."
  (let ((object (agent-repl-wire--object "RosterRepoDivergence" value)))
    (agent-repl-wire--check-keys "RosterRepoDivergence" object
                                 '(pending counted noUpstream failed))
    (agent-repl-wire--decoded
     "RosterRepoDivergence"
     (list :state
           (agent-repl-wire--decode-oneof
            "RosterRepoDivergence" 'state object
            '((pending :pending agent-repl-wire-decode-roster-repo-divergence-pending)
              (counted :counted agent-repl-wire-decode-roster-repo-divergence-counted)
              (noUpstream :no-upstream agent-repl-wire-decode-roster-repo-divergence-no-upstream)
              (failed :failed agent-repl-wire-decode-roster-repo-divergence-failed)))))))

(defun agent-repl-wire-decode-roster-subsection-key (value)
  "Decode VALUE as `RosterSubsectionKey', a plist `(:subsection-id)'.
The ID, NOT the name: a subsection can be renamed without becoming another."
  (let ((object (agent-repl-wire--object "RosterSubsectionKey" value)))
    (agent-repl-wire--check-keys "RosterSubsectionKey" object '(subsectionId))
    (agent-repl-wire--decoded
     "RosterSubsectionKey"
     (list :subsection-id (agent-repl-wire--decode-string
                           "RosterSubsectionKey" 'subsectionId object)))))

;;;; ---- frontend.v1.RosterRepoMergeQueue ----
;; A repository's merge queue, which the webview draws in the repository's
;; Merge Queue group (`RosterMergeQueueRepoGroup').  Emacs draws nothing from it,
;; but the codec refuses unknown fields, so it is decoded and validated
;; whole.

(defun agent-repl-wire-decode-roster-merge-queue-subject (value)
  "Decode VALUE as `RosterMergeQueueSubject'.
A plist `(:workspace REF :name NAME :reveal FEED-ID)': the workspace whose
merge it is, its name, and the bubble a click reveals \(nil when none)."
  (let ((object (agent-repl-wire--object "RosterMergeQueueSubject" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueSubject" object '(workspace name reveal))
    (agent-repl-wire--decoded
     "RosterMergeQueueSubject"
     (list :workspace (agent-repl-wire--decode-message
                       "RosterMergeQueueSubject" 'workspace object #'agent-repl-wire-decode-workspace-ref)
           :name (agent-repl-wire--decode-string "RosterMergeQueueSubject" 'name object)
           :reveal (agent-repl-wire--decode-optional-message
                    "RosterMergeQueueSubject" 'reveal object #'agent-repl-wire-decode-feed-id)))))

(defconst agent-repl-wire--roster-merge-queue-instants
  '((startedAtMs . :started-at-ms) (endedAtMs . :ended-at-ms) (heldSinceMs . :held-since-ms))
  "Each epoch-ms field a merge queue's span messages carry, and its keyword.")

(defun agent-repl-wire--decode-roster-merge-queue-span (message-name value fields)
  "Decode VALUE as MESSAGE-NAME, a message of the epoch-ms FIELDS alone.
Returns a plist keyed by each field's keyword
\(`agent-repl-wire--roster-merge-queue-instants')."
  (let ((object (agent-repl-wire--object message-name value)))
    (agent-repl-wire--check-keys message-name object fields)
    (agent-repl-wire--decoded
     message-name
     (mapcan (lambda (field)
               (list (cdr (assq field agent-repl-wire--roster-merge-queue-instants))
                     (agent-repl-wire--decode-int64 message-name field object)))
             fields))))

(defun agent-repl-wire-decode-roster-merge-queue-stage (value)
  "Decode VALUE as `RosterMergeQueueStage'.
A plist `(:label LABEL :round ROUND :state (:arm ARM :value SPAN))', ARM
`:live', `:held', `:succeeded' or `:failed'."
  (let ((object (agent-repl-wire--object "RosterMergeQueueStage" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueStage" object '(label round live succeeded failed held))
    (agent-repl-wire--decoded
     "RosterMergeQueueStage"
     (list :label (agent-repl-wire--decode-string "RosterMergeQueueStage" 'label object)
           :round (agent-repl-wire--decode-uint32 "RosterMergeQueueStage" 'round object)
           :state (agent-repl-wire--decode-oneof
                   "RosterMergeQueueStage" 'state object
                   `((live :live ,(lambda (v) (agent-repl-wire--decode-roster-merge-queue-span
                                               "RosterMergeQueueStageLive" v '(startedAtMs))))
                     (succeeded :succeeded ,(lambda (v) (agent-repl-wire--decode-roster-merge-queue-span
                                                         "RosterMergeQueueStageSucceeded" v '(startedAtMs endedAtMs))))
                     (failed :failed ,(lambda (v) (agent-repl-wire--decode-roster-merge-queue-span
                                                   "RosterMergeQueueStageFailed" v '(startedAtMs endedAtMs))))
                     (held :held ,(lambda (v) (agent-repl-wire--decode-roster-merge-queue-span
                                               "RosterMergeQueueStageHeld" v '(startedAtMs heldSinceMs))))))))))

(defun agent-repl-wire-decode-roster-merge-queue-head-merging (value)
  "Decode VALUE as `RosterMergeQueueHeadMerging'.
An empty plist: the message carries nothing since its `suspended' mark
retired; a held merge's stages say it is held themselves."
  (let ((object (agent-repl-wire--object "RosterMergeQueueHeadMerging" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueHeadMerging" object '())
    (agent-repl-wire--decoded "RosterMergeQueueHeadMerging" nil)))

(defun agent-repl-wire-decode-roster-merge-queue-active-clock (value)
  "Decode VALUE as `RosterMergeQueueActiveClock'.
A plist `(:active-since-ms MS)': when the merge's active stretch began."
  (let ((object (agent-repl-wire--object "RosterMergeQueueActiveClock" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueActiveClock" object '(activeSinceMs))
    (agent-repl-wire--decoded
     "RosterMergeQueueActiveClock"
     (list :active-since-ms (agent-repl-wire--decode-int64 "RosterMergeQueueActiveClock" 'activeSinceMs object)))))

(defun agent-repl-wire-decode-roster-merge-queue-waiting-clock (value)
  "Decode VALUE as `RosterMergeQueueWaitingClock'.
A plist `(:waiting-since-ms MS :waited-before-ms WAITED)': when the
merge's waiting stretch began, and the waiting it did before, in ms."
  (let ((object (agent-repl-wire--object "RosterMergeQueueWaitingClock" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueWaitingClock" object '(waitingSinceMs waitedBeforeMs))
    (agent-repl-wire--decoded
     "RosterMergeQueueWaitingClock"
     (list :waiting-since-ms (agent-repl-wire--decode-int64 "RosterMergeQueueWaitingClock" 'waitingSinceMs object)
           :waited-before-ms (agent-repl-wire--decode-int64 "RosterMergeQueueWaitingClock" 'waitedBeforeMs object)))))

(defun agent-repl-wire-decode-roster-merge-queue-head-clock (value)
  "Decode VALUE as `RosterMergeQueueHeadClock', `(:arm ARM :value CLOCK)'.
ARM is `:active' (`agent-repl-wire-decode-roster-merge-queue-active-clock')
or `:waiting' (`agent-repl-wire-decode-roster-merge-queue-waiting-clock').
The stretch is never unset."
  (let ((object (agent-repl-wire--object "RosterMergeQueueHeadClock" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueHeadClock" object '(active waiting))
    (agent-repl-wire--decode-oneof
     "RosterMergeQueueHeadClock" 'stretch object
     '((active :active agent-repl-wire-decode-roster-merge-queue-active-clock)
       (waiting :waiting agent-repl-wire-decode-roster-merge-queue-waiting-clock)))))

(defun agent-repl-wire-decode-roster-merge-queue-head (value)
  "Decode VALUE as `RosterMergeQueueHead'.
A plist `(:subject SUBJECT :clock CLOCK :stages STAGES :standing
\(:arm ARM :value V))', ARM `:waiting' or `:merging', CLOCK the head's
\(`agent-repl-wire-decode-roster-merge-queue-head-clock').  The standing
is never unset."
  (let ((object (agent-repl-wire--object "RosterMergeQueueHead" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueHead" object '(subject stages waiting merging clock))
    (agent-repl-wire--decoded
     "RosterMergeQueueHead"
     (list :subject (agent-repl-wire--decode-message
                     "RosterMergeQueueHead" 'subject object #'agent-repl-wire-decode-roster-merge-queue-subject)
           :clock (agent-repl-wire--decode-message
                   "RosterMergeQueueHead" 'clock object #'agent-repl-wire-decode-roster-merge-queue-head-clock)
           :stages (agent-repl-wire--decode-repeated
                    "RosterMergeQueueHead" 'stages object #'agent-repl-wire-decode-roster-merge-queue-stage)
           :standing (agent-repl-wire--decode-oneof
                      "RosterMergeQueueHead" 'standing object
                      `((waiting :waiting ,(lambda (v) (agent-repl-wire--decode-empty "RosterMergeQueueHeadWaiting" v) t))
                        (merging :merging agent-repl-wire-decode-roster-merge-queue-head-merging)))))))

(defun agent-repl-wire-decode-roster-merge-queue-waiting (value)
  "Decode VALUE as `RosterMergeQueueWaiting'.
A plist `(:subject SUBJECT :clock CLOCK)': a merge waiting behind the
head, and its waiting clock
\(`agent-repl-wire-decode-roster-merge-queue-waiting-clock')."
  (let ((object (agent-repl-wire--object "RosterMergeQueueWaiting" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueWaiting" object '(subject clock))
    (agent-repl-wire--decoded
     "RosterMergeQueueWaiting"
     (list :subject (agent-repl-wire--decode-message
                     "RosterMergeQueueWaiting" 'subject object #'agent-repl-wire-decode-roster-merge-queue-subject)
           :clock (agent-repl-wire--decode-message
                   "RosterMergeQueueWaiting" 'clock object #'agent-repl-wire-decode-roster-merge-queue-waiting-clock)))))

(defun agent-repl-wire-decode-roster-merge-queue-pauser (value)
  "Decode VALUE as `RosterMergeQueuePauser', `(:arm ARM :value V)'.
ARM is `:user' (V t), `:workspace' (V the workspace's name), `:host'
\(V what the host could not do) or `:deploy-check' (V t: the queue's
deploy check holds it until the deploy mediator approves a deploy)."
  (let ((object (agent-repl-wire--object "RosterMergeQueuePauser" value)))
    (agent-repl-wire--check-keys "RosterMergeQueuePauser" object '(user workspace host deployCheck))
    (agent-repl-wire--decode-oneof
     "RosterMergeQueuePauser" 'asker object
     `((user :user ,(lambda (v) (agent-repl-wire--decode-empty "RosterMergeQueuePauserUser" v) t))
       (workspace :workspace
                  ,(lambda (v)
                     (let ((ws (agent-repl-wire--object "RosterMergeQueuePauserWorkspace" v)))
                       (agent-repl-wire--check-keys "RosterMergeQueuePauserWorkspace" ws '(name))
                       (agent-repl-wire--decode-string "RosterMergeQueuePauserWorkspace" 'name ws))))
       (host :host
             ,(lambda (v)
                (let ((host (agent-repl-wire--object "RosterMergeQueuePauserHost" v)))
                  (agent-repl-wire--check-keys "RosterMergeQueuePauserHost" host '(cause))
                  (agent-repl-wire--decode-string "RosterMergeQueuePauserHost" 'cause host))))
       (deployCheck :deploy-check
                    ,(lambda (v) (agent-repl-wire--decode-empty "RosterMergeQueuePauserDeployCheck" v) t))))))

(defun agent-repl-wire-decode-roster-merge-queue-paused (value)
  "Decode VALUE as `RosterMergeQueuePaused'.
A plist `(:paused-at-ms MS :by BY :hard HARD)': when the queue was paused
and who paused it (each nil for a pause recorded before the daemon kept
them), and t for a hard stop."
  (let ((object (agent-repl-wire--object "RosterMergeQueuePaused" value)))
    (agent-repl-wire--check-keys "RosterMergeQueuePaused" object '(pausedAtMs by hard))
    (agent-repl-wire--decoded
     "RosterMergeQueuePaused"
     (list :paused-at-ms (agent-repl-wire--decode-optional-int64 "RosterMergeQueuePaused" 'pausedAtMs object)
           :by (agent-repl-wire--decode-optional-message
                "RosterMergeQueuePaused" 'by object #'agent-repl-wire-decode-roster-merge-queue-pauser)
           :hard (agent-repl-wire--decode-bool "RosterMergeQueuePaused" 'hard object)))))

(defun agent-repl-wire-decode-roster-repo-merge-queue (value)
  "Decode VALUE as `RosterRepoMergeQueue'.
A plist `(:head HEAD :waiting WAITING :paused PAUSED :fixing-tests FIXING
:resolving-conflicts RESOLVING :awaiting-fixing-tests AWAITING-FIXING
:github GITHUB :off-queue OFF-QUEUE :mediation MEDIATION)': the
merge at the head (nil only while the line is empty and a merge stands out
of line or a workspace stands in a GitHub merge queue), the merges waiting
behind it, the queue's pause
\(`agent-repl-wire-decode-roster-merge-queue-paused'), nil while it runs,
the one merge fixing tests (nil while none does), every merge resolving
conflicts, and the merges awaiting the fixing-tests slot in the order each is
granted it \(`agent-repl-wire-decode-roster-merge-queue-repair'), the workspaces
standing in a GitHub merge queue
\(`agent-repl-wire-decode-roster-merge-queue-github-entry'), and the merges
that left the queue without landing
\(`agent-repl-wire-decode-roster-merge-queue-off-queue'), and the deploy
mediation the queue waits on, nil while it waits on none
\(`agent-repl-wire-decode-roster-merge-queue-mediation')."
  (let ((object (agent-repl-wire--object "RosterRepoMergeQueue" value)))
    (agent-repl-wire--check-keys "RosterRepoMergeQueue" object
                                 '(head waiting paused fixingTests resolvingConflicts
                                        awaitingFixingTests github offQueue mediation))
    (agent-repl-wire--decoded
     "RosterRepoMergeQueue"
     (list :head (agent-repl-wire--decode-optional-message
                  "RosterRepoMergeQueue" 'head object #'agent-repl-wire-decode-roster-merge-queue-head)
           :waiting (agent-repl-wire--decode-repeated
                     "RosterRepoMergeQueue" 'waiting object #'agent-repl-wire-decode-roster-merge-queue-waiting)
           :paused (agent-repl-wire--decode-optional-message
                    "RosterRepoMergeQueue" 'paused object
                    #'agent-repl-wire-decode-roster-merge-queue-paused)
           :fixing-tests (agent-repl-wire--decode-optional-message
                          "RosterRepoMergeQueue" 'fixingTests object
                          (lambda (v) (agent-repl-wire-decode-roster-merge-queue-repair
                                       "RosterMergeQueueFixingTests" v #'agent-repl-wire-decode-roster-merge-queue-active-clock)))
           :resolving-conflicts (agent-repl-wire--decode-repeated
                                 "RosterRepoMergeQueue" 'resolvingConflicts object
                                 (lambda (v) (agent-repl-wire-decode-roster-merge-queue-repair
                                              "RosterMergeQueueResolvingConflicts" v #'agent-repl-wire-decode-roster-merge-queue-active-clock)))
           :awaiting-fixing-tests (agent-repl-wire--decode-repeated
                                   "RosterRepoMergeQueue" 'awaitingFixingTests object
                                   (lambda (v) (agent-repl-wire-decode-roster-merge-queue-repair
                                                "RosterMergeQueueAwaitingFixingTests" v #'agent-repl-wire-decode-roster-merge-queue-waiting-clock)))
           :github (agent-repl-wire--decode-repeated
                    "RosterRepoMergeQueue" 'github object
                    #'agent-repl-wire-decode-roster-merge-queue-github-entry)
           :off-queue (agent-repl-wire--decode-repeated
                       "RosterRepoMergeQueue" 'offQueue object
                       #'agent-repl-wire-decode-roster-merge-queue-off-queue)
           :mediation (agent-repl-wire--decode-optional-message
                       "RosterRepoMergeQueue" 'mediation object
                       #'agent-repl-wire-decode-roster-merge-queue-mediation)))))

(defun agent-repl-wire-decode-roster-merge-queue-mediation (value)
  "Decode VALUE as `RosterMergeQueueMediation'.
A plist `(:standing STANDING :target TARGET)': where the deploy check the
queue waits on stands, `:waiting' (the deploy still rolls out),
`:checking' (the chain's intake assesses it), `:fixing' (a remediation
workspace fixes it, or what its own gate failed on) or `:testing' (a
remediation's or an escalation's fix runs its gate and lands while its
workspace stands by in the backlog) or `:escalated' (the check waits on
the user's escalation), and TARGET, the workspace ref a click on its
label selects.
TARGET is nil only while a deploy with no intake rolls out, or while an
escalation is still being made; the standing is never unset."
  (let ((object (agent-repl-wire--object "RosterMergeQueueMediation" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueMediation" object '(waiting checking fixing testing escalated))
    (let ((standing (agent-repl-wire--decode-oneof
                     "RosterMergeQueueMediation" 'standing object
                     `((waiting :waiting ,(lambda (v) (agent-repl-wire--decode-roster-mediation-standing
                                                       "RosterMergeQueueMediationWaiting" v nil)))
                       (checking :checking ,(lambda (v) (agent-repl-wire--decode-roster-mediation-standing
                                                         "RosterMergeQueueMediationChecking" v t)))
                       (fixing :fixing ,(lambda (v) (agent-repl-wire--decode-roster-mediation-standing
                                                     "RosterMergeQueueMediationFixing" v t)))
                       (testing :testing ,(lambda (v) (agent-repl-wire--decode-roster-mediation-standing
                                                       "RosterMergeQueueMediationTesting" v t)))
                       (escalated :escalated ,(lambda (v) (agent-repl-wire--decode-roster-mediation-standing
                                                           "RosterMergeQueueMediationEscalated" v nil)))))))
      (agent-repl-wire--decoded
       "RosterMergeQueueMediation"
       (list :standing (plist-get standing :arm)
             :target (plist-get standing :value))))))

(defun agent-repl-wire--decode-roster-mediation-standing (message-name value required)
  "Decode VALUE as the standing MESSAGE-NAME, answering its target's ref.
The target is a `RosterMergeQueueMediationTarget'; REQUIRED says whether
the standing must carry one."
  (let ((object (agent-repl-wire--object message-name value)))
    (agent-repl-wire--check-keys message-name object '(target))
    (let ((target (if required
                      (agent-repl-wire--decode-message message-name 'target object
                                                       #'agent-repl-wire--decode-roster-mediation-target)
                    (agent-repl-wire--decode-optional-message message-name 'target object
                                                              #'agent-repl-wire--decode-roster-mediation-target))))
      target)))

(defun agent-repl-wire--decode-roster-mediation-target (value)
  "Decode VALUE as `RosterMergeQueueMediationTarget', answering its workspace ref."
  (let ((object (agent-repl-wire--object "RosterMergeQueueMediationTarget" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueMediationTarget" object '(workspace))
    (agent-repl-wire--decode-message "RosterMergeQueueMediationTarget" 'workspace object
                                     #'agent-repl-wire-decode-workspace-ref)))

(defun agent-repl-wire-decode-roster-merge-queue-off-queue (value)
  "Decode VALUE as `RosterMergeQueueOffQueue'.
A plist `(:subject SUBJECT :cause CAUSE :requeue REF :discard REF)': a
merge that left its queue without landing, why (the sidebar's words), and
the merge's own workspace its requeue and discard controls name."
  (let ((object (agent-repl-wire--object "RosterMergeQueueOffQueue" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueOffQueue" object '(subject cause requeue discard))
    (agent-repl-wire--decoded
     "RosterMergeQueueOffQueue"
     (list :subject (agent-repl-wire--decode-message
                     "RosterMergeQueueOffQueue" 'subject object
                     #'agent-repl-wire-decode-roster-merge-queue-subject)
           :cause (agent-repl-wire--decode-message
                   "RosterMergeQueueOffQueue" 'cause object
                   #'agent-repl-wire-decode-roster-merge-queue-off-queue-cause)
           :requeue (agent-repl-wire--decode-message
                     "RosterMergeQueueOffQueue" 'requeue object
                     (lambda (v) (agent-repl-wire-decode-roster-merge-queue-off-queue-control "RosterMergeQueueOffQueueRequeue" v)))
           :discard (agent-repl-wire--decode-message
                     "RosterMergeQueueOffQueue" 'discard object
                     (lambda (v) (agent-repl-wire-decode-roster-merge-queue-off-queue-control "RosterMergeQueueOffQueueDiscard" v)))))))

(defun agent-repl-wire-decode-roster-merge-queue-off-queue-cause (value)
  "Decode VALUE as `RosterMergeQueueOffQueueCause': a plist `(:text TEXT)'."
  (let ((object (agent-repl-wire--object "RosterMergeQueueOffQueueCause" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueOffQueueCause" object '(text))
    (agent-repl-wire--decoded
     "RosterMergeQueueOffQueueCause"
     (list :text (agent-repl-wire--decode-string "RosterMergeQueueOffQueueCause" 'text object)))))

(defun agent-repl-wire-decode-roster-merge-queue-off-queue-control (message value)
  "Decode VALUE as MESSAGE, a requeue or discard control.
MESSAGE is `RosterMergeQueueOffQueueRequeue' or
`RosterMergeQueueOffQueueDiscard'.  A plist `(:merge REF)': the merge's own
workspace (`agent-repl-wire-decode-workspace-ref')."
  (let ((object (agent-repl-wire--object message value)))
    (agent-repl-wire--check-keys message object '(merge))
    (agent-repl-wire--decoded
     message
     (list :merge (agent-repl-wire--decode-message
                   message 'merge object #'agent-repl-wire-decode-workspace-ref)))))

(defun agent-repl-wire-decode-roster-merge-queue-github-entry (value)
  "Decode VALUE as `RosterMergeQueueGithubEntry'.
A plist `(:subject SUBJECT :place PLACE :queued-at-ms MS)': a workspace
whose owned pull request stands in a GitHub merge queue, its place there
\(`agent-repl-wire-decode-roster-merge-queue-github-place'), and when the
pull request joined the queue."
  (let ((object (agent-repl-wire--object "RosterMergeQueueGithubEntry" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueGithubEntry" object '(subject place queuedAtMs))
    (agent-repl-wire--decoded
     "RosterMergeQueueGithubEntry"
     (list :subject (agent-repl-wire--decode-message
                     "RosterMergeQueueGithubEntry" 'subject object
                     #'agent-repl-wire-decode-roster-merge-queue-subject)
           :place (agent-repl-wire--decode-message
                   "RosterMergeQueueGithubEntry" 'place object
                   #'agent-repl-wire-decode-roster-merge-queue-github-place)
           :queued-at-ms (agent-repl-wire--decode-int64 "RosterMergeQueueGithubEntry" 'queuedAtMs object)))))

(defun agent-repl-wire-decode-roster-merge-queue-github-place (value)
  "Decode VALUE as `RosterMergeQueueGithubPlace'.
A plist `(:place N :total M)': the 1-based place in the GitHub merge queue,
and how many entries the queue holds."
  (let ((object (agent-repl-wire--object "RosterMergeQueueGithubPlace" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueGithubPlace" object '(place total))
    (agent-repl-wire--decoded
     "RosterMergeQueueGithubPlace"
     (list :place (agent-repl-wire--decode-uint32 "RosterMergeQueueGithubPlace" 'place object)
           :total (agent-repl-wire--decode-uint32 "RosterMergeQueueGithubPlace" 'total object)))))

(defun agent-repl-wire-decode-roster-merge-queue-repair (message value clock-decoder)
  "Decode VALUE as MESSAGE, one merge at or awaiting a repair slot.
MESSAGE is one of the three shapes that share it:
`RosterMergeQueueFixingTests', `RosterMergeQueueResolvingConflicts' and
`RosterMergeQueueAwaitingFixingTests'.  A plist `(:subject SUBJECT
:clock CLOCK)': the merge, and its clock, decoded by CLOCK-DECODER (the
active clock's at a repair, the waiting clock's while it awaits one)."
  (let ((object (agent-repl-wire--object message value)))
    (agent-repl-wire--check-keys message object '(subject clock))
    (agent-repl-wire--decoded
     message
     (list :subject (agent-repl-wire--decode-message
                     message 'subject object #'agent-repl-wire-decode-roster-merge-queue-subject)
           :clock (agent-repl-wire--decode-message message 'clock object clock-decoder)))))

(defun agent-repl-wire-decode-roster-merged-section-header (value)
  "Decode `RosterMergedSection''s `header' field VALUE.
A plist `(:label L :count C)': the Recently Merged section's header
carries its COUNT, every merged workspace of every group, since its rows
are paged on demand and the count is then the only account of the merges
not drawn."
  (agent-repl-wire-decode-roster-section-header value))

(defun agent-repl-wire-decode-roster-merge-queue-section-header (value)
  "Decode `RosterMergeQueueSection''s `header' field VALUE, `(:label L)'.
The Merge Queue section's header carries NO count."
  (let ((object (agent-repl-wire--object "RosterSectionHeader" value)))
    (agent-repl-wire--check-keys "RosterSectionHeader" object '(label))
    (agent-repl-wire--decoded
     "RosterSectionHeader"
     (list :label (agent-repl-wire--decode-message
                   "RosterSectionHeader" 'label object
                   #'agent-repl-wire-decode-roster-section-header-label)))))

(defun agent-repl-wire-decode-roster-merged-repo-group-key (value)
  "Decode `RosterMergedRepoGroup''s `key' field VALUE as a RosterRepoKey."
  (agent-repl-wire-decode-roster-repo-key value))

(defun agent-repl-wire-decode-roster-merged-repo-group-header-label (value)
  "Decode `RosterMergedRepoGroupHeader''s `label' field VALUE."
  (agent-repl-wire-decode-roster-label value))

(defun agent-repl-wire-decode-roster-merged-repo-group-header (value)
  "Decode VALUE as `RosterMergedRepoGroupHeader', a plist `(:label L)'.
A group's header is its repository's label and nothing to toggle."
  (let ((object (agent-repl-wire--object "RosterMergedRepoGroupHeader" value)))
    (agent-repl-wire--check-keys "RosterMergedRepoGroupHeader" object '(label))
    (agent-repl-wire--decoded
     "RosterMergedRepoGroupHeader"
     (list :label (agent-repl-wire--decode-message
                   "RosterMergedRepoGroupHeader" 'label object
                   #'agent-repl-wire-decode-roster-merged-repo-group-header-label)))))

(defun agent-repl-wire-decode-roster-merged-repo-group-count (value)
  "Decode VALUE as `RosterMergedRepoGroupCount', a plist `(:merges N)'."
  (let ((object (agent-repl-wire--object "RosterMergedRepoGroupCount" value)))
    (agent-repl-wire--check-keys "RosterMergedRepoGroupCount" object '(merges))
    (agent-repl-wire--decoded
     "RosterMergedRepoGroupCount"
     (list :merges (agent-repl-wire--decode-uint32
                    "RosterMergedRepoGroupCount" 'merges object)))))

(defun agent-repl-wire-decode-roster-merged-repo-group-latest (value)
  "Decode VALUE as `RosterMergedRepoGroupLatest', a plist `(:merged-at-ms MS)'."
  (let ((object (agent-repl-wire--object "RosterMergedRepoGroupLatest" value)))
    (agent-repl-wire--check-keys "RosterMergedRepoGroupLatest" object '(mergedAtMs))
    (agent-repl-wire--decoded
     "RosterMergedRepoGroupLatest"
     (list :merged-at-ms (agent-repl-wire--decode-int64
                          "RosterMergedRepoGroupLatest" 'mergedAtMs object)))))

(defun agent-repl-wire-decode-roster-merged-repo-group-recent-merge (value)
  "Decode VALUE as `RosterMergedRepoGroupRecentMerge'.
A plist `(:merged-at-ms MS :commits N-or-nil)': COMMITS is nil when the
daemon has no count for the merge, never zero for an uncounted one."
  (let ((object (agent-repl-wire--object "RosterMergedRepoGroupRecentMerge" value)))
    (agent-repl-wire--check-keys "RosterMergedRepoGroupRecentMerge" object
                                 '(mergedAtMs commits))
    (agent-repl-wire--decoded
     "RosterMergedRepoGroupRecentMerge"
     (list :merged-at-ms (agent-repl-wire--decode-int64
                          "RosterMergedRepoGroupRecentMerge" 'mergedAtMs object)
           :commits (agent-repl-wire--decode-optional-uint32
                     "RosterMergedRepoGroupRecentMerge" 'commits object)))))

(defun agent-repl-wire-decode-roster-merged-repo-group-summary (value)
  "Decode VALUE as `RosterMergedRepoGroupSummary'.
A plist `(:count C :latest L :recent MERGES)': what a group's header says
about ALL its merges, whichever pages of its rows are loaded.  Emacs draws
none of it; it is decoded because the codec refuses unknown fields."
  (let ((object (agent-repl-wire--object "RosterMergedRepoGroupSummary" value)))
    (agent-repl-wire--check-keys "RosterMergedRepoGroupSummary" object
                                 '(count latest recent))
    (agent-repl-wire--decoded
     "RosterMergedRepoGroupSummary"
     (list :count (agent-repl-wire--decode-message
                   "RosterMergedRepoGroupSummary" 'count object
                   #'agent-repl-wire-decode-roster-merged-repo-group-count)
           :latest (agent-repl-wire--decode-message
                    "RosterMergedRepoGroupSummary" 'latest object
                    #'agent-repl-wire-decode-roster-merged-repo-group-latest)
           :recent (agent-repl-wire--decode-repeated
                    "RosterMergedRepoGroupSummary" 'recent object
                    #'agent-repl-wire-decode-roster-merged-repo-group-recent-merge)))))

(defun agent-repl-wire-decode-roster-merged-repo-group (value)
  "Decode VALUE as `RosterMergedRepoGroup'.
A plist `(:key :header :summary)'.  One repository in the Recently Merged
section: its SUMMARY, never its rows, which are paged on demand
\(`agent-repl-wire-decode-list-merged-workspaces-response')."
  (let ((object (agent-repl-wire--object "RosterMergedRepoGroup" value)))
    (agent-repl-wire--check-keys "RosterMergedRepoGroup" object
                                 '(key header summary))
    (agent-repl-wire--decoded
     "RosterMergedRepoGroup"
     (list :key (agent-repl-wire--decode-message
                 "RosterMergedRepoGroup" 'key object
                 #'agent-repl-wire-decode-roster-merged-repo-group-key)
           :header (agent-repl-wire--decode-message
                    "RosterMergedRepoGroup" 'header object
                    #'agent-repl-wire-decode-roster-merged-repo-group-header)
           :summary (agent-repl-wire--decode-message
                     "RosterMergedRepoGroup" 'summary object
                     #'agent-repl-wire-decode-roster-merged-repo-group-summary)))))

(defun agent-repl-wire-decode-roster-merged-section-expanded (value)
  "Decode VALUE as the empty message `RosterMergedSectionExpanded'."
  (agent-repl-wire--decode-empty "RosterMergedSectionExpanded" value))

(defun agent-repl-wire-decode-roster-merged-section-collapsed (value)
  "Decode VALUE as the empty message `RosterMergedSectionCollapsed'."
  (agent-repl-wire--decode-empty "RosterMergedSectionCollapsed" value))

(defun agent-repl-wire-decode-roster-merged-section-fold (object)
  "Decode `RosterMergedSection''s `fold' oneof from OBJECT.
THE ARM IS THE FOLD, the daemon's view state; it is never unset."
  (agent-repl-wire--decode-oneof
   "RosterMergedSection" 'fold object
   '((expanded :expanded agent-repl-wire-decode-roster-merged-section-expanded)
     (collapsed :collapsed agent-repl-wire-decode-roster-merged-section-collapsed))))

(defun agent-repl-wire-decode-roster-merged-revision (value)
  "Decode VALUE as `RosterMergedRevision', a plist `(:revision N)'.
The identity of one set of merged workspaces: only equality is read off it."
  (let ((object (agent-repl-wire--object "RosterMergedRevision" value)))
    (agent-repl-wire--check-keys "RosterMergedRevision" object '(revision))
    (agent-repl-wire--decoded
     "RosterMergedRevision"
     (list :revision (agent-repl-wire--decode-uint64
                      "RosterMergedRevision" 'revision object)))))

(defun agent-repl-wire-decode-roster-merged-key-target (value)
  "Decode VALUE as `RosterMergedKeyTarget', `(:number N :workspace REF)'.
The merged workspace `M-N' selects while Recently Merged is shown (B25)."
  (let ((object (agent-repl-wire--object "RosterMergedKeyTarget" value)))
    (agent-repl-wire--check-keys "RosterMergedKeyTarget" object '(number workspace))
    (agent-repl-wire--decoded
     "RosterMergedKeyTarget"
     (list :number (agent-repl-wire--decode-uint32 "RosterMergedKeyTarget" 'number object)
           :workspace (agent-repl-wire--decode-message
                       "RosterMergedKeyTarget" 'workspace object
                       #'agent-repl-wire-decode-workspace-ref)))))

(defun agent-repl-wire-decode-roster-merged-section (value)
  "Decode VALUE as `RosterMergedSection', the RECENTLY MERGED stream.
A plist `(:header :groups :merged-revision :key-targets :fold)'.
The Recently Merged section has no key of its own — the roster carries
exactly one.  It holds one `RosterMergedRepoGroup' per repository with
a recent merge.  KEY-TARGETS are the number keys\=' merged workspaces
while the section is shown (`agent-repl-wire-decode-roster-merged-key-target'),
nil while another is: the rows are paged, so the push states them."
  (let ((object (agent-repl-wire--object "RosterMergedSection" value)))
    (agent-repl-wire--check-keys "RosterMergedSection" object
                                 '(header groups mergedRevision keyTargets expanded collapsed fitted sized))
    (agent-repl-wire--decoded
     "RosterMergedSection"
     (list :header (agent-repl-wire--decode-message
                    "RosterMergedSection" 'header object
                    #'agent-repl-wire-decode-roster-merged-section-header)
           :groups (agent-repl-wire--decode-repeated
                    "RosterMergedSection" 'groups object
                    #'agent-repl-wire-decode-roster-merged-repo-group)
           :merged-revision (agent-repl-wire--decode-message
                             "RosterMergedSection" 'mergedRevision object
                             #'agent-repl-wire-decode-roster-merged-revision)
           :key-targets (agent-repl-wire--decode-repeated
                         "RosterMergedSection" 'keyTargets object
                         #'agent-repl-wire-decode-roster-merged-key-target)
           :fold (agent-repl-wire-decode-roster-merged-section-fold object)))))

;;;; ---- The Merge Queue section ----

(defun agent-repl-wire-decode-roster-merge-queue-repo-group (value)
  "Decode VALUE as `RosterMergeQueueRepoGroup'.
A plist `(:key :header :queue)'.  One repository in the Merge Queue
section: its active queue.  Emacs draws nothing from it."
  (let ((object (agent-repl-wire--object "RosterMergeQueueRepoGroup" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueRepoGroup" object '(key header queue))
    (agent-repl-wire--decoded
     "RosterMergeQueueRepoGroup"
     (list :key (agent-repl-wire--decode-message
                 "RosterMergeQueueRepoGroup" 'key object
                 #'agent-repl-wire-decode-roster-repo-key)
           :header (agent-repl-wire--decode-message
                    "RosterMergeQueueRepoGroup" 'header object
                    #'agent-repl-wire-decode-roster-merged-repo-group-header)
           :queue (agent-repl-wire--decode-message
                   "RosterMergeQueueRepoGroup" 'queue object
                   #'agent-repl-wire-decode-roster-repo-merge-queue)))))

(defun agent-repl-wire-decode-roster-merge-queue-section-expanded (value)
  "Decode VALUE as the empty message `RosterMergeQueueSectionExpanded'."
  (agent-repl-wire--decode-empty "RosterMergeQueueSectionExpanded" value))

(defun agent-repl-wire-decode-roster-merge-queue-section-collapsed (value)
  "Decode VALUE as the empty message `RosterMergeQueueSectionCollapsed'."
  (agent-repl-wire--decode-empty "RosterMergeQueueSectionCollapsed" value))

(defun agent-repl-wire-decode-roster-merge-queue-section (value)
  "Decode VALUE as `RosterMergeQueueSection'.
A plist `(:header :groups :fold)'.  The section has no key of its own —
the roster carries exactly one.  It holds one `RosterMergeQueueRepoGroup'
per repository whose queue is active."
  (let ((object (agent-repl-wire--object "RosterMergeQueueSection" value)))
    (agent-repl-wire--check-keys "RosterMergeQueueSection" object
                                 '(header groups expanded collapsed fitted sized))
    (agent-repl-wire--decoded
     "RosterMergeQueueSection"
     (list :header (agent-repl-wire--decode-message
                    "RosterMergeQueueSection" 'header object
                    #'agent-repl-wire-decode-roster-merge-queue-section-header)
           :groups (agent-repl-wire--decode-repeated
                    "RosterMergeQueueSection" 'groups object
                    #'agent-repl-wire-decode-roster-merge-queue-repo-group)
           :fold (agent-repl-wire--decode-oneof
                  "RosterMergeQueueSection" 'fold object
                  '((expanded :expanded agent-repl-wire-decode-roster-merge-queue-section-expanded)
                    (collapsed :collapsed agent-repl-wire-decode-roster-merge-queue-section-collapsed)))))))

;;;; ---- The backlog ----

(defun agent-repl-wire-decode-roster-backlog-section-header (value)
  "Decode `RosterBacklogSection''s `header' field VALUE."
  (agent-repl-wire-decode-roster-section-header value))

(defun agent-repl-wire-decode-roster-backlog-section-expanded (value)
  "Decode VALUE as the empty message `RosterBacklogSectionExpanded'."
  (agent-repl-wire--decode-empty "RosterBacklogSectionExpanded" value))

(defun agent-repl-wire-decode-roster-backlog-section-collapsed (value)
  "Decode VALUE as the empty message `RosterBacklogSectionCollapsed'."
  (agent-repl-wire--decode-empty "RosterBacklogSectionCollapsed" value))

(defun agent-repl-wire-decode-roster-backlog-section-fold (object)
  "Decode `RosterBacklogSection''s `fold' oneof from OBJECT.
THE ARM IS THE FOLD, the daemon's view state; it is never unset.  It folds
sidebar rows only: a backlogged workspace is off the tab bar either way."
  (agent-repl-wire--decode-oneof
   "RosterBacklogSection" 'fold object
   '((expanded :expanded agent-repl-wire-decode-roster-backlog-section-expanded)
     (collapsed :collapsed agent-repl-wire-decode-roster-backlog-section-collapsed))))

(defun agent-repl-wire-decode-roster-backlog-section (value)
  "Decode VALUE as `RosterBacklogSection', a plist `(:header :backlog-rows :fold)'.
It has no key of its own — the roster carries exactly one — so a `key' on
the wire is an unknown field."
  (let ((object (agent-repl-wire--object "RosterBacklogSection" value)))
    (agent-repl-wire--check-keys "RosterBacklogSection" object
                                 '(header backlogRows expanded collapsed fitted sized))
    (agent-repl-wire--decoded
     "RosterBacklogSection"
     (list :header (agent-repl-wire--decode-message
                    "RosterBacklogSection" 'header object
                    #'agent-repl-wire-decode-roster-backlog-section-header)
           :backlog-rows (agent-repl-wire--decode-message
                         "RosterBacklogSection" 'backlogRows object
                         #'agent-repl-wire-decode-roster-backlog-rows)
           :fold (agent-repl-wire-decode-roster-backlog-section-fold object)))))

;;;; ---- The open-workspaces section ----

(defun agent-repl-wire-decode-roster-open-section-label (value)
  "Decode `RosterOpenSection''s `label' field VALUE."
  (agent-repl-wire-decode-roster-label value))

(defun agent-repl-wire-decode-roster-open-section-expanded (value)
  "Decode VALUE as the empty message `RosterOpenSectionExpanded'."
  (agent-repl-wire--decode-empty "RosterOpenSectionExpanded" value))

(defun agent-repl-wire-decode-roster-open-section-collapsed (value)
  "Decode VALUE as the empty message `RosterOpenSectionCollapsed'."
  (agent-repl-wire--decode-empty "RosterOpenSectionCollapsed" value))

(defun agent-repl-wire-decode-roster-open-section (value)
  "Decode VALUE as `RosterOpenSection'.
The result is a plist `(:label :fold)'.
The heading over the repositories' spaces; its fold folds sidebar rows
only, so the tab bar reads nothing off it.  It is decoded because the
codec refuses unknown fields."
  (let ((object (agent-repl-wire--object "RosterOpenSection" value)))
    (agent-repl-wire--check-keys "RosterOpenSection" object
                                 '(label expanded collapsed))
    (agent-repl-wire--decoded
     "RosterOpenSection"
     (list :label (agent-repl-wire--decode-message
                   "RosterOpenSection" 'label object
                   #'agent-repl-wire-decode-roster-open-section-label)
           :fold (agent-repl-wire--decode-oneof
                  "RosterOpenSection" 'fold object
                  '((expanded :expanded agent-repl-wire-decode-roster-open-section-expanded)
                    (collapsed :collapsed agent-repl-wire-decode-roster-open-section-collapsed)))))))

;;;; ---- The views and the roster ----

(defun agent-repl-wire-decode-roster-repository-view-space (value)
  "Decode one element of `RosterRepositoryView''s repeated `spaces'.
VALUE is an open row that MUST lead a repository's space: the view holds
one row per repository, the repository's lead, and every other space is a
row beneath one.  A top-level row with no space, or with a space of another
kind, is a breach."
  (let* ((open (agent-repl-wire-decode-roster-open-row value))
         (kind (plist-get (plist-get open :space) :kind)))
    (unless (eq (plist-get kind :arm) :repository)
      (agent-repl-wire--fail "RosterRepositoryView" 'spaces
                             (format "a top-level row leads no repository's space (its space kind is %S)"
                                     (plist-get kind :arm))))
    open))

(defun agent-repl-wire-decode-roster-repository-view (value)
  "Decode VALUE as `RosterRepositoryView', `(:spaces LIST :open-count C)'.
The rail's one grouping: the open workspaces, one SPACE per repository,
each the repository's lead row (`RosterOpenRow' with a repository space),
its members its children.  THE WHOLE OPEN SECTION IS THIS ONE TREE.
Order is the resolver's; clients do not re-sort.

`sections' is the same Open section in the shape the build before spaces
reads, served beside `spaces' for one release.  It is accepted and never
decoded: this Emacs links only to a daemon that judges its elisp current
\(`lisp/daemon-link.el'), so the daemon it reads always sends `spaces'."
  (let ((object (agent-repl-wire--object "RosterRepositoryView" value)))
    (agent-repl-wire--check-keys "RosterRepositoryView" object '(spaces sections openCount))
    (agent-repl-wire--decoded
     "RosterRepositoryView"
     (list :spaces (agent-repl-wire--decode-repeated
                    "RosterRepositoryView" 'spaces object
                    #'agent-repl-wire-decode-roster-repository-view-space)
           :open-count (agent-repl-wire--decode-message
                        "RosterRepositoryView" 'openCount object
                        #'agent-repl-wire-decode-roster-open-count)))))

(defun agent-repl-wire-decode-roster-current-workspace-workspace (value)
  "Decode `RosterCurrentWorkspace''s `workspace' field VALUE."
  (agent-repl-wire-decode-workspace-ref value))

(defun agent-repl-wire-decode-roster-current-workspace (value)
  "Decode VALUE as `RosterCurrentWorkspace'.
The plist is `(:workspace REF :selection-id ID :switch-started-at-ms MS
:departure-landing LANDING)'.
REF is compared against a row's workspace by IDENTITY, never against a
display name, which is not unique.  ID (\"\" when unset) and MS (nil when
unset) key and time the sidebar's paint of the selection; Emacs reads
neither, and they are decoded because the codec refuses unknown fields.
LANDING is the workspace a close of REF lands the user on, nil when no
other tab is drawn (`agent-repl--teardown-landing-target')."
  (let ((object (agent-repl-wire--object "RosterCurrentWorkspace" value)))
    (agent-repl-wire--check-keys "RosterCurrentWorkspace" object
                                 '(workspace selectionId switchStartedAtMs departureLanding))
    (agent-repl-wire--decoded
     "RosterCurrentWorkspace"
     (list :workspace (agent-repl-wire--decode-message
                       "RosterCurrentWorkspace" 'workspace object
                       #'agent-repl-wire-decode-roster-current-workspace-workspace)
           :selection-id (agent-repl-wire--decode-string
                          "RosterCurrentWorkspace" 'selectionId object)
           :switch-started-at-ms (agent-repl-wire--decode-optional-int64
                                  "RosterCurrentWorkspace" 'switchStartedAtMs object)
           :departure-landing (agent-repl-wire--decode-optional-message
                               "RosterCurrentWorkspace" 'departureLanding object
                               #'agent-repl-wire-decode-workspace-ref)))))

(defun agent-repl-wire-decode-roster-version (value)
  "Decode VALUE as `RosterVersion', a plist `(:text)'.
The agent-repl release the webview draws in the rail's header; the tab
bar reads nothing off it.  Decoded because the codec refuses unknown
fields."
  (let ((object (agent-repl-wire--object "RosterVersion" value)))
    (agent-repl-wire--check-keys "RosterVersion" object '(text))
    (agent-repl-wire--decoded
     "RosterVersion"
     (list :text (agent-repl-wire--decode-string "RosterVersion" 'text object)))))

(defun agent-repl-wire-decode-workspace-roster-repository (value)
  "Decode `WorkspaceRoster''s `repository' field VALUE."
  (agent-repl-wire-decode-roster-repository-view value))

(defun agent-repl-wire-decode-workspace-roster-backlog (value)
  "Decode `WorkspaceRoster''s `backlog' field VALUE."
  (agent-repl-wire-decode-roster-backlog-section value))

(defun agent-repl-wire-decode-workspace-roster-open (value)
  "Decode `WorkspaceRoster''s `open' field VALUE."
  (agent-repl-wire-decode-roster-open-section value))


;;;; ---- The sidebar's apps: the switcher and the thread section ----
;;
;; Emacs draws neither (the webapp's rail does), but it reads both: the
;; thread section is where Emacs learns the threads it opens workspaces for
;; and picks among (threads.el), and the switcher is decoded whole so a
;; roster carrying it is a roster this codec reads.

(defun agent-repl-wire-decode-roster-text (message-name value)
  "Decode VALUE as MESSAGE-NAME, a message whose one field is `text'."
  (let ((object (agent-repl-wire--object message-name value)))
    (agent-repl-wire--check-keys message-name object '(text))
    (agent-repl-wire--decode-string message-name 'text object)))

(defun agent-repl-wire-decode-sidebar-app (value)
  "Decode VALUE as `SidebarApp', the arm keyword `:workspaces' or `:chat'."
  (let ((object (agent-repl-wire--object "SidebarApp" value)))
    (agent-repl-wire--check-keys "SidebarApp" object '(workspaces chat))
    (plist-get
     (agent-repl-wire--decode-oneof
      "SidebarApp" 'app object
      '((workspaces :workspaces agent-repl-wire-decode-sidebar-app-workspaces)
        (chat :chat agent-repl-wire-decode-sidebar-app-chat)))
     :arm)))

(defun agent-repl-wire-decode-sidebar-app-workspaces (value)
  "Decode VALUE as the empty `SidebarAppWorkspaces'."
  (agent-repl-wire--decode-empty "SidebarAppWorkspaces" value))

(defun agent-repl-wire-decode-sidebar-app-chat (value)
  "Decode VALUE as the empty `SidebarAppChat'."
  (agent-repl-wire--decode-empty "SidebarAppChat" value))

(defun agent-repl-wire-decode-roster-app-switcher-title (value)
  "Decode `RosterAppSwitcher''s `title' field VALUE as its text."
  (agent-repl-wire-decode-roster-text "RosterAppSwitcherTitle" value))

(defun agent-repl-wire-decode-roster-app-switcher-option-label (value)
  "Decode `RosterAppSwitcherOption''s `label' field VALUE as its text."
  (agent-repl-wire-decode-roster-text "RosterAppSwitcherOptionLabel" value))


(defun agent-repl-wire-decode-roster-app-switcher-option-shown (value)
  "Decode VALUE as the empty `RosterAppSwitcherOptionShown' and return t."
  (agent-repl-wire--decode-empty "RosterAppSwitcherOptionShown" value)
  t)

(defun agent-repl-wire-decode-roster-app-switcher-option (value)
  "Decode VALUE as `RosterAppSwitcherOption', `(:label :app :shown)'."
  (let ((object (agent-repl-wire--object "RosterAppSwitcherOption" value)))
    (agent-repl-wire--check-keys "RosterAppSwitcherOption" object '(label app shown))
    (agent-repl-wire--decoded
     "RosterAppSwitcherOption"
     (list :label (agent-repl-wire--decode-message
                   "RosterAppSwitcherOption" 'label object
                   #'agent-repl-wire-decode-roster-app-switcher-option-label)
           :app (agent-repl-wire--decode-message
                 "RosterAppSwitcherOption" 'app object #'agent-repl-wire-decode-sidebar-app)
           :shown (agent-repl-wire--decode-optional-message
                   "RosterAppSwitcherOption" 'shown object
                   #'agent-repl-wire-decode-roster-app-switcher-option-shown)))))

(defun agent-repl-wire-decode-roster-app-switcher (value)
  "Decode VALUE as `RosterAppSwitcher', `(:title :shown :options)'.
SHOWN is the app keyword the rail shows, which follows the selection."
  (let ((object (agent-repl-wire--object "RosterAppSwitcher" value)))
    (agent-repl-wire--check-keys "RosterAppSwitcher" object '(title shown options))
    (agent-repl-wire--decoded
     "RosterAppSwitcher"
     (list :title (agent-repl-wire--decode-message
                   "RosterAppSwitcher" 'title object
                   #'agent-repl-wire-decode-roster-app-switcher-title)
           :shown (agent-repl-wire--decode-message
                   "RosterAppSwitcher" 'shown object #'agent-repl-wire-decode-sidebar-app)
           :options (agent-repl-wire--decode-repeated
                     "RosterAppSwitcher" 'options object
                     #'agent-repl-wire-decode-roster-app-switcher-option)))))

;;;; ---- The section heading's menu ----
;;
;; Open, Recently Merged and Backlog are mutually exclusive under one
;; heading (A6); Emacs draws no rail, but its number keys select the rows of
;; the section shown (B25), so the shown arm is read, and the options are
;; decoded whole so a roster carrying them is a roster this codec reads.

(defun agent-repl-wire-decode-roster-shown-section-open (value)
  "Decode VALUE as the empty `RosterShownSectionOpen'."
  (agent-repl-wire--decode-empty "RosterShownSectionOpen" value))

(defun agent-repl-wire-decode-roster-shown-section-recently-merged (value)
  "Decode VALUE as the empty `RosterShownSectionRecentlyMerged'."
  (agent-repl-wire--decode-empty "RosterShownSectionRecentlyMerged" value))

(defun agent-repl-wire-decode-roster-shown-section-backlog (value)
  "Decode VALUE as the empty `RosterShownSectionBacklog'."
  (agent-repl-wire--decode-empty "RosterShownSectionBacklog" value))

(defun agent-repl-wire-decode-roster-shown-section (value)
  "Decode VALUE as `RosterShownSection', the arm keyword of the section shown.
One of `:open', `:recently-merged' or `:backlog'.  THE ARM IS THE SECTION:
unset is malformed, and an arm this codec does not know is an unknown
field."
  (plist-get
   (agent-repl-wire--decode-oneof-message
    "RosterShownSection" 'section value
    '((open :open agent-repl-wire-decode-roster-shown-section-open)
      (recentlyMerged :recently-merged agent-repl-wire-decode-roster-shown-section-recently-merged)
      (backlog :backlog agent-repl-wire-decode-roster-shown-section-backlog)))
   :arm))

(defun agent-repl-wire-decode-roster-section-menu-option-label (value)
  "Decode `RosterSectionMenuOption''s `label' field VALUE as its text."
  (agent-repl-wire-decode-roster-text "RosterSectionMenuOptionLabel" value))

(defun agent-repl-wire-decode-roster-section-menu-option-shown (value)
  "Decode VALUE as the empty `RosterSectionMenuOptionShown' and return t."
  (agent-repl-wire--decode-empty "RosterSectionMenuOptionShown" value)
  t)

(defun agent-repl-wire-decode-roster-section-menu-option (value)
  "Decode VALUE as `RosterSectionMenuOption', `(:label :section :shown)'.
SECTION is the option's section keyword; SHOWN is t on the option drawn
with the check mark, the section shown, and nil on the other two."
  (let ((object (agent-repl-wire--object "RosterSectionMenuOption" value)))
    (agent-repl-wire--check-keys "RosterSectionMenuOption" object '(label section shown))
    (agent-repl-wire--decoded
     "RosterSectionMenuOption"
     (list :label (agent-repl-wire--decode-message
                   "RosterSectionMenuOption" 'label object
                   #'agent-repl-wire-decode-roster-section-menu-option-label)
           :section (agent-repl-wire--decode-message
                     "RosterSectionMenuOption" 'section object
                     #'agent-repl-wire-decode-roster-shown-section)
           :shown (agent-repl-wire--decode-optional-message
                   "RosterSectionMenuOption" 'shown object
                   #'agent-repl-wire-decode-roster-section-menu-option-shown)))))

(defun agent-repl-wire-decode-roster-section-menu (value)
  "Decode VALUE as `RosterSectionMenu', `(:shown SECTION :options OPTIONS)'.
SECTION is the shown section's keyword (`agent-repl-wire-decode-roster-shown-section'),
the one `agent-repl-roster-shown-section' answers."
  (let ((object (agent-repl-wire--object "RosterSectionMenu" value)))
    (agent-repl-wire--check-keys "RosterSectionMenu" object '(shown options))
    (agent-repl-wire--decoded
     "RosterSectionMenu"
     (list :shown (agent-repl-wire--decode-message
                   "RosterSectionMenu" 'shown object
                   #'agent-repl-wire-decode-roster-shown-section)
           :options (agent-repl-wire--decode-repeated
                     "RosterSectionMenu" 'options object
                     #'agent-repl-wire-decode-roster-section-menu-option)))))

(defun agent-repl-wire-decode-roster-thread-new-button (value)
  "Decode VALUE as `RosterThreadNewButton', its label."
  (let ((object (agent-repl-wire--object "RosterThreadNewButton" value)))
    (agent-repl-wire--check-keys "RosterThreadNewButton" object '(label))
    (agent-repl-wire--decode-string "RosterThreadNewButton" 'label object)))

(defun agent-repl-wire-decode-roster-thread-name (value)
  "Decode `RosterThreadRow''s `name' field VALUE as its text."
  (agent-repl-wire-decode-roster-text "RosterThreadName" value))

(defun agent-repl-wire-decode-roster-thread-summary (value)
  "Decode `RosterThreadRow''s `summary' field VALUE as its text."
  (agent-repl-wire-decode-roster-text "RosterThreadSummary" value))

(defun agent-repl-wire-decode-roster-thread-current (value)
  "Decode VALUE as the empty `RosterThreadCurrent' and return t."
  (agent-repl-wire--decode-empty "RosterThreadCurrent" value)
  t)

(defun agent-repl-wire-decode-roster-thread-open (value)
  "Decode VALUE as the empty `RosterThreadOpen'."
  (agent-repl-wire--decode-empty "RosterThreadOpen" value))

(defun agent-repl-wire-decode-roster-thread-archived (value)
  "Decode VALUE as the empty `RosterThreadArchived'."
  (agent-repl-wire--decode-empty "RosterThreadArchived" value))

(defun agent-repl-wire-decode-roster-thread-standing (value)
  "Decode VALUE as `RosterThreadStanding', `(:arm :open|:archived :value nil)'.
THE ARM IS THE STANDING, so an unset one is a contract breach."
  (let ((object (agent-repl-wire--object "RosterThreadStanding" value)))
    (agent-repl-wire--check-keys "RosterThreadStanding" object '(open archived))
    (agent-repl-wire--decoded
     "RosterThreadStanding"
     (agent-repl-wire--decode-oneof
      "RosterThreadStanding" 'standing object
      '((open :open agent-repl-wire-decode-roster-thread-open)
        (archived :archived agent-repl-wire-decode-roster-thread-archived))))))

;;;; ---- A thread's outline ----
;;
;; The webapp's rail draws it; Emacs reads it whole, so a roster carrying it
;; is a roster this codec reads.

(defun agent-repl-wire-decode-zettel-node-id (value)
  "Decode VALUE as `zettel.v1.NodeId', the node's id string."
  (let ((object (agent-repl-wire--object "NodeId" value)))
    (agent-repl-wire--check-keys "NodeId" object '(id))
    (agent-repl-wire--decode-string "NodeId" 'id object)))

(defun agent-repl-wire-decode-roster-thread-outline-label (value)
  "Decode VALUE as `RosterThreadOutlineLabel', `(:text S :question Q)'.
TEXT is what a row draws (the question's abbreviation, or the question
while it has none); QUESTION is the question whole."
  (let ((object (agent-repl-wire--object "RosterThreadOutlineLabel" value)))
    (agent-repl-wire--check-keys "RosterThreadOutlineLabel" object '(text question))
    (list :text (agent-repl-wire--decode-string "RosterThreadOutlineLabel" 'text object)
          :question (agent-repl-wire--decode-string "RosterThreadOutlineLabel" 'question object))))

(defun agent-repl-wire-decode-roster-thread-outline-crumb (value)
  "Decode VALUE as `RosterThreadOutlineCrumb', `(:node ID :label L)'.
LABEL is a decoded `RosterThreadOutlineLabel'."
  (let ((object (agent-repl-wire--object "RosterThreadOutlineCrumb" value)))
    (agent-repl-wire--check-keys "RosterThreadOutlineCrumb" object '(node label))
    (list :node (agent-repl-wire--decode-message
                 "RosterThreadOutlineCrumb" 'node object #'agent-repl-wire-decode-zettel-node-id)
          :label (agent-repl-wire--decode-message
                  "RosterThreadOutlineCrumb" 'label object
                  #'agent-repl-wire-decode-roster-thread-outline-label))))

(defun agent-repl-wire-decode-roster-thread-outline-breadcrumb-whole (value)
  "Decode VALUE as `RosterThreadOutlineBreadcrumbWhole', its crumbs."
  (let ((object (agent-repl-wire--object "RosterThreadOutlineBreadcrumbWhole" value)))
    (agent-repl-wire--check-keys "RosterThreadOutlineBreadcrumbWhole" object '(crumbs))
    (agent-repl-wire--decode-repeated "RosterThreadOutlineBreadcrumbWhole" 'crumbs object
                                      #'agent-repl-wire-decode-roster-thread-outline-crumb)))

(defun agent-repl-wire-decode-roster-thread-outline-breadcrumb-elided (value)
  "Decode VALUE as `RosterThreadOutlineBreadcrumbElided'.
The result is `(:first C :omitted N :last C)'."
  (let ((object (agent-repl-wire--object "RosterThreadOutlineBreadcrumbElided" value)))
    (agent-repl-wire--check-keys "RosterThreadOutlineBreadcrumbElided" object '(first omitted last))
    (list :first (agent-repl-wire--decode-message
                  "RosterThreadOutlineBreadcrumbElided" 'first object
                  #'agent-repl-wire-decode-roster-thread-outline-crumb)
          :omitted (agent-repl-wire--decode-uint32 "RosterThreadOutlineBreadcrumbElided" 'omitted object)
          :last (agent-repl-wire--decode-message
                 "RosterThreadOutlineBreadcrumbElided" 'last object
                 #'agent-repl-wire-decode-roster-thread-outline-crumb))))

(defconst agent-repl-wire-roster-thread-outline-breadcrumb-arms
  '((whole :whole agent-repl-wire-decode-roster-thread-outline-breadcrumb-whole)
    (elided :elided agent-repl-wire-decode-roster-thread-outline-breadcrumb-elided))
  "`RosterThreadOutlineBreadcrumb.extent''s arms: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun agent-repl-wire-decode-roster-thread-outline-breadcrumb (value)
  "Decode VALUE as `RosterThreadOutlineBreadcrumb', its extent oneof."
  (agent-repl-wire--decode-oneof-message "RosterThreadOutlineBreadcrumb" 'extent value
                                         agent-repl-wire-roster-thread-outline-breadcrumb-arms))

(defun agent-repl-wire-decode-roster-thread-outline-folded (value)
  "Decode VALUE as `RosterThreadOutlineFolded', the folded runs' count."
  (let ((object (agent-repl-wire--object "RosterThreadOutlineFolded" value)))
    (agent-repl-wire--check-keys "RosterThreadOutlineFolded" object '(runs))
    (agent-repl-wire--decode-uint32 "RosterThreadOutlineFolded" 'runs object)))

(defconst agent-repl-wire-roster-thread-outline-place-arms
  '((off :off (lambda (v) (agent-repl-wire--decode-empty "RosterThreadOutlineOff" v)))
    (onPath :on-path (lambda (v) (agent-repl-wire--decode-empty "RosterThreadOutlineOnPath" v)))
    (shown :shown (lambda (v) (agent-repl-wire--decode-empty "RosterThreadOutlineShown" v))))
  "`RosterThreadOutlinePlace.place''s arms: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun agent-repl-wire-decode-roster-thread-outline-place (value)
  "Decode VALUE as `RosterThreadOutlinePlace', its place arm's keyword."
  (plist-get (agent-repl-wire--decode-oneof-message "RosterThreadOutlinePlace" 'place value
                                                    agent-repl-wire-roster-thread-outline-place-arms)
             :arm))

(defun agent-repl-wire-decode-roster-thread-outline-row (value)
  "Decode VALUE as `RosterThreadOutlineRow',
`(:node ID :label L :depth N :turns N :folded N :place P)', LABEL a
decoded `RosterThreadOutlineLabel', FOLDED nil when nothing folds below
the row."
  (let ((object (agent-repl-wire--object "RosterThreadOutlineRow" value)))
    (agent-repl-wire--check-keys "RosterThreadOutlineRow" object '(node label depth turns folded place))
    (list :node (agent-repl-wire--decode-message
                 "RosterThreadOutlineRow" 'node object #'agent-repl-wire-decode-zettel-node-id)
          :label (agent-repl-wire--decode-message
                  "RosterThreadOutlineRow" 'label object #'agent-repl-wire-decode-roster-thread-outline-label)
          :depth (agent-repl-wire--decode-uint32 "RosterThreadOutlineRow" 'depth object)
          :turns (agent-repl-wire--decode-uint32 "RosterThreadOutlineRow" 'turns object)
          :folded (agent-repl-wire--decode-optional-message
                   "RosterThreadOutlineRow" 'folded object #'agent-repl-wire-decode-roster-thread-outline-folded)
          :place (agent-repl-wire--decode-message
                  "RosterThreadOutlineRow" 'place object #'agent-repl-wire-decode-roster-thread-outline-place))))

(defun agent-repl-wire-decode-roster-thread-outline (value)
  "Decode VALUE as `RosterThreadOutline', `(:breadcrumb B :rows ROWS)'."
  (let ((object (agent-repl-wire--object "RosterThreadOutline" value)))
    (agent-repl-wire--check-keys "RosterThreadOutline" object '(breadcrumb rows))
    (list :breadcrumb (agent-repl-wire--decode-optional-message
                       "RosterThreadOutline" 'breadcrumb object
                       #'agent-repl-wire-decode-roster-thread-outline-breadcrumb)
          :rows (agent-repl-wire--decode-repeated "RosterThreadOutline" 'rows object
                                                  #'agent-repl-wire-decode-roster-thread-outline-row))))

(defun agent-repl-wire-decode-roster-thread-row (value)
  "Decode VALUE as `RosterThreadRow',
`(:thread REF :name :summary :current :standing S :outline O :visibility V
:last-interacted LI)'.
SUMMARY is nil when none is set; CURRENT is t on the selected thread;
VISIBILITY is `agent-repl-wire-decode-roster-row-visibility''s, `:selected'
only on the thread that is the selection;
STANDING is `agent-repl-wire-decode-roster-thread-standing''s; OUTLINE is
nil on every row but the current thread's.  LAST-INTERACTED is
`(:at-ms MS)', the thread\='s interaction recency, or nil when the user
never interacted with it."
  (let ((object (agent-repl-wire--object "RosterThreadRow" value)))
    (agent-repl-wire--check-keys "RosterThreadRow" object '(thread name summary current standing outline visibility lastInteracted))
    (agent-repl-wire--decoded
     "RosterThreadRow"
     (list :thread (agent-repl-wire--decode-message
                    "RosterThreadRow" 'thread object #'agent-repl-wire-decode-workspace-ref)
           :name (agent-repl-wire--decode-message
                  "RosterThreadRow" 'name object #'agent-repl-wire-decode-roster-thread-name)
           :summary (agent-repl-wire--decode-optional-message
                     "RosterThreadRow" 'summary object
                     #'agent-repl-wire-decode-roster-thread-summary)
           :current (agent-repl-wire--decode-optional-message
                     "RosterThreadRow" 'current object
                     #'agent-repl-wire-decode-roster-thread-current)
           :standing (agent-repl-wire--decode-message
                      "RosterThreadRow" 'standing object
                      #'agent-repl-wire-decode-roster-thread-standing)
           :outline (agent-repl-wire--decode-optional-message
                     "RosterThreadRow" 'outline object
                     #'agent-repl-wire-decode-roster-thread-outline)
           :visibility (agent-repl-wire--decode-message
                        "RosterThreadRow" 'visibility object
                        #'agent-repl-wire-decode-roster-row-visibility)
           :last-interacted (agent-repl-wire--decode-optional-message
                             "RosterThreadRow" 'lastInteracted object
                             #'agent-repl-wire-decode-roster-thread-last-interacted)))))

(defun agent-repl-wire-decode-roster-thread-last-interacted (value)
  "Decode VALUE as `RosterThreadLastInteracted', a plist `(:at-ms)'.
A thread row\='s own copy of the interaction recency
\(`agent-repl-wire-decode-roster-row-last-interacted')."
  (agent-repl-wire-roster--decode-instant "RosterThreadLastInteracted" value))

(defun agent-repl-wire-decode-roster-thread-section (value)
  "Decode VALUE as `RosterThreadSection', `(:new-thread LABEL :rows ROWS)'.
ROWS are every open thread and then every archived one, each the one last
interacted with first."
  (let ((object (agent-repl-wire--object "RosterThreadSection" value)))
    (agent-repl-wire--check-keys "RosterThreadSection" object '(newThread rows))
    (agent-repl-wire--decoded
     "RosterThreadSection"
     (list :new-thread (agent-repl-wire--decode-message
                        "RosterThreadSection" 'newThread object
                        #'agent-repl-wire-decode-roster-thread-new-button)
           :rows (agent-repl-wire--decode-repeated
                  "RosterThreadSection" 'rows object
                  #'agent-repl-wire-decode-roster-thread-row)))))

(defun agent-repl-wire-decode-workspace-roster-current (value)
  "Decode `WorkspaceRoster''s optional `current' field VALUE."
  (agent-repl-wire-decode-roster-current-workspace value))

(defun agent-repl-wire-decode-workspace-roster-version (value)
  "Decode `WorkspaceRoster''s optional `version' field VALUE."
  (agent-repl-wire-decode-roster-version value))

(defun agent-repl-wire-decode-roster-cold-gate (value)
  "Decode VALUE as `RosterColdGate'.
Returns `(:workspace REF :row ID)'.  THE CARD IS THE WEBHOST\='S TO DRAW
\(webapp/src/host/gate.ts): Emacs hides the input from the host view\='s
gate, never from this one, so the card is checked to be a message and not
read further."
  (let ((object (agent-repl-wire--object "RosterColdGate" value)))
    (agent-repl-wire--check-keys "RosterColdGate" object '(workspace row gate))
    (agent-repl-wire--decode-message "RosterColdGate" 'gate object
                                     (lambda (gate) (agent-repl-wire--object "RosterColdGate.gate" gate)))
    (agent-repl-wire--decoded
     "RosterColdGate"
     (list :workspace (agent-repl-wire--decode-message
                       "RosterColdGate" 'workspace object
                       #'agent-repl-wire-decode-workspace-ref)
           :row (agent-repl-wire--decode-message
                 "RosterColdGate" 'row object
                 #'agent-repl-wire-decode-feed-id)))))

(defun agent-repl-wire-decode-workspace-roster (value)
  "Decode VALUE as `WorkspaceRoster', the WORKSPACES stream's snapshot.
Returns `(:repository V :open O :backlog H :current C-or-nil
:version V-or-nil :app-switcher A :section-menu S :threads T
:cold-gates G)'.  THERE IS
NO TAB BAR MESSAGE: the Open section's rows are the tab bar, each stating
its own tab.  The retired `recently_merged', `merge_queue', `closed' and
`revision' are streams (or the push's revision) of their own
\(`agent-repl-wire-decode-roster-push'), so each is an unknown field here."
  (let ((object (agent-repl-wire--object "WorkspaceRoster" value)))
    (agent-repl-wire--check-keys
     "WorkspaceRoster" object
     '(repository open backlog current version appSwitcher sectionMenu threads coldGates))
    (agent-repl-wire--decoded
     "WorkspaceRoster"
     (list :repository (agent-repl-wire--decode-message
                        "WorkspaceRoster" 'repository object
                        #'agent-repl-wire-decode-workspace-roster-repository)
           :open (agent-repl-wire--decode-message
                  "WorkspaceRoster" 'open object
                  #'agent-repl-wire-decode-workspace-roster-open)
           :backlog (agent-repl-wire--decode-message
                    "WorkspaceRoster" 'backlog object
                    #'agent-repl-wire-decode-workspace-roster-backlog)
           :current (agent-repl-wire--decode-optional-message
                     "WorkspaceRoster" 'current object
                     #'agent-repl-wire-decode-workspace-roster-current)
           :version (agent-repl-wire--decode-optional-message
                     "WorkspaceRoster" 'version object
                     #'agent-repl-wire-decode-workspace-roster-version)
           :app-switcher (agent-repl-wire--decode-message
                          "WorkspaceRoster" 'appSwitcher object
                          #'agent-repl-wire-decode-roster-app-switcher)
           :section-menu (agent-repl-wire--decode-message
                          "WorkspaceRoster" 'sectionMenu object
                          #'agent-repl-wire-decode-roster-section-menu)
           :threads (agent-repl-wire--decode-message
                     "WorkspaceRoster" 'threads object
                     #'agent-repl-wire-decode-roster-thread-section)
           :cold-gates (agent-repl-wire--decode-repeated
                        "WorkspaceRoster" 'coldGates object
                        #'agent-repl-wire-decode-roster-cold-gate)))))

;;;; ---- The push: the roster's streams and rows ----

(defun agent-repl-wire-decode-roster-push-whole (value)
  "Decode VALUE as the empty message `RosterPushWhole'."
  (agent-repl-wire--decode-empty "RosterPushWhole" value))

(defun agent-repl-wire-decode-roster-push-change (value)
  "Decode VALUE as `RosterPushChange', `(:base-revision N)'.
N is the revision of the push the subscription was sent immediately before."
  (let ((object (agent-repl-wire--object "RosterPushChange" value)))
    (agent-repl-wire--check-keys "RosterPushChange" object '(baseRevision))
    (agent-repl-wire--decoded
     "RosterPushChange"
     (list :base-revision (agent-repl-wire--decode-uint64
                           "RosterPushChange" 'baseRevision object)))))

(defun agent-repl-wire-decode-roster-push (value)
  "Decode VALUE as `RosterPush', the roster\='s streams and rows.
Returns `(:revision N :workspaces W :merge-queue Q :recently-merged M
:closed C :basis B :rows ROWS)'.  B is `(:arm :whole :value nil)' for the
subscription\='s whole roster or `(:arm :change :value (:base-revision N))'
for a change to the push before it; an unset basis is a breach.  W is the
workspaces TREE, every open and backlogged row of it carrying its identity
alone, and NIL WHEN ABSENT; ROWS are the whole rows whose content the push
carries, joined to the tree by identity.  Every stream is NIL WHEN ABSENT,
meaning UNCHANGED since the last push the subscription was sent, never
empty: whether a push applies is the consumer\='s to judge
\(`agent-repl-roster-apply-push'), because only it holds the revision and
the rows."
  (let ((object (agent-repl-wire--object "RosterPush" value)))
    (agent-repl-wire--check-keys
     "RosterPush" object
     '(revision workspaces mergeQueue recentlyMerged closed whole change rows))
    (agent-repl-wire--decoded
     "RosterPush"
     (list :revision (agent-repl-wire--decode-uint64 "RosterPush" 'revision object)
           :workspaces (agent-repl-wire--decode-optional-message
                        "RosterPush" 'workspaces object
                        #'agent-repl-wire-decode-workspace-roster)
           :merge-queue (agent-repl-wire--decode-optional-message
                         "RosterPush" 'mergeQueue object
                         #'agent-repl-wire-decode-roster-merge-queue-section)
           :recently-merged (agent-repl-wire--decode-optional-message
                             "RosterPush" 'recentlyMerged object
                             #'agent-repl-wire-decode-roster-merged-section)
           :closed (agent-repl-wire--decode-optional-message
                    "RosterPush" 'closed object
                    #'agent-repl-wire-decode-roster-closed-rows)
           :basis (agent-repl-wire--decode-oneof
                   "RosterPush" 'basis object
                   '((whole :whole agent-repl-wire-decode-roster-push-whole)
                     (change :change agent-repl-wire-decode-roster-push-change)))
           :rows (agent-repl-wire--decode-repeated
                  "RosterPush" 'rows object
                  #'agent-repl-wire-decode-roster-row)))))

;;;; ---- The rpc ----

(defun agent-repl-wire-encode-watch-workspace-roster-request (value)
  "Encode the WatchWorkspaceRosterRequest from VALUE — empty: the roster is global."
  (agent-repl-wire--encoded
   "WatchWorkspaceRosterRequest"
   (agent-repl-wire--encode-empty "WatchWorkspaceRosterRequest" value)))

(defun agent-repl-wire-decode-watch-workspace-roster-response-streams (value)
  "Decode `WatchWorkspaceRosterResponse''s `streams' push arm VALUE."
  (agent-repl-wire-decode-roster-push value))

(defun agent-repl-wire-decode-watch-workspace-roster-response-ending (value)
  "Decode `WatchWorkspaceRosterResponse''s `ending' push arm VALUE."
  (agent-repl-wire-decode-daemon-stream-ending value))

(defun agent-repl-wire-decode-watch-workspace-roster-response (value)
  "Decode VALUE as `WatchWorkspaceRosterResponse', `(:arm ARM :value V)'.
THE ARM IS WHAT THE FRAME CARRIES: `:streams' is a push of the roster's
streams (`agent-repl-wire-decode-roster-push'), and `:ending' (value nil)
is the planned end of the stream, its last frame before a clean end.  The
retired `roster' arm is an unknown field.  An unset oneof is a breach,
never an empty sidebar."
  (let ((object (agent-repl-wire--object "WatchWorkspaceRosterResponse" value)))
    (agent-repl-wire--check-keys "WatchWorkspaceRosterResponse" object '(streams ending))
    (agent-repl-wire--decoded
     "WatchWorkspaceRosterResponse"
     (agent-repl-wire--decode-oneof
      "WatchWorkspaceRosterResponse" 'push object
      '((streams :streams agent-repl-wire-decode-watch-workspace-roster-response-streams)
        (ending :ending agent-repl-wire-decode-watch-workspace-roster-response-ending))))))

;;;; ---- ListMergedWorkspaces: the merged rows, ten to a page ----
;;
;; A MERGED WORKSPACE IS IN NO STREAM, so whoever reads one (the switcher,
;; the name lookups, the log retention) pages it here
;; (endpoint_list_merged_workspaces.proto).  The request is encoded whole or
;; refused before anything is sent.

(defun agent-repl-wire-encode-list-merged-workspaces-order (value)
  "Encode VALUE, `(:arm ARM)', as `ListMergedWorkspacesOrder'.
ARM is `:most-recently-merged' or `:most-recently-created', each an empty
message: the arm is the order.  An unset
or unknown order is refused: the daemon answers one as malformed."
  (agent-repl-wire--encoded
   "ListMergedWorkspacesOrder"
   (agent-repl-wire--encode-oneof
    "ListMergedWorkspacesOrder" 'order value
    (list (list :most-recently-merged 'mostRecentlyMerged
                (lambda (v) (agent-repl-wire--encode-empty "ListMergedWorkspacesOrderMerged" v)))
          (list :most-recently-created 'mostRecentlyCreated
                (lambda (v) (agent-repl-wire--encode-empty "ListMergedWorkspacesOrderCreated" v)))))))

(defun agent-repl-wire-encode-list-merged-workspaces-request (value)
  "Encode VALUE as `ListMergedWorkspacesRequest'.
VALUE is `(:repository REF-or-nil :order ORDER :page N)': a nil REF asks
for every repository's merged workspaces in one order, ORDER is
`agent-repl-wire-encode-list-merged-workspaces-order''s, and N is the
0-based page, a non-negative integer.  Page 0 is the proto3 default and
rides the wire omitted, as protojson spells it."
  (let ((page (plist-get value :page))
        (repository (plist-get value :repository)))
    (unless (natnump page)
      (agent-repl-wire--fail "ListMergedWorkspacesRequest" 'page
                             "expected a non-negative integer"))
    (agent-repl-wire--encoded
     "ListMergedWorkspacesRequest"
     (append
      (when repository
        (list (cons 'repository (agent-repl-wire-encode-repository-ref repository))))
      (list (cons 'order (agent-repl-wire-encode-list-merged-workspaces-order
                          (plist-get value :order))))
      (unless (zerop page)
        (list (cons 'page page)))))))

(defun agent-repl-wire-decode-list-merged-workspaces-last (value)
  "Decode VALUE as `ListMergedWorkspacesSuccessLast', `(:rows ROWS)'.
The last page: ROWS, a `RosterMergedRows', may be empty."
  (let ((object (agent-repl-wire--object "ListMergedWorkspacesSuccessLast" value)))
    (agent-repl-wire--check-keys "ListMergedWorkspacesSuccessLast" object '(rows))
    (agent-repl-wire--decoded
     "ListMergedWorkspacesSuccessLast"
     (list :rows (agent-repl-wire--decode-message
                  "ListMergedWorkspacesSuccessLast" 'rows object
                  #'agent-repl-wire-decode-roster-merged-rows)))))

(defun agent-repl-wire-decode-list-merged-workspaces-more (value)
  "Decode VALUE as `ListMergedWorkspacesSuccessMore', `(:rows ROWS :omitted N)'.
A full page with N merged workspaces after it."
  (let ((object (agent-repl-wire--object "ListMergedWorkspacesSuccessMore" value)))
    (agent-repl-wire--check-keys "ListMergedWorkspacesSuccessMore" object '(rows omitted))
    (agent-repl-wire--decoded
     "ListMergedWorkspacesSuccessMore"
     (list :rows (agent-repl-wire--decode-message
                  "ListMergedWorkspacesSuccessMore" 'rows object
                  #'agent-repl-wire-decode-roster-merged-rows)
           :omitted (agent-repl-wire--decode-uint32
                     "ListMergedWorkspacesSuccessMore" 'omitted object)))))

(defun agent-repl-wire-decode-list-merged-workspaces-success (value)
  "Decode VALUE as `ListMergedWorkspacesSuccess'.
A plist `(:revision R :extent (:arm :last-or-:more :value V))'.  R is the
`RosterMergedRevision' of the set the page was resolved from; the ARM IS
THE COMPLETENESS, so no caller compares a count against the page size."
  (let ((object (agent-repl-wire--object "ListMergedWorkspacesSuccess" value)))
    (agent-repl-wire--check-keys "ListMergedWorkspacesSuccess" object '(revision last more))
    (agent-repl-wire--decoded
     "ListMergedWorkspacesSuccess"
     (list :revision (agent-repl-wire--decode-message
                      "ListMergedWorkspacesSuccess" 'revision object
                      #'agent-repl-wire-decode-roster-merged-revision)
           :extent (agent-repl-wire--decode-oneof
                    "ListMergedWorkspacesSuccess" 'extent object
                    '((last :last agent-repl-wire-decode-list-merged-workspaces-last)
                      (more :more agent-repl-wire-decode-list-merged-workspaces-more)))))))

(defun agent-repl-wire-decode-list-merged-workspaces-unknown-repository (value)
  "Decode VALUE as `ListMergedWorkspacesUnknownRepository', `(:repository REF)'."
  (let ((object (agent-repl-wire--object "ListMergedWorkspacesUnknownRepository" value)))
    (agent-repl-wire--check-keys "ListMergedWorkspacesUnknownRepository" object '(repository))
    (agent-repl-wire--decoded
     "ListMergedWorkspacesUnknownRepository"
     (list :repository (agent-repl-wire--decode-message
                        "ListMergedWorkspacesUnknownRepository" 'repository object
                        #'agent-repl-wire-decode-repository-ref)))))

(defun agent-repl-wire-decode-list-merged-workspaces-not-ready (value)
  "Decode VALUE as the empty `ListMergedWorkspacesNotReady': the arm is the fact."
  (agent-repl-wire--decode-empty "ListMergedWorkspacesNotReady" value))

(defun agent-repl-wire-decode-list-merged-workspaces-error (value)
  "Decode VALUE as `ListMergedWorkspacesError', `(:cause (:arm ARM :value V))'.
ARM is `:unknown-repository' or `:not-ready'."
  (let ((object (agent-repl-wire--object "ListMergedWorkspacesError" value)))
    (agent-repl-wire--check-keys "ListMergedWorkspacesError" object
                                 '(unknownRepository notReady))
    (agent-repl-wire--decoded
     "ListMergedWorkspacesError"
     (list :cause (agent-repl-wire--decode-oneof
                   "ListMergedWorkspacesError" 'cause object
                   '((unknownRepository :unknown-repository
                                        agent-repl-wire-decode-list-merged-workspaces-unknown-repository)
                     (notReady :not-ready agent-repl-wire-decode-list-merged-workspaces-not-ready)))))))

(defun agent-repl-wire-decode-list-merged-workspaces-response (value)
  "Decode VALUE as `ListMergedWorkspacesResponse', `(:arm ARM :value V)'.
ARM is `:success' or `:error'; an unset result is a breach."
  (let ((object (agent-repl-wire--object "ListMergedWorkspacesResponse" value)))
    (agent-repl-wire--check-keys "ListMergedWorkspacesResponse" object '(success error))
    (agent-repl-wire--decoded
     "ListMergedWorkspacesResponse"
     (agent-repl-wire--decode-oneof
      "ListMergedWorkspacesResponse" 'result object
      '((success :success agent-repl-wire-decode-list-merged-workspaces-success)
        (error :error agent-repl-wire-decode-list-merged-workspaces-error))))))

(provide 'wire-roster)

;;; wire-roster.el ends here
