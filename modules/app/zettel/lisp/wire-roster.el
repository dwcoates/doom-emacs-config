;;; wire-roster.el --- protojson codec for the workspace roster -*- lexical-binding: t; -*-

;;; Commentary:

;; THE SIDEBAR'S STREAM, DECODED.  WatchWorkspaceRoster is THE ONE GLOBAL
;; STREAM: it carries no workspace, every client watches the same roster, and
;; the daemon's stream order is the only order.  Its response wraps one
;; `frontend.v1.RosterPush': the roster's three streams (the workspaces,
;; the Recently Merged summary and the finished rows), each absent when
;; unchanged, with the workspaces stream's rows carried apart from
;; its tree and only when they changed, under a whole or change basis.  A
;; merged workspace is in no stream: its row is paged by
;; `zettel.v1.ListMergedWorkspaces', whose codec is also here.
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
(declare-function zettel-workspace-wire--check-keys "wire-common")
(declare-function zettel-workspace-wire--decode-bool "wire-common")
(declare-function zettel-workspace-wire--decode-double "wire-common")
(declare-function zettel-workspace-wire--decode-empty "wire-common")
(declare-function zettel-workspace-wire--decode-int64 "wire-common")
(declare-function zettel-workspace-wire--decode-uint32 "wire-common")
(declare-function zettel-workspace-wire--decode-optional-uint32 "wire-common")
(declare-function zettel-workspace-wire--decode-uint64 "wire-common")
(declare-function zettel-workspace-wire--decode-message "wire-common")
(declare-function zettel-workspace-wire--decode-oneof "wire-common")
(declare-function zettel-workspace-wire--decode-oneof-message "wire-common")
(declare-function zettel-workspace-wire--decode-optional-message "wire-common")
(declare-function zettel-workspace-wire--decode-optional-string "wire-common")
(declare-function zettel-workspace-wire--decode-optional-int64 "wire-common")
(declare-function zettel-workspace-wire--decode-repeated "wire-common")
(declare-function zettel-workspace-wire--decode-string "wire-common")
(declare-function zettel-workspace-wire--decode-required-string "wire-common")
(declare-function zettel-workspace-wire--decoded "wire-common")
(declare-function zettel-workspace-wire-decode-daemon-stream-ending "wire-common")
(declare-function zettel-workspace-wire-decode-feed-id "wire-common")
(declare-function zettel-workspace-wire--encode-empty "wire-common")
(declare-function zettel-workspace-wire--encoded "wire-common")
(declare-function zettel-workspace-wire--fail "wire-common")
(declare-function zettel-workspace-wire--object "wire-common")
(declare-function zettel-workspace-wire--present-p "wire-common")
(declare-function zettel-workspace-wire--raw "wire-common")
(declare-function zettel-workspace-wire-decode-repository-ref "wire-common")
(declare-function zettel-workspace-wire-encode-repository-ref "wire-common")
(declare-function zettel-workspace-wire--encode-oneof "wire-common")
(declare-function zettel-workspace-wire-decode-workspace-ref "wire-common")

;; wire-common.el is loaded immediately before this file by config.el's
;; module list; that ordering is the dependency, as it is everywhere else in
;; this module (no file here `require's a sibling).

;;;; ---- Leaves ----

(defun zettel-workspace-wire-decode-roster-label (value)
  "Decode VALUE as `RosterLabel', a plist `(:text)'.
DISPLAY ONLY — the repo key or task id beside the header is the identity."
  (let ((object (zettel-workspace-wire--object "RosterLabel" value)))
    (zettel-workspace-wire--check-keys "RosterLabel" object '(text))
    (zettel-workspace-wire--decoded
     "RosterLabel"
     (list :text (zettel-workspace-wire--decode-string "RosterLabel" 'text object)))))

(defun zettel-workspace-wire-decode-roster-section-count (value)
  "Decode VALUE as `RosterSectionCount', a plist `(:workspaces)'.
How many workspaces the section holds; the webview draws it while folded."
  (let ((object (zettel-workspace-wire--object "RosterSectionCount" value)))
    (zettel-workspace-wire--check-keys "RosterSectionCount" object '(workspaces))
    (zettel-workspace-wire--decoded
     "RosterSectionCount"
     (list :workspaces (zettel-workspace-wire--decode-uint32
                        "RosterSectionCount" 'workspaces object)))))

(defun zettel-workspace-wire-decode-roster-open-count (value)
  "Decode VALUE as `RosterOpenCount', a plist `(:workspaces :unfolded)'.
How many rows a part of the open-workspaces section lists, and how many
of them no fold hides; the webview draws it.  Decoded because the codec
refuses unknown fields."
  (let ((object (zettel-workspace-wire--object "RosterOpenCount" value)))
    (zettel-workspace-wire--check-keys "RosterOpenCount" object '(workspaces unfolded))
    (zettel-workspace-wire--decoded
     "RosterOpenCount"
     (list :workspaces (zettel-workspace-wire--decode-uint32
                        "RosterOpenCount" 'workspaces object)
           :unfolded (zettel-workspace-wire--decode-uint32
                      "RosterOpenCount" 'unfolded object)))))

(defun zettel-workspace-wire-decode-roster-fold-hides (value)
  "Decode VALUE as `RosterFoldHides', a plist `(:workspaces N)'.
The fold indicator of a collapsed space (a repository's, a
subsection's, or an open row's children): how many workspaces its fold
hides, at every depth, never 0.  The webview draws it.  Decoded because
the codec refuses unknown fields."
  (let ((object (zettel-workspace-wire--object "RosterFoldHides" value)))
    (zettel-workspace-wire--check-keys "RosterFoldHides" object '(workspaces))
    (let ((workspaces (zettel-workspace-wire--decode-uint32 "RosterFoldHides" 'workspaces object)))
      (when (zerop workspaces)
        (zettel-workspace-wire--fail "RosterFoldHides" 'workspaces "a fold indicator hides at least one workspace"))
      (zettel-workspace-wire--decoded "RosterFoldHides" (list :workspaces workspaces)))))

(defun zettel-workspace-wire-roster--decode-repository-name (message value)
  "Decode VALUE as MESSAGE, a repository message whose only field is `name'.
Answers the plist `(:name NAME)'.  Every roster message that names a
repository as its section is headed and carries nothing else (a row's
repository) shares this one shape.  A repository block's divider also
names the main workspace its name selects, so it decodes its own two
fields (`zettel-workspace-wire-decode-roster-open-row-repository-divider')."
  (let ((object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys message object '(name))
    (zettel-workspace-wire--decoded
     message
     (list :name (zettel-workspace-wire--decode-string message 'name object)))))

(defun zettel-workspace-wire-decode-roster-row-repository (value)
  "Decode VALUE as `RosterRowRepository', a plist `(:name NAME)'.
The repository the row's workspace belongs to, as its section is headed."
  (zettel-workspace-wire-roster--decode-repository-name "RosterRowRepository" value))

(defun zettel-workspace-wire-decode-roster-row-name (value)
  "Decode VALUE as `RosterRowName', a plist `(:text :prefix)'.
Never an identity or a join key: names collide across repos.  `:text' is
the registry's slug alone; `:prefix' is the marks drawn before it
\=(`zettel-workspace-wire-decode-workspace-name-prefix'), nil when it wears none."
  (let ((object (zettel-workspace-wire--object "RosterRowName" value)))
    (zettel-workspace-wire--check-keys "RosterRowName" object '(text prefix))
    (zettel-workspace-wire--decoded
     "RosterRowName"
     (list :text (zettel-workspace-wire--decode-string "RosterRowName" 'text object)
           :prefix (zettel-workspace-wire--decode-optional-message
                    "RosterRowName" 'prefix object
                    #'zettel-workspace-wire-decode-workspace-name-prefix)))))

(defconst zettel-workspace-wire--workspace-name-priority-arms
  (mapcar (lambda (level)
            (list (intern level) level
                  (lambda (value)
                    (zettel-workspace-wire--decode-empty
                     (concat "WorkspaceNamePriority" (upcase level)) value))))
          '("p05" "p1" "p2" "p3"))
  "The arms of `WorkspaceNamePriority.level', each decoded as its level string.
The level string is the arm's own name, which is also the picture's file
name (`images/<level>.png') and a member of `zettel-workspace-priority-levels'.")

(defun zettel-workspace-wire-decode-workspace-name-priority (value)
  "Decode VALUE as `WorkspaceNamePriority', its level string.
The level is the set arm's name
\(`zettel-workspace-wire--workspace-name-priority-arms')."
  (let ((object (zettel-workspace-wire--object "WorkspaceNamePriority" value)))
    (zettel-workspace-wire--check-keys "WorkspaceNamePriority" object '(p05 p1 p2 p3))
    (plist-get (zettel-workspace-wire--decode-oneof
                "WorkspaceNamePriority" "level" object
                zettel-workspace-wire--workspace-name-priority-arms)
               :arm)))

(defun zettel-workspace-wire-decode-workspace-name-emoji-ack (value)
  "Decode VALUE as `WorkspaceNameEmojiAck', its glyph text.
The thumbs up the daemon puts before an emoji-ack workspace\='s name."
  (let ((object (zettel-workspace-wire--object "WorkspaceNameEmojiAck" value)))
    (zettel-workspace-wire--check-keys "WorkspaceNameEmojiAck" object '(text))
    (zettel-workspace-wire--decode-string "WorkspaceNameEmojiAck" 'text object)))

(defun zettel-workspace-wire-decode-workspace-name-prefix (value)
  "Decode VALUE as `WorkspaceNamePrefix'.
A plist `(:priority LEVEL :emoji-ack GLYPH)': the marks drawn before a
workspace's name, in drawn order (the proto's field order).  LEVEL is the
priority icon's level string (\"p05\" \"p1\" \"p2\" \"p3\"), nil when
unprioritized; GLYPH is the emoji-ack glyph\='s text, nil for a workspace
the emoji-ack system did not create.  A set prefix carrying no mark is
malformed: the daemon leaves it unset instead."
  (let ((object (zettel-workspace-wire--object "WorkspaceNamePrefix" value)))
    (zettel-workspace-wire--check-keys "WorkspaceNamePrefix" object '(priority emojiAck))
    (let ((priority (zettel-workspace-wire--decode-optional-message
                     "WorkspaceNamePrefix" 'priority object
                     #'zettel-workspace-wire-decode-workspace-name-priority))
          (emoji-ack (zettel-workspace-wire--decode-optional-message
                      "WorkspaceNamePrefix" 'emojiAck object
                      #'zettel-workspace-wire-decode-workspace-name-emoji-ack)))
      (unless (or priority emoji-ack)
        (zettel-workspace-wire--fail "WorkspaceNamePrefix" 'priority
                               "a set prefix carries at least one mark"))
      (zettel-workspace-wire--decoded "WorkspaceNamePrefix"
                                (list :priority priority :emoji-ack emoji-ack)))))

(defun zettel-workspace-wire-decode-roster-row-current (value)
  "Decode VALUE as `RosterRowCurrent', a plist `(:current)'.
Redundant with a comparison against the roster's `current' and
deliberately so: the resolver states it once."
  (let ((object (zettel-workspace-wire--object "RosterRowCurrent" value)))
    (zettel-workspace-wire--check-keys "RosterRowCurrent" object '(current))
    (zettel-workspace-wire--decoded
     "RosterRowCurrent"
     (list :current (zettel-workspace-wire--decode-bool
                     "RosterRowCurrent" 'current object)))))

(defun zettel-workspace-wire-decode-roster-row-finished (value)
  "Decode VALUE as `RosterRowFinished', a plist `(:finished)'.
Finished is ORTHOGONAL to the lifecycle, which is why it is not a status arm."
  (let ((object (zettel-workspace-wire--object "RosterRowFinished" value)))
    (zettel-workspace-wire--check-keys "RosterRowFinished" object '(finished))
    (zettel-workspace-wire--decoded
     "RosterRowFinished"
     (list :finished (zettel-workspace-wire--decode-bool
                      "RosterRowFinished" 'finished object)))))

(defun zettel-workspace-wire-decode-roster-row-attention (value)
  "Decode VALUE as `RosterRowAttention' and return t.
The message is EMPTY and PRESENCE IS THE FACT, so the decoded value must
be something other than nil — nil is how the optional field's absence is
spelled, and an empty message decodes to nil everywhere else."
  (zettel-workspace-wire--decode-empty "RosterRowAttention" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-viewed (value)
  "Decode VALUE as `RosterRowViewed' and return t.
The DISPLAY MODE marker: present is PARTIAL and absent is FULL.  The
message is EMPTY and PRESENCE IS THE FACT, exactly as for the attention
marker above, so the decoded value must be something other than nil.

EMACS DRAWS FROM IT.  The daemon is the single source of the mode: the
tab bar reads it back (`zettel-workspace-roster-viewed-for-ws') exactly as the
webapp sidebar does, so the two surfaces cannot disagree.  Emacs only
REPORTS the user\='s interaction that raises it
\(`zettel-workspace-host-report-interaction'), and the row\='s next status
change lowers it."
  (zettel-workspace-wire--decode-empty "RosterRowViewed" value)
  t)

(defconst zettel-workspace-wire-roster-row-idle-async-unread-arms
  '((done :done zettel-workspace-wire-decode-roster-row-status-done)
    (interrupted :interrupted zettel-workspace-wire-decode-roster-row-status-interrupted)
    (turnFailed :turn-failed zettel-workspace-wire-decode-roster-row-status-turn-failed))
  "`RosterRowIdleAsyncUnread.turn_end''s arm table: (WIRE-KEY ARM-KEYWORD DECODER).
Each arm is the turn end's own status arm message, so its keyword is the
status arm keyword the tab bar\='s palette is keyed by.")

(defun zettel-workspace-wire-decode-roster-row-idle-async-unread (value)
  "Decode VALUE as `RosterRowIdleAsyncUnread' and return the turn end\='s arm.
The UNREAD-TURN-END marker of an `idle_async' row: the result of that turn
end stands unread under the background.  Returns `:done', `:interrupted'
or `:turn-failed', the status arm keyword the turn end draws once the
background ends.  An unset oneof is refused: the producer always names
the turn end, and a color guessed here would be a second answer to a
question only the daemon answers."
  (let ((object (zettel-workspace-wire--object "RosterRowIdleAsyncUnread" value)))
    (zettel-workspace-wire--check-keys
     "RosterRowIdleAsyncUnread" object
     (mapcar #'car zettel-workspace-wire-roster-row-idle-async-unread-arms))
    (plist-get (zettel-workspace-wire--decode-oneof
                "RosterRowIdleAsyncUnread" 'turn_end object
                zettel-workspace-wire-roster-row-idle-async-unread-arms)
               :arm)))

(defun zettel-workspace-wire-decode-roster-row-page-loaded (value)
  "Decode VALUE as the empty message `RosterRowPageLoaded'."
  (zettel-workspace-wire--decode-empty "RosterRowPageLoaded" value))

(defun zettel-workspace-wire-decode-roster-row-page-unloaded (value)
  "Decode VALUE as the empty message `RosterRowPageUnloaded'."
  (zettel-workspace-wire--decode-empty "RosterRowPageUnloaded" value))

(defun zettel-workspace-wire-decode-roster-row-page (value)
  "Decode VALUE as `RosterRowPage' and return its arm, `:loaded' or `:unloaded'.
The daemon\='s PAGE VERDICT: whether this editor holds the workspace\='s
page.  The editor loads and unloads the page to match (`page-unload.el')
and decides nothing itself beyond the cold gate\='s hold-back."
  (let ((object (zettel-workspace-wire--object "RosterRowPage" value)))
    (zettel-workspace-wire--check-keys "RosterRowPage" object '(loaded unloaded))
    (plist-get (zettel-workspace-wire--decode-oneof
                "RosterRowPage" 'page object
                '((loaded :loaded zettel-workspace-wire-decode-roster-row-page-loaded)
                  (unloaded :unloaded zettel-workspace-wire-decode-roster-row-page-unloaded)))
               :arm)))

(defun zettel-workspace-wire-decode-roster-row-reviving (value)
  "Decode VALUE as `RosterRowReviving' and return t.
The REVIVING marker: the daemon is bringing this parked workspace's
session back up.  EMPTY, and PRESENCE IS THE FACT, as for the markers
above.

EMACS DECODES IT AND DRAWS NOTHING FROM IT.  The marker is the webapp
sidebar's shimmer and not a status arm, so the tab-bar's status (which
is the arm) is unaffected.  It is decoded because the codec refuses
unknown fields, and refusing this one would drop every roster push."
  (zettel-workspace-wire--decode-empty "RosterRowReviving" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-detached-live (value)
  "Decode VALUE as `RosterRowDetachedLive' and return t.
The DETACHED-WORK marker: detached (background) work runs in this
workspace right now, on whatever status arm the row stands.  EMPTY, and
PRESENCE IS THE FACT, as for the markers above.  Emacs draws nothing
from it: it is decoded because the codec refuses unknown fields."
  (zettel-workspace-wire--decode-empty "RosterRowDetachedLive" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-one-shot (value)
  "Decode VALUE as `RosterRowOneShot' and return t.
The ONE-SHOT mark: the workspace was created as a one-shot.  EMPTY, and
PRESENCE IS THE FACT, as for the markers above.  Which status arms draw
its glyph is the shared vocabulary's `one_shot_glyph_arms'."
  (zettel-workspace-wire--decode-empty "RosterRowOneShot" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-one-shots-member (value)
  "Decode VALUE as `RosterRowOneShotsMember' and return t.
The ONE-SHOTS MEMBER marker: the row is drawn inside its repository's
one-shots space.  EMPTY, and PRESENCE IS THE FACT, as for the markers
above.

EMACS DECODES IT AND DRAWS NOTHING FROM IT.  The marker keeps the webapp
sidebar's member row on its ordinary mark, the space's header drawing
the one-shot glyph.  It is decoded because the codec refuses unknown
fields, and refusing this one would drop every roster push."
  (zettel-workspace-wire--decode-empty "RosterRowOneShotsMember" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-merge-paused (value)
  "Decode VALUE as `RosterRowMergePaused' and return t.
The MERGE-PAUSED marker: the merge queue holding the row\='s merge is
paused.  EMPTY, and PRESENCE IS THE FACT, as for the markers above.

EMACS DECODES IT AND DRAWS NOTHING FROM IT.  The marker inks amber the
webapp sidebar\='s merge indicators, and the tab bar is outside that
ruling.  It is decoded because the codec refuses unknown fields, and
refusing this one would drop every roster push."
  (zettel-workspace-wire--decode-empty "RosterRowMergePaused" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-merge-turn (value)
  "Decode VALUE as `RosterRowMergeTurn' and return t.
The MERGE-TURN marker: the workspace\='s own merge is in flight and its
session runs a turn, which the row\='s status arm draws.  EMPTY, and
PRESENCE IS THE FACT, as for the markers above.

EMACS DECODES IT AND DRAWS NOTHING FROM IT.  The marker keeps the merge
glyph on the webapp sidebar\='s row, and the tab wears the turn\='s color
(owner request, 2026-11-15).  It is decoded because the codec refuses
unknown fields, and refusing this one would drop every roster push."
  (zettel-workspace-wire--decode-empty "RosterRowMergeTurn" value)
  t)

(defconst zettel-workspace-wire--roster-row-visibility-arms
  '((notVisible :not-visible zettel-workspace-wire-decode-roster-visibility-not-visible)
    (unselectedVisible :unselected-visible
                       zettel-workspace-wire-decode-roster-visibility-unselected-visible)
    (selected :selected zettel-workspace-wire-decode-roster-visibility-selected))
  "The arms of `RosterRowVisibility.visibility', as (WIRE ARM DECODER).")

(defun zettel-workspace-wire-decode-roster-visibility-not-visible (value)
  "Decode VALUE as the empty `RosterVisibilityNotVisible' and return t."
  (zettel-workspace-wire--decode-empty "RosterVisibilityNotVisible" value)
  t)

(defun zettel-workspace-wire-decode-roster-visibility-unselected-visible (value)
  "Decode VALUE as the empty `RosterVisibilityUnselectedVisible' and return t."
  (zettel-workspace-wire--decode-empty "RosterVisibilityUnselectedVisible" value)
  t)

(defun zettel-workspace-wire-decode-roster-visibility-selected (value)
  "Decode VALUE as the empty `RosterVisibilitySelected' and return t."
  (zettel-workspace-wire--decode-empty "RosterVisibilitySelected" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-visibility (value)
  "Decode VALUE as `RosterRowVisibility' and return its arm.
The arm is `:not-visible', `:unselected-visible' or `:selected'.  The
daemon decides it (`wsm.Workspace.Visibility') and Emacs holds a
workspace -- a perspective, a composer, a host stream and a page -- exactly
while it is not `:not-visible' (`zettel-workspace-roster-row-visible-p').  Rows
and threads carry the one message alike.  An unset arm is a contract
breach, never a default."
  (plist-get (zettel-workspace-wire--decode-oneof-message
              "RosterRowVisibility" 'visibility value
              zettel-workspace-wire--roster-row-visibility-arms)
             :arm))

(defun zettel-workspace-wire-decode-roster-row-open-owned-pull-request (value)
  "Decode VALUE as `RosterRowOpenOwnedPullRequest' and return t.
The OPEN-OWNED-PULL-REQUEST marker: the workspace owns a pull request
that is still open.  EMPTY, and PRESENCE IS THE FACT, as for the markers
above.

EMACS DECODES IT AND DRAWS NOTHING FROM IT.  The marker inks green the
duration of the webapp sidebar\='s open row (owner request, 2026-11-19).
It is decoded because the codec refuses unknown fields, and refusing this
one dropped every roster push (deploy of 2026-11-20 06:29Z)."
  (zettel-workspace-wire--decode-empty "RosterRowOpenOwnedPullRequest" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-context-heat (value)
  "Decode VALUE as `RosterRowContextHeat' and return its window fill.
The CONTEXT-HEAT marker: the workspace's context holds at least 400,000
tokens, and `windowFill' is the fraction of the window it fills.

EMACS DECODES IT AND DRAWS NOTHING FROM IT.  The webapp sidebar inks the
open row's duration by it.  It is decoded because the codec refuses
unknown fields."
  (let ((object (zettel-workspace-wire--object "RosterRowContextHeat" value)))
    (zettel-workspace-wire--check-keys "RosterRowContextHeat" object '(windowFill))
    (zettel-workspace-wire--decode-double "RosterRowContextHeat" 'windowFill object)))

(defun zettel-workspace-wire-decode-roster-row-opening (value)
  "Decode VALUE as `RosterRowOpening' and return t.
The OPENING marker: the editor is opening this workspace, whose status
is `inactive' while it stands.  EMPTY, and PRESENCE IS THE FACT, as for
the markers above.  Emacs draws nothing from it: the webapp sidebar
draws the row grey and still selects it on a click, and Emacs decodes it
because the codec refuses unknown fields."
  (zettel-workspace-wire--decode-empty "RosterRowOpening" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-click-select (value)
  "Decode VALUE as the empty `RosterRowClickSelect' and return t."
  (zettel-workspace-wire--decode-empty "RosterRowClickSelect" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-click-show (value)
  "Decode VALUE as the empty `RosterRowClickShow' and return t."
  (zettel-workspace-wire--decode-empty "RosterRowClickShow" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-click-reopen-revert (value)
  "Decode VALUE as the empty `RosterRowClickReopenRevert' and return t."
  (zettel-workspace-wire--decode-empty "RosterRowClickReopenRevert" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-click-reopen (value)
  "Decode VALUE as `RosterRowClickReopen', a plist `(:revert REVERT)'.
REVERT is t for a workspace whose merge landed, which the click may
reopen to revert that merge, and nil for one that finished without merging."
  (let ((object (zettel-workspace-wire--object "RosterRowClickReopen" value)))
    (zettel-workspace-wire--check-keys "RosterRowClickReopen" object '(revert))
    (zettel-workspace-wire--decoded
     "RosterRowClickReopen"
     (list :revert (zettel-workspace-wire--decode-optional-message
                    "RosterRowClickReopen" 'revert object
                    #'zettel-workspace-wire-decode-roster-row-click-reopen-revert)))))

(defconst zettel-workspace-wire--roster-row-click-arms
  '((select :select zettel-workspace-wire-decode-roster-row-click-select)
    (show :show zettel-workspace-wire-decode-roster-row-click-show)
    (reopen :reopen zettel-workspace-wire-decode-roster-row-click-reopen))
  "The arms of `RosterRowClick.click', as (WIRE ARM DECODER).")

(defun zettel-workspace-wire-decode-roster-row-click (value)
  "Decode VALUE as `RosterRowClick', a plist `(:arm ARM :value VALUE)'.
What a click on the row does in the webapp sidebar: ARM is `:select',
`:show' or `:reopen', and VALUE that arm's decoded message.  EMACS
DECODES IT AND DRAWS NOTHING FROM IT: it is decoded because the codec
refuses unknown fields, and refusing this one would drop every roster
push.  An unset arm is a contract breach, never a default."
  (zettel-workspace-wire--decode-oneof-message
   "RosterRowClick" 'click value zettel-workspace-wire--roster-row-click-arms))

(defun zettel-workspace-wire-decode-roster-row-availability-pending (value)
  "Decode VALUE as the empty `RosterRowAvailabilityPending'.
The daemon is still bringing the session up: the workspace is not opened."
  (zettel-workspace-wire--decode-empty "RosterRowAvailabilityPending" value))

(defun zettel-workspace-wire-decode-roster-row-availability-available (value)
  "Decode VALUE as the empty `RosterRowAvailabilityAvailable'.
The workspace's shim link has connected: the workspace is opened."
  (zettel-workspace-wire--decode-empty "RosterRowAvailabilityAvailable" value))

(defun zettel-workspace-wire-decode-roster-row-availability-unavailable (value)
  "Decode VALUE as the empty `RosterRowAvailabilityUnavailable'.
The bring-up ended without a session: the workspace is opened and draws
its start failure."
  (zettel-workspace-wire--decode-empty "RosterRowAvailabilityUnavailable" value))

(defconst zettel-workspace-wire-roster-row-availability-arms
  '((pending :pending zettel-workspace-wire-decode-roster-row-availability-pending)
    (available :available zettel-workspace-wire-decode-roster-row-availability-available)
    (unavailable :unavailable zettel-workspace-wire-decode-roster-row-availability-unavailable))
  "`RosterRowAvailability.availability''s arm table.
Each entry is (WIRE-KEY ARM-KEYWORD DECODER).")

(defun zettel-workspace-wire-decode-roster-row-availability (value)
  "Decode VALUE as `RosterRowAvailability', a plist `(:arm ARM :value nil)'.
Whether the daemon has this workspace's session to offer: the roster opens
a workspace's tab only once its row leaves `:pending'.  AN UNSET ONEOF IS
INVALID and is rejected loudly, as for the status."
  (zettel-workspace-wire--decoded
   "RosterRowAvailability"
   (zettel-workspace-wire--decode-oneof-message
    "RosterRowAvailability" 'availability value
    zettel-workspace-wire-roster-row-availability-arms)))

(defun zettel-workspace-wire-roster--decode-instant (message value)
  "Decode VALUE as MESSAGE, an instant message whose only field is `atMs'.
Answers the plist `(:at-ms)'.  Every roster instant (the durable last
selection, the durable last turn end and each when-column arm) shares
this one shape."
  (let ((object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys message object '(atMs))
    (zettel-workspace-wire--decoded
     message
     (list :at-ms (zettel-workspace-wire--decode-int64 message 'atMs object)))))

(defun zettel-workspace-wire-decode-roster-row-last-selected (value)
  "Decode VALUE as `RosterRowLastSelected', a plist `(:at-ms)'.
The DURABLE instant the user last selected the workspace, epoch
MILLISECONDS, read from the daemon's record so it survives an Emacs
restart.  Emacs orders by it and never draws it
\(`zettel-workspace-roster-selection-recency-order'); the when-column is
`RosterRowWhen'."
  (zettel-workspace-wire-roster--decode-instant "RosterRowLastSelected" value))

(defun zettel-workspace-wire-decode-roster-row-last-interacted (value)
  "Decode VALUE as `RosterRowLastInteracted', a plist `(:at-ms)'.
The DURABLE instant the user last interacted with the workspace, epoch
MILLISECONDS: the recency the daemon keeps from the user\='s interactions
alone, which a selection does not move.  Emacs orders by it and never
draws it \(`zettel-workspace-roster-selection-recency-order')."
  (zettel-workspace-wire-roster--decode-instant "RosterRowLastInteracted" value))

(defun zettel-workspace-wire-decode-roster-row-last-turn-ended (value)
  "Decode VALUE as `RosterRowLastTurnEnded', a plist `(:at-ms)'.
The DURABLE instant the workspace's most recent turn closed, epoch
MILLISECONDS, read from the daemon's turn record so it survives an Emacs
restart.  Emacs orders by it and never draws it
\(`zettel-workspace-roster-last-finished-name')."
  (zettel-workspace-wire-roster--decode-instant "RosterRowLastTurnEnded" value))

(defun zettel-workspace-wire-decode-roster-row-last-turn-boundary (value)
  "Decode VALUE as `RosterRowLastTurnBoundary', a plist `(:at-ms)'.
The instant one of the workspace's turns most recently STARTED or ENDED,
whichever is newer, epoch MILLISECONDS, as the daemon resolves it.  Emacs
orders by it and never draws it: the one-line tab bar keeps the tabs
whose turns moved most recently (`zettel-workspace--tabline-recency-keep')."
  (zettel-workspace-wire-roster--decode-instant "RosterRowLastTurnBoundary" value))

(defun zettel-workspace-wire-decode-roster-row-last-turn-started (value)
  "Decode VALUE as `RosterRowLastTurnStarted', a plist `(:at-ms)'.
The instant the workspace's most recent turn STARTED, running or closed,
epoch MILLISECONDS, as the daemon resolves it.  Emacs orders by it and
never draws it (`zettel-workspace-roster-last-started-name')."
  (zettel-workspace-wire-roster--decode-instant "RosterRowLastTurnStarted" value))

(defun zettel-workspace-wire-decode-roster-row-last-updated (value)
  "Decode VALUE as `RosterRowLastUpdated', a plist `(:at-ms)'.
The instant the workspace was LAST UPDATED, epoch MILLISECONDS: the
latest of its lifecycle instants and of its last status change, resolved
by the daemon.  Every row carries it.  Emacs orders by it and never
draws it \(`zettel-workspace--switch-curated')."
  (zettel-workspace-wire-roster--decode-instant "RosterRowLastUpdated" value))

;;;; ---- The finish record ----

(defun zettel-workspace-wire-decode-roster-row-finish-by-user (value)
  "Decode VALUE as the empty `RosterRowFinishByUser': the user finished it."
  (zettel-workspace-wire--decode-empty "RosterRowFinishByUser" value))

(defun zettel-workspace-wire-decode-roster-row-finish-by-agent (value)
  "Decode VALUE as the empty `RosterRowFinishByAgent': an agent finished it."
  (zettel-workspace-wire--decode-empty "RosterRowFinishByAgent" value))

(defun zettel-workspace-wire-decode-roster-row-finish-by-merge (value)
  "Decode VALUE as the empty `RosterRowFinishByMerge': its merge finished it."
  (zettel-workspace-wire--decode-empty "RosterRowFinishByMerge" value))

(defun zettel-workspace-wire-decode-roster-row-finish-by-daemon (value)
  "Decode VALUE as the empty `RosterRowFinishByDaemon': the daemon finished it."
  (zettel-workspace-wire--decode-empty "RosterRowFinishByDaemon" value))

(defconst zettel-workspace-wire-roster-row-finish-by-arms
  '((user :user zettel-workspace-wire-decode-roster-row-finish-by-user)
    (agent :agent zettel-workspace-wire-decode-roster-row-finish-by-agent)
    (merge :merge zettel-workspace-wire-decode-roster-row-finish-by-merge)
    (daemon :daemon zettel-workspace-wire-decode-roster-row-finish-by-daemon))
  "`RosterRowFinish.by''s arm table: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun zettel-workspace-wire-decode-roster-row-finish-landed (value)
  "Decode VALUE as the empty `RosterRowFinishLanded': the work landed."
  (zettel-workspace-wire--decode-empty "RosterRowFinishLanded" value))

(defun zettel-workspace-wire-decode-roster-row-finish-delivered (value)
  "Decode VALUE as the empty `RosterRowFinishDelivered': nothing to land."
  (zettel-workspace-wire--decode-empty "RosterRowFinishDelivered" value))

(defun zettel-workspace-wire-decode-roster-row-finish-abandoned (value)
  "Decode VALUE as the empty `RosterRowFinishAbandoned': the work was given up."
  (zettel-workspace-wire--decode-empty "RosterRowFinishAbandoned" value))

(defconst zettel-workspace-wire-roster-row-finish-outcome-arms
  '((landed :landed zettel-workspace-wire-decode-roster-row-finish-landed)
    (delivered :delivered zettel-workspace-wire-decode-roster-row-finish-delivered)
    (abandoned :abandoned zettel-workspace-wire-decode-roster-row-finish-abandoned))
  "`RosterRowFinish.outcome''s arm table: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun zettel-workspace-wire-decode-roster-row-finish (value)
  "Decode VALUE as `RosterRowFinish', a plist `(:at-ms MS :by ONEOF :outcome O)'.
The DURABLE instant the workspace finished, epoch MILLISECONDS, who
finished it, and how its work ended, read from the daemon's record so it
survives an Emacs restart.  Emacs filters and orders by it and never draws
it (the `SPC p p' switcher offers the workspaces that most recently
finished).  AN UNSET `by' IS INVALID and is rejected loudly.  O is nil for
a finish recorded before outcomes were: nothing says how that work ended."
  (let ((object (zettel-workspace-wire--object "RosterRowFinish" value)))
    (zettel-workspace-wire--check-keys
     "RosterRowFinish" object
     (cons 'atMs (append (mapcar #'car zettel-workspace-wire-roster-row-finish-by-arms)
                         (mapcar #'car zettel-workspace-wire-roster-row-finish-outcome-arms))))
    (zettel-workspace-wire--decoded
     "RosterRowFinish"
     (list :at-ms (zettel-workspace-wire--decode-int64 "RosterRowFinish" 'atMs object)
           :by (zettel-workspace-wire--decode-oneof
                "RosterRowFinish" 'by object
                zettel-workspace-wire-roster-row-finish-by-arms)
           :outcome (zettel-workspace-wire--decode-oneof
                     "RosterRowFinish" 'outcome object
                     zettel-workspace-wire-roster-row-finish-outcome-arms t)))))

;;;; ---- The when column ----
;;
;; REGRESSION WATCH (2026-09-15): this strict decoder rejects the whole
;; WatchWorkspaceRoster push on an unknown `shown' arm, which blanks the roster
;; and drops every tab to a stale blue status.  When the daemon adds a `when'
;; arm, it MUST be added to `zettel-workspace-wire-roster-row-when-arms' in the same
;; change, or the tab bar goes dark.  The decode and the allow-list both read
;; that one table, so they cannot disagree with each other.

(defun zettel-workspace-wire-decode-roster-row-when-merged (value)
  "Decode VALUE as `RosterRowWhenMerged', a plist `(:at-ms)'."
  (zettel-workspace-wire-roster--decode-instant "RosterRowWhenMerged" value))

(defun zettel-workspace-wire-roster--decode-started-at (message value)
  "Decode VALUE as MESSAGE, a start message whose only field is `startedAtMs'.
Answers the plist `(:started-at-ms)'.  Every counting when-column arm (a
sync merge and a running turn) shares this one shape."
  (let ((object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys message object '(startedAtMs))
    (zettel-workspace-wire--decoded
     message
     (list :started-at-ms (zettel-workspace-wire--decode-int64 message 'startedAtMs object)))))

(defun zettel-workspace-wire-decode-roster-row-when-turn-running (value)
  "Decode VALUE as `RosterRowWhenTurnRunning', a plist `(:started-at-ms)'.
The instant the running turn started, exactly the footer clock's."
  (zettel-workspace-wire-roster--decode-started-at "RosterRowWhenTurnRunning" value))

(defun zettel-workspace-wire-decode-roster-row-when-sync-merging (value)
  "Decode VALUE as `RosterRowWhenSyncMerging', a plist `(:started-at-ms)'.
The instant the workspace's sync merge joined its repository's queue."
  (zettel-workspace-wire-roster--decode-started-at "RosterRowWhenSyncMerging" value))

(defun zettel-workspace-wire-decode-roster-row-when-no-turn-running (value)
  "Decode VALUE as `RosterRowWhenNoTurnRunning'.
A plist `(:last-turn-ended-at-ms)': the durable instant the workspace's
last turn ended, epoch MILLISECONDS,
nil when no turn of the workspace has ended."
  (let ((object (zettel-workspace-wire--object "RosterRowWhenNoTurnRunning" value)))
    (zettel-workspace-wire--check-keys "RosterRowWhenNoTurnRunning" object '(lastTurnEndedAtMs))
    (zettel-workspace-wire--decoded
     "RosterRowWhenNoTurnRunning"
     (list :last-turn-ended-at-ms
           (zettel-workspace-wire--decode-optional-int64
            "RosterRowWhenNoTurnRunning" 'lastTurnEndedAtMs object)))))

(defun zettel-workspace-wire-decode-roster-row-when-backlogged-cache (value)
  "Decode VALUE as `RosterRowWhenBackloggedCache', a plist `(:lapses-at-ms)'.
When the backlogged workspace's prompt cache lapses, epoch MILLISECONDS."
  (let ((object (zettel-workspace-wire--object "RosterRowWhenBackloggedCache" value)))
    (zettel-workspace-wire--check-keys "RosterRowWhenBackloggedCache" object '(lapsesAtMs))
    (zettel-workspace-wire--decoded
     "RosterRowWhenBackloggedCache"
     (list :lapses-at-ms (zettel-workspace-wire--decode-int64
                          "RosterRowWhenBackloggedCache" 'lapsesAtMs object)))))

(defun zettel-workspace-wire-decode-roster-row-when-backlogged (value)
  "Decode VALUE as `RosterRowWhenBacklogged', a plist `(:at-ms :cache)'.
The instant the workspace was moved into the backlog, and the lapse
of its prompt cache when the daemon knows it (nil otherwise).  Emacs
draws no backlogged row, but the roster push carries them, so this
decodes them whole."
  (let ((object (zettel-workspace-wire--object "RosterRowWhenBacklogged" value)))
    (zettel-workspace-wire--check-keys "RosterRowWhenBacklogged" object '(atMs cache))
    (zettel-workspace-wire--decoded
     "RosterRowWhenBacklogged"
     (list :at-ms (zettel-workspace-wire--decode-int64 "RosterRowWhenBacklogged" 'atMs object)
           :cache (zettel-workspace-wire--decode-optional-message
                   "RosterRowWhenBacklogged" 'cache object
                   #'zettel-workspace-wire-decode-roster-row-when-backlogged-cache)))))

(defconst zettel-workspace-wire-roster-row-when-arms
  '((syncMerging :sync-merging zettel-workspace-wire-decode-roster-row-when-sync-merging)
    (turnRunning :turn-running zettel-workspace-wire-decode-roster-row-when-turn-running)
    (noTurnRunning :no-turn-running zettel-workspace-wire-decode-roster-row-when-no-turn-running)
    (merged :merged zettel-workspace-wire-decode-roster-row-when-merged)
    (backlogged :backlogged zettel-workspace-wire-decode-roster-row-when-backlogged))
  "`RosterRowWhen.shown''s arm table: (WIRE-KEY ARM-KEYWORD DECODER).
The ONE list of the when-column's arms: the oneof decode and the key
allow-list both read it.")

(defun zettel-workspace-wire-decode-roster-row-when-shown (value)
  "Decode `RosterRowWhen''s `shown' oneof from the object VALUE.
NEVER UNSET: every row has an arm to draw, `noTurnRunning' at the least."
  (zettel-workspace-wire--decode-oneof
   "RosterRowWhen" 'shown value zettel-workspace-wire-roster-row-when-arms))

(defun zettel-workspace-wire-decode-roster-row-when (value)
  "Decode VALUE as `RosterRowWhen': the oneof plist."
  (let ((object (zettel-workspace-wire--object "RosterRowWhen" value)))
    (zettel-workspace-wire--check-keys "RosterRowWhen" object
                                 (mapcar #'car zettel-workspace-wire-roster-row-when-arms))
    (zettel-workspace-wire--decoded
     "RosterRowWhen" (zettel-workspace-wire-decode-roster-row-when-shown object))))

;;;; ---- The detail panel ----

(defun zettel-workspace-wire-decode-roster-row-detail-branch (value)
  "Decode VALUE as `RosterRowDetailBranch', a plist `(:name)'."
  (let ((object (zettel-workspace-wire--object "RosterRowDetailBranch" value)))
    (zettel-workspace-wire--check-keys "RosterRowDetailBranch" object '(name))
    (zettel-workspace-wire--decoded
     "RosterRowDetailBranch"
     (list :name (zettel-workspace-wire--decode-string
                  "RosterRowDetailBranch" 'name object)))))

(defun zettel-workspace-wire-decode-roster-row-detail-parent-branch (value)
  "Decode VALUE as `RosterRowDetailParentBranch', a plist `(:name)'."
  (let ((object (zettel-workspace-wire--object "RosterRowDetailParentBranch" value)))
    (zettel-workspace-wire--check-keys "RosterRowDetailParentBranch" object '(name))
    (zettel-workspace-wire--decoded
     "RosterRowDetailParentBranch"
     (list :name (zettel-workspace-wire--decode-string
                  "RosterRowDetailParentBranch" 'name object)))))

(defun zettel-workspace-wire-decode-roster-row-detail-summary (value)
  "Decode VALUE as `RosterRowDetailSummary', a plist `(:text)'."
  (let ((object (zettel-workspace-wire--object "RosterRowDetailSummary" value)))
    (zettel-workspace-wire--check-keys "RosterRowDetailSummary" object '(text))
    (zettel-workspace-wire--decoded
     "RosterRowDetailSummary"
     (list :text (zettel-workspace-wire--decode-string
                  "RosterRowDetailSummary" 'text object)))))

(defun zettel-workspace-wire-decode-roster-row-detail-commits (value)
  "Decode VALUE as `RosterRowDetailCommits', a plist `(:count)'.
The count is how many commits the workspace's branch holds beyond its
merge-base with its parent branch; zero is a real count, which protojson
omits."
  (let ((object (zettel-workspace-wire--object "RosterRowDetailCommits" value)))
    (zettel-workspace-wire--check-keys "RosterRowDetailCommits" object '(count))
    (zettel-workspace-wire--decoded
     "RosterRowDetailCommits"
     (list :count (zettel-workspace-wire--decode-uint32
                   "RosterRowDetailCommits" 'count object)))))

(defun zettel-workspace-wire-decode-roster-row-detail-child-receded (value)
  "Decode VALUE as `RosterRowDetailChildReceded' and return t.
EMPTY, and PRESENCE IS THE FACT: the child's own row recedes."
  (zettel-workspace-wire--decode-empty "RosterRowDetailChildReceded" value)
  t)

(defun zettel-workspace-wire-decode-roster-row-detail-child (value)
  "Decode VALUE as `RosterRowDetailChild', a plist `(:workspace :name :receded)'.
The workspace ref is required; `receded' is PRESENT OR ABSENT, presence
being the fact that the child's own row recedes."
  (let ((object (zettel-workspace-wire--object "RosterRowDetailChild" value)))
    (zettel-workspace-wire--check-keys "RosterRowDetailChild" object '(workspace name receded))
    (zettel-workspace-wire--decoded
     "RosterRowDetailChild"
     (list :workspace (zettel-workspace-wire--decode-message
                       "RosterRowDetailChild" 'workspace object
                       #'zettel-workspace-wire-decode-workspace-ref)
           :name (zettel-workspace-wire--decode-string
                  "RosterRowDetailChild" 'name object)
           :receded (zettel-workspace-wire--decode-optional-message
                     "RosterRowDetailChild" 'receded object
                     #'zettel-workspace-wire-decode-roster-row-detail-child-receded)))))

(defun zettel-workspace-wire-decode-roster-row-detail (value)
  "Decode VALUE as `RosterRowDetail', a plist of its lines.
Each line is PRESENT OR ABSENT BY MESSAGE PRESENCE rather than by an empty
string — the proto says so at the message — so an absent line decodes to
nil and is omitted, never rendered blank.  This is the one place in the
roster where an absent message field is not a breach.  `children' is a
repeated field: absent (protojson omits an empty list) decodes to nil."
  (let ((object (zettel-workspace-wire--object "RosterRowDetail" value)))
    (zettel-workspace-wire--check-keys "RosterRowDetail" object
                                 '(branch parentBranch summary commits children mergeStages))
    (zettel-workspace-wire--decoded
     "RosterRowDetail"
     (list :branch (zettel-workspace-wire--decode-optional-message
                    "RosterRowDetail" 'branch object
                    #'zettel-workspace-wire-decode-roster-row-detail-branch)
           :parent-branch (zettel-workspace-wire--decode-optional-message
                           "RosterRowDetail" 'parentBranch object
                           #'zettel-workspace-wire-decode-roster-row-detail-parent-branch)
           :summary (zettel-workspace-wire--decode-optional-message
                     "RosterRowDetail" 'summary object
                     #'zettel-workspace-wire-decode-roster-row-detail-summary)
           :commits (zettel-workspace-wire--decode-optional-message
                     "RosterRowDetail" 'commits object
                     #'zettel-workspace-wire-decode-roster-row-detail-commits)
           :children (zettel-workspace-wire--decode-repeated
                      "RosterRowDetail" 'children object
                      #'zettel-workspace-wire-decode-roster-row-detail-child)))))

;;;; ---- The 23 status arms ----
;;
;; Each is EMPTY BY DESIGN: being set is the entire assertion, and a payload
;; would be a second place for the status to disagree with itself.

(defun zettel-workspace-wire-decode-roster-row-status-submitting (value)
  "Decode VALUE as the empty `RosterRowStatusSubmitting'.
The prompt\='s wait on the vendor has outlived the daemon\='s vendor-wait
hold: inside the hold the daemon sends `thinking\=' instead, so the arm is
drawn as it arrives."
  (zettel-workspace-wire--decode-empty "RosterRowStatusSubmitting" value))

(defun zettel-workspace-wire-decode-roster-row-status-thinking (value)
  "Decode VALUE as the empty `RosterRowStatusThinking'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusThinking" value))

(defun zettel-workspace-wire-decode-roster-row-status-awaiting-response (value)
  "Decode VALUE as the empty `RosterRowStatusAwaitingResponse'.
A turn runs and its current request to the vendor API has not been
answered past the daemon\='s vendor-wait hold: the footer\='s `working ·
waiting\=' step with its `awaiting_response\=' reason.  Inside the hold the
daemon sends `thinking\=' instead."
  (zettel-workspace-wire--decode-empty "RosterRowStatusAwaitingResponse" value))

(defun zettel-workspace-wire-decode-roster-row-status-vendor-silent (value)
  "Decode VALUE as the empty `RosterRowStatusVendorSilent'.
A turn runs but the vendor has been silent past the daemon's
vendor-silence threshold: the footer's `working · waiting' step with
its `silent' reason."
  (zettel-workspace-wire--decode-empty "RosterRowStatusVendorSilent" value))

(defun zettel-workspace-wire-decode-roster-row-status-clearing (value)
  "Decode VALUE as the empty `RosterRowStatusClearing'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusClearing" value))

(defun zettel-workspace-wire-decode-roster-row-status-compacting (value)
  "Decode VALUE as the empty `RosterRowStatusCompacting'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusCompacting" value))

(defun zettel-workspace-wire-decode-roster-row-status-permission (value)
  "Decode VALUE as the empty `RosterRowStatusPermission'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusPermission" value))

(defun zettel-workspace-wire-decode-roster-row-status-question (value)
  "Decode VALUE as the empty `RosterRowStatusQuestion'.
A question batch waits on the user's answers: a question gate."
  (zettel-workspace-wire--decode-empty "RosterRowStatusQuestion" value))

(defun zettel-workspace-wire-decode-roster-row-status-done (value)
  "Decode VALUE as the empty `RosterRowStatusDone'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusDone" value))

(defun zettel-workspace-wire-decode-roster-row-status-interrupted (value)
  "Decode VALUE as the empty `RosterRowStatusInterrupted'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusInterrupted" value))

(defun zettel-workspace-wire-decode-roster-row-status-turn-failed (value)
  "Decode VALUE as the empty `RosterRowStatusTurnFailed'.
The last turn ended by failing: a turn end like done and interrupted,
with the same read rule, drawn blue."
  (zettel-workspace-wire--decode-empty "RosterRowStatusTurnFailed" value))

(defun zettel-workspace-wire-decode-roster-row-status-ready (value)
  "Decode VALUE as the empty `RosterRowStatusReady'.
BOTH the idle and ready render states resolve here."
  (zettel-workspace-wire--decode-empty "RosterRowStatusReady" value))

(defun zettel-workspace-wire-decode-roster-row-status-idle-async (value)
  "Decode VALUE as the empty `RosterRowStatusIdleAsync'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusIdleAsync" value))

(defun zettel-workspace-wire-decode-roster-row-status-vendor-blocked (value)
  "Decode VALUE as the empty `RosterRowStatusVendorBlocked'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusVendorBlocked" value))

(defun zettel-workspace-wire-decode-roster-row-status-turn-died (value)
  "Decode VALUE as the empty `RosterRowStatusTurnDied'.
The last turn died with Zettel's own machinery (its vendor query, or
the agent process): a Zettel fault, standing until the next turn."
  (zettel-workspace-wire--decode-empty "RosterRowStatusTurnDied" value))

(defun zettel-workspace-wire-decode-roster-row-status-vendor-fault (value)
  "Decode VALUE as the empty `RosterRowStatusVendorFault'.
The vendor will not start while Zettel serves: a vendor fault."
  (zettel-workspace-wire--decode-empty "RosterRowStatusVendorFault" value))

(defun zettel-workspace-wire-decode-roster-row-status-network-fault (value)
  "Decode VALUE as the empty `RosterRowStatusNetworkFault'.
This machine cannot reach the network: a network fault."
  (zettel-workspace-wire--decode-empty "RosterRowStatusNetworkFault" value))

(defun zettel-workspace-wire-decode-roster-row-status-api-retrying (value)
  "Decode VALUE as the empty `RosterRowStatusApiRetrying'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusApiRetrying" value))

(defun zettel-workspace-wire-decode-roster-row-status-finishing (value)
  "Decode VALUE as the empty `RosterRowStatusFinishing'.
A finish of the workspace was refused or stands: the footer's `finishing'
status."
  (zettel-workspace-wire--decode-empty "RosterRowStatusFinishing" value))

(defun zettel-workspace-wire-decode-roster-row-status-daemon-impaired (value)
  "Decode VALUE as the empty `RosterRowStatusDaemonImpaired'.
The daemon itself cannot serve the workspace: a Zettel fault."
  (zettel-workspace-wire--decode-empty "RosterRowStatusDaemonImpaired" value))

(defun zettel-workspace-wire-decode-roster-row-status-waiting (value)
  "Decode VALUE as the empty `RosterRowStatusWaiting'.
The session waits on an interrupt landing; a permission, a question or
a cold gate has its own arm."
  (zettel-workspace-wire--decode-empty "RosterRowStatusWaiting" value))

(defun zettel-workspace-wire-decode-roster-row-status-init (value)
  "Decode VALUE as the empty `RosterRowStatusInit'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusInit" value))

(defun zettel-workspace-wire-decode-roster-row-status-severed (value)
  "Decode VALUE as the empty `RosterRowStatusSevered'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusSevered" value))

(defun zettel-workspace-wire-decode-roster-row-status-start-failed (value)
  "Decode VALUE as the empty `RosterRowStatusStartFailed'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusStartFailed" value))

(defun zettel-workspace-wire-decode-roster-row-status-degraded (value)
  "Decode VALUE as the empty `RosterRowStatusDegraded'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusDegraded" value))

(defun zettel-workspace-wire-decode-roster-row-status-dead (value)
  "Decode VALUE as the empty `RosterRowStatusDead'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusDead" value))

(defun zettel-workspace-wire-decode-roster-row-status-merging (value)
  "Decode VALUE as the empty `RosterRowStatusMerging'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusMerging" value))

(defun zettel-workspace-wire-decode-roster-row-status-merge-queued (value)
  "Decode VALUE as the empty `RosterRowStatusMergeQueued'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusMergeQueued" value))

(defun zettel-workspace-wire-decode-roster-row-status-merge-failed (value)
  "Decode VALUE as the empty `RosterRowStatusMergeFailed'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusMergeFailed" value))

(defun zettel-workspace-wire-decode-roster-row-status-merged (value)
  "Decode VALUE as the empty `RosterRowStatusMerged'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusMerged" value))

(defun zettel-workspace-wire-decode-roster-row-status-none (value)
  "Decode VALUE as the empty `RosterRowStatusNone'.
Distinct from an unset oneof: \"the resolver looked and there is none\" is
an assertion, where an unset oneof is the absence of one."
  (zettel-workspace-wire--decode-empty "RosterRowStatusNone" value))

(defun zettel-workspace-wire-decode-roster-row-status-inactive (value)
  "Decode VALUE as the empty `RosterRowStatusInactive'."
  (zettel-workspace-wire--decode-empty "RosterRowStatusInactive" value))

(defun zettel-workspace-wire-decode-roster-row-status-cold-gate (value)
  "Decode VALUE as the empty `RosterRowStatusColdGate'.
The session is parked on its cold gate's answer."
  (zettel-workspace-wire--decode-empty "RosterRowStatusColdGate" value))

(defconst zettel-workspace-wire-roster-row-status-arms
  '((submitting :submitting zettel-workspace-wire-decode-roster-row-status-submitting)
    (thinking :thinking zettel-workspace-wire-decode-roster-row-status-thinking)
    (awaitingResponse :awaiting-response
                      zettel-workspace-wire-decode-roster-row-status-awaiting-response)
    (vendorSilent :vendor-silent
                  zettel-workspace-wire-decode-roster-row-status-vendor-silent)
    (clearing :clearing zettel-workspace-wire-decode-roster-row-status-clearing)
    (compacting :compacting zettel-workspace-wire-decode-roster-row-status-compacting)
    (permission :permission zettel-workspace-wire-decode-roster-row-status-permission)
    (question :question zettel-workspace-wire-decode-roster-row-status-question)
    (done :done zettel-workspace-wire-decode-roster-row-status-done)
    (interrupted :interrupted zettel-workspace-wire-decode-roster-row-status-interrupted)
    (turnFailed :turn-failed zettel-workspace-wire-decode-roster-row-status-turn-failed)
    (ready :ready zettel-workspace-wire-decode-roster-row-status-ready)
    (idleAsync :idle-async zettel-workspace-wire-decode-roster-row-status-idle-async)
    (vendorBlocked :vendor-blocked
                   zettel-workspace-wire-decode-roster-row-status-vendor-blocked)
    (vendorFault :vendor-fault
                 zettel-workspace-wire-decode-roster-row-status-vendor-fault)
    (networkFault :network-fault
                  zettel-workspace-wire-decode-roster-row-status-network-fault)
    (apiRetrying :api-retrying
                 zettel-workspace-wire-decode-roster-row-status-api-retrying)
    (finishing :finishing zettel-workspace-wire-decode-roster-row-status-finishing)
    (daemonImpaired :daemon-impaired
                    zettel-workspace-wire-decode-roster-row-status-daemon-impaired)
    (waiting :waiting zettel-workspace-wire-decode-roster-row-status-waiting)
    (coldGate :cold-gate zettel-workspace-wire-decode-roster-row-status-cold-gate)
    (init :init zettel-workspace-wire-decode-roster-row-status-init)
    (severed :severed zettel-workspace-wire-decode-roster-row-status-severed)
    (startFailed :start-failed zettel-workspace-wire-decode-roster-row-status-start-failed)
    (degraded :degraded zettel-workspace-wire-decode-roster-row-status-degraded)
    (dead :dead zettel-workspace-wire-decode-roster-row-status-dead)
    (turnDied :turn-died zettel-workspace-wire-decode-roster-row-status-turn-died)
    (merging :merging zettel-workspace-wire-decode-roster-row-status-merging)
    (mergeQueued :merge-queued zettel-workspace-wire-decode-roster-row-status-merge-queued)
    (mergeFailed :merge-failed zettel-workspace-wire-decode-roster-row-status-merge-failed)
    (merged :merged zettel-workspace-wire-decode-roster-row-status-merged)
    (none :none zettel-workspace-wire-decode-roster-row-status-none)
    (inactive :inactive zettel-workspace-wire-decode-roster-row-status-inactive))
  "`RosterRow.status''s arm table: (WIRE-KEY ARM-KEYWORD DECODER).
The whole declared vocabulary, in the proto's own order.  A test pins it
against the checked-in Go bindings, so an arm landed in the contract
without a decoder here fails loudly instead of decoding as an unknown
field at some later push.")

(defconst zettel-workspace-wire-roster-row-status-keywords
  (mapcar #'cadr zettel-workspace-wire-roster-row-status-arms)
  "Every `RosterRow.status' arm keyword, in the proto's order.
status.el's color table is asserted row for row against this list.")

;;;; ---- RosterRow ----

(defun zettel-workspace-wire-decode-roster-row-workspace-workspace (value)
  "Decode `RosterRowWorkspace''s `workspace' field VALUE as a WorkspaceRef."
  (zettel-workspace-wire-decode-workspace-ref value))

(defun zettel-workspace-wire-decode-roster-row-workspace (value)
  "Decode VALUE as `RosterRowWorkspace', a plist `(:workspace REF)'.
The join key every gesture on the row travels back with."
  (let ((object (zettel-workspace-wire--object "RosterRowWorkspace" value)))
    (zettel-workspace-wire--check-keys "RosterRowWorkspace" object '(workspace))
    (zettel-workspace-wire--decoded
     "RosterRowWorkspace"
     (list :workspace (zettel-workspace-wire--decode-message
                       "RosterRowWorkspace" 'workspace object
                       #'zettel-workspace-wire-decode-roster-row-workspace-workspace)))))

(defun zettel-workspace-wire-decode-roster-row-status (value)
  "Decode `RosterRow''s `status' oneof from the object VALUE.
AN UNSET ONEOF IS INVALID and is rejected LOUDLY: a row with no lifecycle
is a contract breach, not a default dot.  Two arms set is the same breach
from the other side, and an arm this build does not know is refused as an
unknown field by the row's key check."
  (zettel-workspace-wire--decode-oneof
   "RosterRow" 'status value zettel-workspace-wire-roster-row-status-arms))

(defconst zettel-workspace-wire--roster-row-keys
  (append '(workspace attention viewed idleAsyncUnread reviving page detachedLive oneShot oneShotsMember opening click mergePaused mergeTurn openOwnedPullRequest contextHeat visibility lastSelected lastInteracted lastTurnEnded lastTurnBoundary lastTurnStarted finish lastUpdated availability name repository current when detail finished queue)
          (mapcar #'car zettel-workspace-wire-roster-row-status-arms))
  "Every key `RosterRow' may carry: its own fields plus the 22 status arms.
`queue', the row's standing in a merge queue, is accepted and not decoded:
the sidebar draws it, and nothing in Emacs reads it.")

(defconst zettel-workspace-wire--roster-row-identity-keys '(workspace)
  "The one field of a `RosterRow' inside the workspaces tree on the wire.
A named constant rather than a literal list at the check, because this
decoder narrows `RosterRow' on purpose
\(`zettel-workspace-wire-decode-roster-row-identity').")

(defun zettel-workspace-wire-decode-roster-row-identity (value)
  "Decode VALUE as a `RosterRow' that carries its identity alone.
Returns `(:workspace W)'.  THIS IS THE FORM A ROW TAKES INSIDE THE
WORKSPACES TREE ON THE WIRE (`frontend.v1.RosterPush'): the tree states
structure, and each row\='s content rides in the push\='s `rows', joined by
this identity (`zettel-workspace-roster--join-tree').  Any other field on such a
row is a breach, never ignored."
  (let ((object (zettel-workspace-wire--object "RosterRow" value)))
    (zettel-workspace-wire--check-keys "RosterRow" object zettel-workspace-wire--roster-row-identity-keys)
    (zettel-workspace-wire--decoded
     "RosterRow"
     (list :workspace (zettel-workspace-wire--decode-message
                       "RosterRow" 'workspace object
                       #'zettel-workspace-wire-decode-roster-row-workspace)))))

(defun zettel-workspace-wire-decode-roster-row (value)
  "Decode VALUE as `RosterRow'.
Returns `(:workspace W :attention A :viewed V
:idle-async-unread IU :reviving R :page PAGE
:detached-live DL :one-shot OS :opening O :click CLICK
:merge-paused MP :merge-turn MT :open-owned-pull-request OP
:context-heat CH :visibility VIS
:last-selected L :last-interacted LI :last-turn-ended LT
:last-turn-boundary LB :last-turn-started LS :finish FIN
:last-updated LU
:availability AV
:name N :repository REPO :status
S :current C :when WHEN :detail D :finished FINISHED)', with the message tree
preserved as the contract spells it.  A row carries no family: each list
nests its rows in its own row type (`RosterOpenRow')."
  (let ((object (zettel-workspace-wire--object "RosterRow" value)))
    (zettel-workspace-wire--check-keys "RosterRow" object zettel-workspace-wire--roster-row-keys)
    (zettel-workspace-wire--decoded
     "RosterRow"
     (zettel-workspace-wire--check-roster-row-idle-async-unread
     (list :workspace (zettel-workspace-wire--decode-message
                       "RosterRow" 'workspace object
                       #'zettel-workspace-wire-decode-roster-row-workspace)
           :attention (zettel-workspace-wire--decode-optional-message
                       "RosterRow" 'attention object
                       #'zettel-workspace-wire-decode-roster-row-attention)
           :viewed (zettel-workspace-wire--decode-optional-message
                    "RosterRow" 'viewed object
                    #'zettel-workspace-wire-decode-roster-row-viewed)
           :idle-async-unread (zettel-workspace-wire--decode-optional-message
                               "RosterRow" 'idleAsyncUnread object
                               #'zettel-workspace-wire-decode-roster-row-idle-async-unread)
           :reviving (zettel-workspace-wire--decode-optional-message
                      "RosterRow" 'reviving object
                      #'zettel-workspace-wire-decode-roster-row-reviving)
           :page (zettel-workspace-wire--decode-message
                  "RosterRow" 'page object
                  #'zettel-workspace-wire-decode-roster-row-page)
           :detached-live (zettel-workspace-wire--decode-optional-message
                           "RosterRow" 'detachedLive object
                           #'zettel-workspace-wire-decode-roster-row-detached-live)
           :one-shot (zettel-workspace-wire--decode-optional-message
                      "RosterRow" 'oneShot object
                      #'zettel-workspace-wire-decode-roster-row-one-shot)
           :one-shots-member (zettel-workspace-wire--decode-optional-message
                              "RosterRow" 'oneShotsMember object
                              #'zettel-workspace-wire-decode-roster-row-one-shots-member)
           :opening (zettel-workspace-wire--decode-optional-message
                     "RosterRow" 'opening object
                     #'zettel-workspace-wire-decode-roster-row-opening)
           :click (zettel-workspace-wire--decode-message
                   "RosterRow" 'click object
                   #'zettel-workspace-wire-decode-roster-row-click)
           :merge-paused (zettel-workspace-wire--decode-optional-message
                          "RosterRow" 'mergePaused object
                          #'zettel-workspace-wire-decode-roster-row-merge-paused)
           :merge-turn (zettel-workspace-wire--decode-optional-message
                        "RosterRow" 'mergeTurn object
                        #'zettel-workspace-wire-decode-roster-row-merge-turn)
           :open-owned-pull-request
           (zettel-workspace-wire--decode-optional-message
            "RosterRow" 'openOwnedPullRequest object
            #'zettel-workspace-wire-decode-roster-row-open-owned-pull-request)
           :context-heat
           (zettel-workspace-wire--decode-optional-message
            "RosterRow" 'contextHeat object
            #'zettel-workspace-wire-decode-roster-row-context-heat)
           :visibility (zettel-workspace-wire--decode-message
                        "RosterRow" 'visibility object
                        #'zettel-workspace-wire-decode-roster-row-visibility)
           :last-selected (zettel-workspace-wire--decode-optional-message
                           "RosterRow" 'lastSelected object
                           #'zettel-workspace-wire-decode-roster-row-last-selected)
           :last-interacted (zettel-workspace-wire--decode-optional-message
                             "RosterRow" 'lastInteracted object
                             #'zettel-workspace-wire-decode-roster-row-last-interacted)
           :last-turn-ended (zettel-workspace-wire--decode-optional-message
                             "RosterRow" 'lastTurnEnded object
                             #'zettel-workspace-wire-decode-roster-row-last-turn-ended)
           :last-turn-boundary (zettel-workspace-wire--decode-optional-message
                                "RosterRow" 'lastTurnBoundary object
                                #'zettel-workspace-wire-decode-roster-row-last-turn-boundary)
           :last-turn-started (zettel-workspace-wire--decode-optional-message
                               "RosterRow" 'lastTurnStarted object
                               #'zettel-workspace-wire-decode-roster-row-last-turn-started)
           :finish (zettel-workspace-wire--decode-optional-message
                    "RosterRow" 'finish object
                    #'zettel-workspace-wire-decode-roster-row-finish)
           :last-updated (zettel-workspace-wire--decode-message
                          "RosterRow" 'lastUpdated object
                          #'zettel-workspace-wire-decode-roster-row-last-updated)
           :availability (zettel-workspace-wire--decode-message
                          "RosterRow" 'availability object
                          #'zettel-workspace-wire-decode-roster-row-availability)
           :name (zettel-workspace-wire--decode-message
                  "RosterRow" 'name object
                  #'zettel-workspace-wire-decode-roster-row-name)
           :repository (zettel-workspace-wire--decode-optional-message
                        "RosterRow" 'repository object
                        #'zettel-workspace-wire-decode-roster-row-repository)
           :status (zettel-workspace-wire-decode-roster-row-status object)
           :current (zettel-workspace-wire--decode-message
                     "RosterRow" 'current object
                     #'zettel-workspace-wire-decode-roster-row-current)
           :when (zettel-workspace-wire--decode-message
                  "RosterRow" 'when object
                  #'zettel-workspace-wire-decode-roster-row-when)
           :detail (zettel-workspace-wire--decode-message
                    "RosterRow" 'detail object
                    #'zettel-workspace-wire-decode-roster-row-detail)
           :finished (zettel-workspace-wire--decode-message
                      "RosterRow" 'finished object
                      #'zettel-workspace-wire-decode-roster-row-finished))))))

(defun zettel-workspace-wire--check-roster-row-idle-async-unread (row)
  "Return the decoded ROW, refusing an unread-turn-end marker off `idle_async'.
`RosterRowIdleAsyncUnread' stands only on an `idle_async' row; one on any
other arm is a contract breach, refused loudly rather than drawn."
  (let ((end (plist-get row :idle-async-unread))
        (arm (plist-get (plist-get row :status) :arm)))
    (when (and end (not (eq arm :idle-async)))
      (zettel-workspace-wire--fail
       "RosterRow" 'idle_async_unread
       (format "the marker (turn end %s) stands on status %s, and only an idle_async row may carry it"
               end arm)))
    row))

;;;; ---- The lists' rows ----
;;
;; EACH LIST WRAPS THE SHARED ROW IN ITS OWN ROW TYPE: an open row states its
;; tab and nests its open family, and a backlogged, a merged or a finished row
;; stands alone.  The roster lists every workspace in
;; exactly one of them.

(defun zettel-workspace-wire--decode-row-list (message-name value decode-row)
  "Decode VALUE as MESSAGE-NAME, one list's rows: a plist `(:rows LIST)'.
Every such message (`RosterBacklogRows', `RosterMergedRows',
`RosterFinishedRows') is one repeated `rows' field in drawn order, each
element decoded by DECODE-ROW."
  (let ((object (zettel-workspace-wire--object message-name value)))
    (zettel-workspace-wire--check-keys message-name object '(rows))
    (zettel-workspace-wire--decoded
     message-name
     (list :rows (zettel-workspace-wire--decode-repeated message-name 'rows object decode-row)))))

(defun zettel-workspace-wire-decode-roster-open-row-tab-numbered (value)
  "Decode VALUE as `RosterOpenRowTabNumbered', a plist `(:number N)'.
N counts from 1 in the Open section's walk, with no gap."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowTabNumbered" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowTabNumbered" object '(number))
    (zettel-workspace-wire--decoded
     "RosterOpenRowTabNumbered"
     (list :number (zettel-workspace-wire--decode-uint32 "RosterOpenRowTabNumbered" 'number object)))))

(defun zettel-workspace-wire-decode-roster-open-row-tab-folded (value)
  "Decode VALUE as the empty message `RosterOpenRowTabFolded'."
  (zettel-workspace-wire--decode-empty "RosterOpenRowTabFolded" value))

(defun zettel-workspace-wire-decode-roster-open-row-tab-untabbed (value)
  "Decode VALUE as the empty message `RosterOpenRowTabUntabbed'."
  (zettel-workspace-wire--decode-empty "RosterOpenRowTabUntabbed" value))

(defun zettel-workspace-wire-decode-roster-open-row-tab-unnumbered (value)
  "Decode VALUE as the empty message `RosterOpenRowTabUnnumbered'."
  (zettel-workspace-wire--decode-empty "RosterOpenRowTabUnnumbered" value))

(defun zettel-workspace-wire-decode-roster-open-row-tab (value)
  "Decode VALUE as `RosterOpenRowTab', a plist `(:tab ARM)'.
THE ARM IS THE TAB: `:numbered' is drawn on the bar at its number,
`:unnumbered' (a drawn row outside the space the number keys are narrowed
to) is drawn on the bar with no number, `:folded' (a space's fold covers
it) is open but undrawn, and `:untabbed' \(a space's header whose lead
takes no tab) is open and never a tab at all: it is never drawn and takes
no number.  It is never unset: every open row states its tab."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowTab" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowTab" object '(numbered folded untabbed unnumbered))
    (zettel-workspace-wire--decoded
     "RosterOpenRowTab"
     (list :tab (zettel-workspace-wire--decode-oneof
                 "RosterOpenRowTab" 'tab object
                 '((numbered :numbered zettel-workspace-wire-decode-roster-open-row-tab-numbered)
                   (folded :folded zettel-workspace-wire-decode-roster-open-row-tab-folded)
                   (untabbed :untabbed zettel-workspace-wire-decode-roster-open-row-tab-untabbed)
                   (unnumbered :unnumbered zettel-workspace-wire-decode-roster-open-row-tab-unnumbered)))))))

(defun zettel-workspace-wire-decode-roster-open-row-repository-divider (value)
  "Decode VALUE as `RosterOpenRowRepositoryDivider'.
The plist is `(:name NAME :main-workspace REF)': REF is the repository's
main workspace a click on the name selects, nil when the daemon names none."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowRepositoryDivider" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowRepositoryDivider" object '(name mainWorkspace))
    (zettel-workspace-wire--decoded
     "RosterOpenRowRepositoryDivider"
     (list :name (zettel-workspace-wire--decode-string
                  "RosterOpenRowRepositoryDivider" 'name object)
           :main-workspace (zettel-workspace-wire--decode-optional-message
                            "RosterOpenRowRepositoryDivider" 'mainWorkspace object
                            #'zettel-workspace-wire-decode-workspace-ref)))))

(defun zettel-workspace-wire-decode-roster-open-row-children-collapsed (value)
  "Decode VALUE as the empty message `RosterOpenRowChildrenCollapsed'."
  (zettel-workspace-wire--decode-empty "RosterOpenRowChildrenCollapsed" value))

(defun zettel-workspace-wire-decode-roster-open-row-children-expanded (value)
  "Decode VALUE as the empty message `RosterOpenRowChildrenExpanded'.
The arm is the fact: a collapse may always be asked."
  (zettel-workspace-wire--decode-empty "RosterOpenRowChildrenExpanded" value))

(defun zettel-workspace-wire-decode-roster-open-row-children-fold (value)
  "Decode VALUE as `RosterOpenRowChildrenFold', a plist `(:fold ARM)'.
`:collapsed' children have their tabs folded off the bar, `:expanded' are
listed."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowChildrenFold" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowChildrenFold" object '(expanded collapsed))
    (zettel-workspace-wire--decoded
     "RosterOpenRowChildrenFold"
     (list :fold (zettel-workspace-wire--decode-oneof
                  "RosterOpenRowChildrenFold" 'fold object
                  '((expanded :expanded zettel-workspace-wire-decode-roster-open-row-children-expanded)
                    (collapsed :collapsed zettel-workspace-wire-decode-roster-open-row-children-collapsed)))))))

(defun zettel-workspace-wire-decode-roster-open-row-repository-block (value)
  "Decode VALUE as `RosterOpenRowRepositoryBlock'.
The plist is `(:repository REF :divider DIVIDER :rows ROWS)': one other
repository's children of an open row, ROWS each an open row in drawn order."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowRepositoryBlock" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowRepositoryBlock" object '(repository divider rows))
    (zettel-workspace-wire--decoded
     "RosterOpenRowRepositoryBlock"
     (list :repository (zettel-workspace-wire--decode-message
                        "RosterOpenRowRepositoryBlock" 'repository object
                        #'zettel-workspace-wire-decode-repository-ref)
           :divider (zettel-workspace-wire--decode-message
                     "RosterOpenRowRepositoryBlock" 'divider object
                     #'zettel-workspace-wire-decode-roster-open-row-repository-divider)
           :rows (zettel-workspace-wire--decode-repeated
                  "RosterOpenRowRepositoryBlock" 'rows object
                  #'zettel-workspace-wire-decode-roster-open-row)))))

(defun zettel-workspace-wire-decode-roster-open-row-recency-gutter-older (value)
  "Decode VALUE as `RosterOpenRowRecencyGutterOlder', a plist `(:presses N)'.
`s-[' lands on the row's tab in N presses, from 1."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowRecencyGutterOlder" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowRecencyGutterOlder" object '(presses))
    (zettel-workspace-wire--decoded
     "RosterOpenRowRecencyGutterOlder"
     (list :presses (zettel-workspace-wire--decode-uint32 "RosterOpenRowRecencyGutterOlder" 'presses object)))))

(defun zettel-workspace-wire-decode-roster-open-row-recency-gutter-newer (value)
  "Decode VALUE as `RosterOpenRowRecencyGutterNewer', a plist `(:presses N)'.
`s-]' lands on the row's tab in N presses, from 1."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowRecencyGutterNewer" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowRecencyGutterNewer" object '(presses))
    (zettel-workspace-wire--decoded
     "RosterOpenRowRecencyGutterNewer"
     (list :presses (zettel-workspace-wire--decode-uint32 "RosterOpenRowRecencyGutterNewer" 'presses object)))))

(defun zettel-workspace-wire-decode-roster-open-row-recency-gutter (value)
  "Decode VALUE as `RosterOpenRowRecencyGutter', a plist `(:reach ONEOF)'.
The arm is the chord that reaches the row's tab in fewer presses: the
gutter the sidebar draws, from the reach Emacs itself reported
\(recency-reach.el)."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowRecencyGutter" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowRecencyGutter" object '(older newer))
    (zettel-workspace-wire--decoded
     "RosterOpenRowRecencyGutter"
     (list :reach (zettel-workspace-wire--decode-oneof
                   "RosterOpenRowRecencyGutter" 'reach object
                   '((older :older zettel-workspace-wire-decode-roster-open-row-recency-gutter-older)
                     (newer :newer zettel-workspace-wire-decode-roster-open-row-recency-gutter-newer)))))))

(defun zettel-workspace-wire-decode-roster-open-row-space-name (value)
  "Decode VALUE as `RosterOpenRowSpaceName', a plist `(:text TEXT)'.
TEXT is the space's drawn name, never empty."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowSpaceName" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowSpaceName" object '(text))
    (zettel-workspace-wire--decoded
     "RosterOpenRowSpaceName"
     (list :text (zettel-workspace-wire--decode-required-string "RosterOpenRowSpaceName" 'text object)))))

(defun zettel-workspace-wire-decode-roster-open-row-space-repository (value)
  "Decode VALUE as `RosterOpenRowSpaceRepository', `(:key KEY :divergence D)'.
KEY is the repository's `RosterRepoKey', the identity every repository
reader in Emacs takes; D its divergence, which only the webview draws."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowSpaceRepository" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowSpaceRepository" object '(key divergence))
    (zettel-workspace-wire--decoded
     "RosterOpenRowSpaceRepository"
     (list :key (zettel-workspace-wire--decode-message
                 "RosterOpenRowSpaceRepository" 'key object
                 #'zettel-workspace-wire-decode-roster-repo-key)
           :divergence (zettel-workspace-wire--decode-message
                        "RosterOpenRowSpaceRepository" 'divergence object
                        #'zettel-workspace-wire-decode-roster-repo-divergence)))))

(defun zettel-workspace-wire--decode-space-subsection-key (message-name value)
  "Decode VALUE as MESSAGE-NAME, a space kind carrying one subsection key.
`RosterOpenRowSpaceSubsection' and `RosterOpenRowSpaceOneShots' share the
shape `(:key KEY)', KEY a `RosterSubsectionKey'.  Their `count' is
accepted and not decoded: the sidebar draws it, and nothing in Emacs reads
it."
  (let ((object (zettel-workspace-wire--object message-name value)))
    (zettel-workspace-wire--check-keys message-name object '(key count))
    (zettel-workspace-wire--decoded
     message-name
     (list :key (zettel-workspace-wire--decode-message
                 message-name 'key object #'zettel-workspace-wire-decode-roster-subsection-key)))))

(defun zettel-workspace-wire-decode-roster-open-row-space-subsection (value)
  "Decode VALUE as `RosterOpenRowSpaceSubsection', a plist `(:key KEY)'."
  (zettel-workspace-wire--decode-space-subsection-key "RosterOpenRowSpaceSubsection" value))

(defun zettel-workspace-wire-decode-roster-open-row-space-one-shots (value)
  "Decode VALUE as `RosterOpenRowSpaceOneShots', a plist `(:key KEY)'."
  (zettel-workspace-wire--decode-space-subsection-key "RosterOpenRowSpaceOneShots" value))

(defun zettel-workspace-wire-decode-roster-open-row-space-merge-queue (value)
  "Decode VALUE as `RosterOpenRowSpaceMergeQueue', the merge queue space's header.
Its fields (`key', the `running' or `paused' run, `escalation',
`count', `lastMerge') are
accepted and not decoded: the sidebar draws them, and nothing in Emacs
reads them.  The kind arm is the fact Emacs takes, so it decodes to nil,
as an empty arm does."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowSpaceMergeQueue" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowSpaceMergeQueue" object '(key running paused escalation count lastMerge))
    nil))

(defun zettel-workspace-wire-decode-roster-open-row-space (value)
  "Decode VALUE as `RosterOpenRowSpace', a plist `(:name NAME :kind ARM)'.
The header of the space an open row's workspace leads.  NAME is the
space's drawn name (`zettel-workspace-wire-decode-roster-open-row-space-name');
ARM is its kind, exactly one of `:repository', `:subsection', `:one-shots'
and `:merge-queue', never unset."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowSpace" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowSpace" object
                                 '(name repository subsection oneShots mergeQueue))
    (zettel-workspace-wire--decoded
     "RosterOpenRowSpace"
     (list :name (zettel-workspace-wire--decode-message
                  "RosterOpenRowSpace" 'name object
                  #'zettel-workspace-wire-decode-roster-open-row-space-name)
           :kind (zettel-workspace-wire--decode-oneof
                  "RosterOpenRowSpace" 'kind object
                  '((repository :repository zettel-workspace-wire-decode-roster-open-row-space-repository)
                    (subsection :subsection zettel-workspace-wire-decode-roster-open-row-space-subsection)
                    (oneShots :one-shots zettel-workspace-wire-decode-roster-open-row-space-one-shots)
                    (mergeQueue :merge-queue zettel-workspace-wire-decode-roster-open-row-space-merge-queue)))))))

;; Every arm of `RosterOpenRowFoldCover' is an empty message: the arm is the
;; row's standing under the folds.
(defun zettel-workspace-wire-decode-roster-open-row-fold-cover-uncovered (value)
  "Decode VALUE as the empty message `RosterOpenRowFoldCoverUncovered'."
  (zettel-workspace-wire--decode-empty "RosterOpenRowFoldCoverUncovered" value))

(defun zettel-workspace-wire-decode-roster-open-row-fold-cover-hidden (value)
  "Decode VALUE as the empty message `RosterOpenRowFoldCoverHidden'."
  (zettel-workspace-wire--decode-empty "RosterOpenRowFoldCoverHidden" value))

(defun zettel-workspace-wire-decode-roster-open-row-fold-cover-surfaced (value)
  "Decode VALUE as the empty message `RosterOpenRowFoldCoverSurfaced'."
  (zettel-workspace-wire--decode-empty "RosterOpenRowFoldCoverSurfaced" value))

(defun zettel-workspace-wire-decode-roster-open-row-fold-cover (value)
  "Decode VALUE as `RosterOpenRowFoldCover'.
The plist is `(:cover ARM :drawn-if-covered BOOL)'.
`:uncovered' rows no fold covers; `:hidden' rows a fold covers and hides;
`:surfaced' rows a fold covers and draws anyway.  `:drawn-if-covered' is t
when a fold covering the row would draw it anyway, whichever arm it stands in."
  (let ((object (zettel-workspace-wire--object "RosterOpenRowFoldCover" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRowFoldCover" object '(uncovered hidden surfaced drawnIfCovered))
    (zettel-workspace-wire--decoded
     "RosterOpenRowFoldCover"
     (list :cover (zettel-workspace-wire--decode-oneof
                   "RosterOpenRowFoldCover" 'cover object
                   '((uncovered :uncovered zettel-workspace-wire-decode-roster-open-row-fold-cover-uncovered)
                     (hidden :hidden zettel-workspace-wire-decode-roster-open-row-fold-cover-hidden)
                     (surfaced :surfaced zettel-workspace-wire-decode-roster-open-row-fold-cover-surfaced)))
           :drawn-if-covered (zettel-workspace-wire--decode-bool
                              "RosterOpenRowFoldCover" 'drawnIfCovered object)))))

(defun zettel-workspace-wire-decode-roster-open-row (value)
  "Decode VALUE as `RosterOpenRow'.  ITS ROW CARRIES ITS IDENTITY ALONE
(`zettel-workspace-wire-decode-roster-row-identity'): the content is the
push='s.
The plist is `(:row ROW :tab TAB :children ROWS :repository-blocks BLOCKS
:children-fold FOLD :fold-cover COVER :recency-gutter GUTTER
:fold-hides HIDES :space SPACE)'.  CHILDREN are
the row's open children of its own repository, each itself an open row, in
drawn order; BLOCKS are
its children of other repositories, one `RosterOpenRowRepositoryBlock' per
repository, drawn after CHILDREN.  FOLD is set exactly when the row has a
child of either kind, and folds them all.  COVER is the row's standing under
the folds (`zettel-workspace-wire-decode-roster-open-row-fold-cover').  GUTTER
is
the recency gutter
(`zettel-workspace-wire-decode-roster-open-row-recency-gutter'),
nil when the recency walk reaches no tab of the row soon.  HIDES is the
row's fold indicator (`zettel-workspace-wire-decode-roster-fold-hides'), nil
unless its collapsed children fold hides a workspace.  SPACE is the space
the row's workspace leads, drawn as that space's header
(`zettel-workspace-wire-decode-roster-open-row-space'), nil on an ordinary row:
EVERY SPACE IS ITS LEAD'S ROW, so the Open section is one tree of this
message."
  (let ((object (zettel-workspace-wire--object "RosterOpenRow" value)))
    (zettel-workspace-wire--check-keys "RosterOpenRow" object '(row tab children repositoryBlocks childrenFold foldCover recencyGutter foldHides space))
    (zettel-workspace-wire--decoded
     "RosterOpenRow"
     (list :row (zettel-workspace-wire--decode-message
                 "RosterOpenRow" 'row object #'zettel-workspace-wire-decode-roster-row-identity)
           :tab (zettel-workspace-wire--decode-message
                 "RosterOpenRow" 'tab object #'zettel-workspace-wire-decode-roster-open-row-tab)
           :children (zettel-workspace-wire--decode-repeated
                      "RosterOpenRow" 'children object #'zettel-workspace-wire-decode-roster-open-row)
           :repository-blocks (zettel-workspace-wire--decode-repeated
                               "RosterOpenRow" 'repositoryBlocks object
                               #'zettel-workspace-wire-decode-roster-open-row-repository-block)
           :children-fold (zettel-workspace-wire--decode-optional-message
                           "RosterOpenRow" 'childrenFold object
                           #'zettel-workspace-wire-decode-roster-open-row-children-fold)
           :fold-cover (zettel-workspace-wire--decode-message
                        "RosterOpenRow" 'foldCover object
                        #'zettel-workspace-wire-decode-roster-open-row-fold-cover)
           :recency-gutter (zettel-workspace-wire--decode-optional-message
                            "RosterOpenRow" 'recencyGutter object
                            #'zettel-workspace-wire-decode-roster-open-row-recency-gutter)
           :fold-hides (zettel-workspace-wire--decode-optional-message
                        "RosterOpenRow" 'foldHides object
                        #'zettel-workspace-wire-decode-roster-fold-hides)
           :space (zettel-workspace-wire--decode-optional-message
                   "RosterOpenRow" 'space object
                   #'zettel-workspace-wire-decode-roster-open-row-space)))))

(defun zettel-workspace-wire-roster--decode-key-number (message-name value)
  "Decode VALUE as MESSAGE-NAME, a row's key number `{number}', and return it.
The number a shown section's row takes from the number keys (B25), from 1."
  (let ((object (zettel-workspace-wire--object message-name value)))
    (zettel-workspace-wire--check-keys message-name object '(number))
    (zettel-workspace-wire--decode-uint32 message-name 'number object)))

(defun zettel-workspace-wire-decode-roster-backlog-row-key-number (value)
  "Decode VALUE as `RosterBacklogRowKeyNumber' and return its number."
  (zettel-workspace-wire-roster--decode-key-number "RosterBacklogRowKeyNumber" value))

(defun zettel-workspace-wire-decode-roster-merged-row-key-number (value)
  "Decode VALUE as `RosterMergedRowKeyNumber' and return its number."
  (zettel-workspace-wire-roster--decode-key-number "RosterMergedRowKeyNumber" value))

(defun zettel-workspace-wire-decode-roster-backlog-row (value)
  "Decode VALUE as `RosterBacklogRow', a plist `(:row ROW :key-number K)'.
ROW carries its identity alone
(`zettel-workspace-wire-decode-roster-row-identity').
A backlogged row stands alone: a move into the backlog clears the
workspace's parent, so it has no family to nest.  K is the number
`M-<number>' selects the row by while the Backlog is the section shown
(B25), nil while another section is."
  (let ((object (zettel-workspace-wire--object "RosterBacklogRow" value)))
    (zettel-workspace-wire--check-keys "RosterBacklogRow" object '(row keyNumber))
    (zettel-workspace-wire--decoded
     "RosterBacklogRow"
     (list :row (zettel-workspace-wire--decode-message
                 "RosterBacklogRow" 'row object #'zettel-workspace-wire-decode-roster-row-identity)
           :key-number (zettel-workspace-wire--decode-optional-message
                        "RosterBacklogRow" 'keyNumber object
                        #'zettel-workspace-wire-decode-roster-backlog-row-key-number)))))

(defun zettel-workspace-wire-decode-roster-backlog-rows (value)
  "Decode VALUE as `RosterBacklogRows', a plist `(:rows BACKLOG-ROWS)'."
  (zettel-workspace-wire--decode-row-list "RosterBacklogRows" value #'zettel-workspace-wire-decode-roster-backlog-row))

(defun zettel-workspace-wire-decode-roster-merged-row (value)
  "Decode VALUE as `RosterMergedRow', a plist `(:row ROW :key-number K)'.
It nests nothing.  K is the number `M-<number>' selects the row by while
Recently Merged is the section shown (B25), nil while another section is."
  (let ((object (zettel-workspace-wire--object "RosterMergedRow" value)))
    (zettel-workspace-wire--check-keys "RosterMergedRow" object '(row keyNumber))
    (zettel-workspace-wire--decoded
     "RosterMergedRow"
     (list :row (zettel-workspace-wire--decode-message
                 "RosterMergedRow" 'row object #'zettel-workspace-wire-decode-roster-row)
           :key-number (zettel-workspace-wire--decode-optional-message
                        "RosterMergedRow" 'keyNumber object
                        #'zettel-workspace-wire-decode-roster-merged-row-key-number)))))

(defun zettel-workspace-wire-decode-roster-merged-rows (value)
  "Decode VALUE as `RosterMergedRows', a plist `(:rows MERGED-ROWS)'."
  (zettel-workspace-wire--decode-row-list "RosterMergedRows" value #'zettel-workspace-wire-decode-roster-merged-row))

(defun zettel-workspace-wire-decode-roster-finished-row (value)
  "Decode VALUE as `RosterFinishedRow', a plist `(:row ROW)'.  It nests nothing."
  (let ((object (zettel-workspace-wire--object "RosterFinishedRow" value)))
    (zettel-workspace-wire--check-keys "RosterFinishedRow" object '(row))
    (zettel-workspace-wire--decoded
     "RosterFinishedRow"
     (list :row (zettel-workspace-wire--decode-message
                 "RosterFinishedRow" 'row object #'zettel-workspace-wire-decode-roster-row)))))

(defun zettel-workspace-wire-decode-roster-finished-rows (value)
  "Decode VALUE as `RosterFinishedRows', a plist `(:rows FINISHED-ROWS)'.
Every finished workspace that is not a recent merge, which no section
draws but the editor's switcher reaches."
  (zettel-workspace-wire--decode-row-list "RosterFinishedRows" value #'zettel-workspace-wire-decode-roster-finished-row))

;;;; ---- Sections ----

(defun zettel-workspace-wire-decode-roster-section-header-label (value)
  "Decode `RosterSectionHeader''s `label' field VALUE as a RosterLabel."
  (zettel-workspace-wire-decode-roster-label value))

(defun zettel-workspace-wire-decode-roster-section-header-count (value)
  "Decode `RosterSectionHeader''s `count' field VALUE as a RosterSectionCount."
  (zettel-workspace-wire-decode-roster-section-count value))

(defun zettel-workspace-wire-decode-roster-section-header (value)
  "Decode VALUE as `RosterSectionHeader', a plist `(:label :count)'.
Fold state is WEBVIEW-LOCAL and is no element of this view."
  (let ((object (zettel-workspace-wire--object "RosterSectionHeader" value)))
    (zettel-workspace-wire--check-keys "RosterSectionHeader" object '(label count))
    (zettel-workspace-wire--decoded
     "RosterSectionHeader"
     (list :label (zettel-workspace-wire--decode-message
                   "RosterSectionHeader" 'label object
                   #'zettel-workspace-wire-decode-roster-section-header-label)
           :count (zettel-workspace-wire--decode-message
                   "RosterSectionHeader" 'count object
                   #'zettel-workspace-wire-decode-roster-section-header-count)))))

(defun zettel-workspace-wire-decode-roster-repo-key-repository (value)
  "Decode `RosterRepoKey''s `repository' field VALUE as a RepositoryRef."
  (zettel-workspace-wire-decode-repository-ref value))

(defun zettel-workspace-wire-decode-roster-repo-key (value)
  "Decode VALUE as `RosterRepoKey', a plist `(:repository REF)'.
The fold key and the join key — and the echo token CreateWorkspace takes
back."
  (let ((object (zettel-workspace-wire--object "RosterRepoKey" value)))
    (zettel-workspace-wire--check-keys "RosterRepoKey" object '(repository))
    (zettel-workspace-wire--decoded
     "RosterRepoKey"
     (list :repository (zettel-workspace-wire--decode-message
                        "RosterRepoKey" 'repository object
                        #'zettel-workspace-wire-decode-roster-repo-key-repository)))))

(defun zettel-workspace-wire-decode-roster-repo-divergence-pending (value)
  "Decode VALUE as the empty message `RosterRepoDivergencePending'."
  (zettel-workspace-wire--decode-empty "RosterRepoDivergencePending" value))

(defun zettel-workspace-wire-decode-roster-repo-divergence-counted (value)
  "Decode VALUE as `RosterRepoDivergenceCounted'.
A plist `(:branch :upstream :ahead :behind)'."
  (let ((object (zettel-workspace-wire--object "RosterRepoDivergenceCounted" value)))
    (zettel-workspace-wire--check-keys "RosterRepoDivergenceCounted" object
                                 '(branch upstream ahead behind))
    (zettel-workspace-wire--decoded
     "RosterRepoDivergenceCounted"
     (list :branch (zettel-workspace-wire--decode-string
                    "RosterRepoDivergenceCounted" 'branch object)
           :upstream (zettel-workspace-wire--decode-string
                      "RosterRepoDivergenceCounted" 'upstream object)
           :ahead (zettel-workspace-wire--decode-uint32
                   "RosterRepoDivergenceCounted" 'ahead object)
           :behind (zettel-workspace-wire--decode-uint32
                    "RosterRepoDivergenceCounted" 'behind object)))))

(defun zettel-workspace-wire-decode-roster-repo-divergence-no-upstream (value)
  "Decode VALUE as `RosterRepoDivergenceNoUpstream', a plist `(:branch)'."
  (let ((object (zettel-workspace-wire--object "RosterRepoDivergenceNoUpstream" value)))
    (zettel-workspace-wire--check-keys "RosterRepoDivergenceNoUpstream" object '(branch))
    (zettel-workspace-wire--decoded
     "RosterRepoDivergenceNoUpstream"
     (list :branch (zettel-workspace-wire--decode-string
                    "RosterRepoDivergenceNoUpstream" 'branch object)))))

(defun zettel-workspace-wire-decode-roster-repo-divergence-failed (value)
  "Decode VALUE as `RosterRepoDivergenceFailed', a plist `(:reason)'."
  (let ((object (zettel-workspace-wire--object "RosterRepoDivergenceFailed" value)))
    (zettel-workspace-wire--check-keys "RosterRepoDivergenceFailed" object '(reason))
    (zettel-workspace-wire--decoded
     "RosterRepoDivergenceFailed"
     (list :reason (zettel-workspace-wire--decode-string
                    "RosterRepoDivergenceFailed" 'reason object)))))

(defun zettel-workspace-wire-decode-roster-repo-divergence (value)
  "Decode VALUE as `RosterRepoDivergence', a plist `(:state)'.
The repository's primary branch against its upstream, which the webview
draws as the section label's hover.  Emacs draws nothing from it, but the
codec refuses unknown fields, so it is decoded and validated whole.  THE
ARM IS THE MEASUREMENT'S OUTCOME, and it is never unset."
  (let ((object (zettel-workspace-wire--object "RosterRepoDivergence" value)))
    (zettel-workspace-wire--check-keys "RosterRepoDivergence" object
                                 '(pending counted noUpstream failed))
    (zettel-workspace-wire--decoded
     "RosterRepoDivergence"
     (list :state
           (zettel-workspace-wire--decode-oneof
            "RosterRepoDivergence" 'state object
            '((pending :pending zettel-workspace-wire-decode-roster-repo-divergence-pending)
              (counted :counted zettel-workspace-wire-decode-roster-repo-divergence-counted)
              (noUpstream :no-upstream zettel-workspace-wire-decode-roster-repo-divergence-no-upstream)
              (failed :failed zettel-workspace-wire-decode-roster-repo-divergence-failed)))))))

(defun zettel-workspace-wire-decode-roster-subsection-key (value)
  "Decode VALUE as `RosterSubsectionKey', a plist `(:subsection-id)'.
The ID, NOT the name: a subsection can be renamed without becoming another."
  (let ((object (zettel-workspace-wire--object "RosterSubsectionKey" value)))
    (zettel-workspace-wire--check-keys "RosterSubsectionKey" object '(subsectionId))
    (zettel-workspace-wire--decoded
     "RosterSubsectionKey"
     (list :subsection-id (zettel-workspace-wire--decode-string
                           "RosterSubsectionKey" 'subsectionId object)))))

(defun zettel-workspace-wire-decode-roster-merged-section-header (value)
  "Decode `RosterMergedSection''s `header' field VALUE.
A plist `(:label L :count C)': the Recently Merged section's header
carries its COUNT, every merged workspace of every group, since its rows
are paged on demand and the count is then the only account of the merges
not drawn."
  (zettel-workspace-wire-decode-roster-section-header value))

(defun zettel-workspace-wire-decode-roster-merged-repo-group-key (value)
  "Decode `RosterMergedRepoGroup''s `key' field VALUE as a RosterRepoKey."
  (zettel-workspace-wire-decode-roster-repo-key value))

(defun zettel-workspace-wire-decode-roster-merged-repo-group-header-label (value)
  "Decode `RosterMergedRepoGroupHeader''s `label' field VALUE."
  (zettel-workspace-wire-decode-roster-label value))

(defun zettel-workspace-wire-decode-roster-merged-repo-group-header (value)
  "Decode VALUE as `RosterMergedRepoGroupHeader', a plist `(:label L)'.
A group's header is its repository's label and nothing to toggle."
  (let ((object (zettel-workspace-wire--object "RosterMergedRepoGroupHeader" value)))
    (zettel-workspace-wire--check-keys "RosterMergedRepoGroupHeader" object '(label))
    (zettel-workspace-wire--decoded
     "RosterMergedRepoGroupHeader"
     (list :label (zettel-workspace-wire--decode-message
                   "RosterMergedRepoGroupHeader" 'label object
                   #'zettel-workspace-wire-decode-roster-merged-repo-group-header-label)))))

(defun zettel-workspace-wire-decode-roster-merged-repo-group-count (value)
  "Decode VALUE as `RosterMergedRepoGroupCount', a plist `(:merges N)'."
  (let ((object (zettel-workspace-wire--object "RosterMergedRepoGroupCount" value)))
    (zettel-workspace-wire--check-keys "RosterMergedRepoGroupCount" object '(merges))
    (zettel-workspace-wire--decoded
     "RosterMergedRepoGroupCount"
     (list :merges (zettel-workspace-wire--decode-uint32
                    "RosterMergedRepoGroupCount" 'merges object)))))

(defun zettel-workspace-wire-decode-roster-merged-repo-group-latest (value)
  "Decode VALUE as `RosterMergedRepoGroupLatest', a plist `(:merged-at-ms MS)'."
  (let ((object (zettel-workspace-wire--object "RosterMergedRepoGroupLatest" value)))
    (zettel-workspace-wire--check-keys "RosterMergedRepoGroupLatest" object '(mergedAtMs))
    (zettel-workspace-wire--decoded
     "RosterMergedRepoGroupLatest"
     (list :merged-at-ms (zettel-workspace-wire--decode-int64
                          "RosterMergedRepoGroupLatest" 'mergedAtMs object)))))

(defun zettel-workspace-wire-decode-roster-merged-repo-group-recent-merge (value)
  "Decode VALUE as `RosterMergedRepoGroupRecentMerge'.
A plist `(:merged-at-ms MS :commits N-or-nil)': COMMITS is nil when the
daemon has no count for the merge, never zero for an uncounted one."
  (let ((object (zettel-workspace-wire--object "RosterMergedRepoGroupRecentMerge" value)))
    (zettel-workspace-wire--check-keys "RosterMergedRepoGroupRecentMerge" object
                                 '(mergedAtMs commits))
    (zettel-workspace-wire--decoded
     "RosterMergedRepoGroupRecentMerge"
     (list :merged-at-ms (zettel-workspace-wire--decode-int64
                          "RosterMergedRepoGroupRecentMerge" 'mergedAtMs object)
           :commits (zettel-workspace-wire--decode-optional-uint32
                     "RosterMergedRepoGroupRecentMerge" 'commits object)))))

(defun zettel-workspace-wire-decode-roster-merged-repo-group-summary (value)
  "Decode VALUE as `RosterMergedRepoGroupSummary'.
A plist `(:count C :latest L :recent MERGES)': what a group's header says
about ALL its merges, whichever pages of its rows are loaded.  Emacs draws
none of it; it is decoded because the codec refuses unknown fields."
  (let ((object (zettel-workspace-wire--object "RosterMergedRepoGroupSummary" value)))
    (zettel-workspace-wire--check-keys "RosterMergedRepoGroupSummary" object
                                 '(count latest recent))
    (zettel-workspace-wire--decoded
     "RosterMergedRepoGroupSummary"
     (list :count (zettel-workspace-wire--decode-message
                   "RosterMergedRepoGroupSummary" 'count object
                   #'zettel-workspace-wire-decode-roster-merged-repo-group-count)
           :latest (zettel-workspace-wire--decode-message
                    "RosterMergedRepoGroupSummary" 'latest object
                    #'zettel-workspace-wire-decode-roster-merged-repo-group-latest)
           :recent (zettel-workspace-wire--decode-repeated
                    "RosterMergedRepoGroupSummary" 'recent object
                    #'zettel-workspace-wire-decode-roster-merged-repo-group-recent-merge)))))

(defun zettel-workspace-wire-decode-roster-merged-repo-group (value)
  "Decode VALUE as `RosterMergedRepoGroup'.
A plist `(:key :header :summary)'.  One repository in the Recently Merged
section: its SUMMARY, never its rows, which are paged on demand
\(`zettel-workspace-wire-decode-list-merged-workspaces-response')."
  (let ((object (zettel-workspace-wire--object "RosterMergedRepoGroup" value)))
    (zettel-workspace-wire--check-keys "RosterMergedRepoGroup" object
                                 '(key header summary))
    (zettel-workspace-wire--decoded
     "RosterMergedRepoGroup"
     (list :key (zettel-workspace-wire--decode-message
                 "RosterMergedRepoGroup" 'key object
                 #'zettel-workspace-wire-decode-roster-merged-repo-group-key)
           :header (zettel-workspace-wire--decode-message
                    "RosterMergedRepoGroup" 'header object
                    #'zettel-workspace-wire-decode-roster-merged-repo-group-header)
           :summary (zettel-workspace-wire--decode-message
                     "RosterMergedRepoGroup" 'summary object
                     #'zettel-workspace-wire-decode-roster-merged-repo-group-summary)))))

(defun zettel-workspace-wire-decode-roster-merged-section-expanded (value)
  "Decode VALUE as the empty message `RosterMergedSectionExpanded'."
  (zettel-workspace-wire--decode-empty "RosterMergedSectionExpanded" value))

(defun zettel-workspace-wire-decode-roster-merged-section-collapsed (value)
  "Decode VALUE as the empty message `RosterMergedSectionCollapsed'."
  (zettel-workspace-wire--decode-empty "RosterMergedSectionCollapsed" value))

(defun zettel-workspace-wire-decode-roster-merged-section-fold (object)
  "Decode `RosterMergedSection''s `fold' oneof from OBJECT.
THE ARM IS THE FOLD, the daemon's view state; it is never unset."
  (zettel-workspace-wire--decode-oneof
   "RosterMergedSection" 'fold object
   '((expanded :expanded zettel-workspace-wire-decode-roster-merged-section-expanded)
     (collapsed :collapsed zettel-workspace-wire-decode-roster-merged-section-collapsed))))

(defun zettel-workspace-wire-decode-roster-merged-revision (value)
  "Decode VALUE as `RosterMergedRevision', a plist `(:revision N)'.
The identity of one set of merged workspaces: only equality is read off it."
  (let ((object (zettel-workspace-wire--object "RosterMergedRevision" value)))
    (zettel-workspace-wire--check-keys "RosterMergedRevision" object '(revision))
    (zettel-workspace-wire--decoded
     "RosterMergedRevision"
     (list :revision (zettel-workspace-wire--decode-uint64
                      "RosterMergedRevision" 'revision object)))))

(defun zettel-workspace-wire-decode-roster-merged-key-target (value)
  "Decode VALUE as `RosterMergedKeyTarget', `(:number N :workspace REF)'.
The merged workspace `M-N' selects while Recently Merged is shown (B25)."
  (let ((object (zettel-workspace-wire--object "RosterMergedKeyTarget" value)))
    (zettel-workspace-wire--check-keys "RosterMergedKeyTarget" object '(number workspace))
    (zettel-workspace-wire--decoded
     "RosterMergedKeyTarget"
     (list :number (zettel-workspace-wire--decode-uint32 "RosterMergedKeyTarget" 'number object)
           :workspace (zettel-workspace-wire--decode-message
                       "RosterMergedKeyTarget" 'workspace object
                       #'zettel-workspace-wire-decode-workspace-ref)))))

(defun zettel-workspace-wire-decode-roster-merged-section (value)
  "Decode VALUE as `RosterMergedSection', the RECENTLY MERGED stream.
A plist `(:header :groups :merged-revision :key-targets :fold)'.
The Recently Merged section has no key of its own — the roster carries
exactly one.  It holds one `RosterMergedRepoGroup' per repository with
a recent merge.  KEY-TARGETS are the number keys=' merged workspaces
while the section is shown
(`zettel-workspace-wire-decode-roster-merged-key-target'),
nil while another is: the rows are paged, so the push states them."
  (let ((object (zettel-workspace-wire--object "RosterMergedSection" value)))
    (zettel-workspace-wire--check-keys "RosterMergedSection" object
                                 '(header groups mergedRevision keyTargets expanded collapsed fitted sized))
    (zettel-workspace-wire--decoded
     "RosterMergedSection"
     (list :header (zettel-workspace-wire--decode-message
                    "RosterMergedSection" 'header object
                    #'zettel-workspace-wire-decode-roster-merged-section-header)
           :groups (zettel-workspace-wire--decode-repeated
                    "RosterMergedSection" 'groups object
                    #'zettel-workspace-wire-decode-roster-merged-repo-group)
           :merged-revision (zettel-workspace-wire--decode-message
                             "RosterMergedSection" 'mergedRevision object
                             #'zettel-workspace-wire-decode-roster-merged-revision)
           :key-targets (zettel-workspace-wire--decode-repeated
                         "RosterMergedSection" 'keyTargets object
                         #'zettel-workspace-wire-decode-roster-merged-key-target)
           :fold (zettel-workspace-wire-decode-roster-merged-section-fold object)))))

;;;; ---- The backlog ----

(defun zettel-workspace-wire-decode-roster-backlog-section-header (value)
  "Decode `RosterBacklogSection''s `header' field VALUE."
  (zettel-workspace-wire-decode-roster-section-header value))

(defun zettel-workspace-wire-decode-roster-backlog-section-expanded (value)
  "Decode VALUE as the empty message `RosterBacklogSectionExpanded'."
  (zettel-workspace-wire--decode-empty "RosterBacklogSectionExpanded" value))

(defun zettel-workspace-wire-decode-roster-backlog-section-collapsed (value)
  "Decode VALUE as the empty message `RosterBacklogSectionCollapsed'."
  (zettel-workspace-wire--decode-empty "RosterBacklogSectionCollapsed" value))

(defun zettel-workspace-wire-decode-roster-backlog-section-fold (object)
  "Decode `RosterBacklogSection''s `fold' oneof from OBJECT.
THE ARM IS THE FOLD, the daemon's view state; it is never unset.  It folds
sidebar rows only: a backlogged workspace is off the tab bar either way."
  (zettel-workspace-wire--decode-oneof
   "RosterBacklogSection" 'fold object
   '((expanded :expanded zettel-workspace-wire-decode-roster-backlog-section-expanded)
     (collapsed :collapsed zettel-workspace-wire-decode-roster-backlog-section-collapsed))))

(defun zettel-workspace-wire-decode-roster-backlog-section (value)
  "Decode VALUE as `RosterBacklogSection', a plist `(:header :backlog-rows :fold)'.
It has no key of its own — the roster carries exactly one — so a `key' on
the wire is an unknown field.  Its `spaces', the same rows grouped by
repository and space, is accepted and not decoded: the sidebar draws it,
and Emacs reads the flat `backlogRows', which hold the same rows in the
same order."
  (let ((object (zettel-workspace-wire--object "RosterBacklogSection" value)))
    (zettel-workspace-wire--check-keys "RosterBacklogSection" object
                                 '(header backlogRows spaces expanded collapsed fitted sized))
    (zettel-workspace-wire--decoded
     "RosterBacklogSection"
     (list :header (zettel-workspace-wire--decode-message
                    "RosterBacklogSection" 'header object
                    #'zettel-workspace-wire-decode-roster-backlog-section-header)
           :backlog-rows (zettel-workspace-wire--decode-message
                         "RosterBacklogSection" 'backlogRows object
                         #'zettel-workspace-wire-decode-roster-backlog-rows)
           :fold (zettel-workspace-wire-decode-roster-backlog-section-fold object)))))

;;;; ---- The open-workspaces section ----

(defun zettel-workspace-wire-decode-roster-open-section-label (value)
  "Decode `RosterOpenSection''s `label' field VALUE."
  (zettel-workspace-wire-decode-roster-label value))

(defun zettel-workspace-wire-decode-roster-open-section-expanded (value)
  "Decode VALUE as the empty message `RosterOpenSectionExpanded'."
  (zettel-workspace-wire--decode-empty "RosterOpenSectionExpanded" value))

(defun zettel-workspace-wire-decode-roster-open-section-collapsed (value)
  "Decode VALUE as the empty message `RosterOpenSectionCollapsed'."
  (zettel-workspace-wire--decode-empty "RosterOpenSectionCollapsed" value))

(defun zettel-workspace-wire-decode-roster-open-section (value)
  "Decode VALUE as `RosterOpenSection'.
The result is a plist `(:label :fold)'.
The heading over the repositories' spaces; its fold folds sidebar rows
only, so the tab bar reads nothing off it.  It is decoded because the
codec refuses unknown fields."
  (let ((object (zettel-workspace-wire--object "RosterOpenSection" value)))
    (zettel-workspace-wire--check-keys "RosterOpenSection" object
                                 '(label expanded collapsed))
    (zettel-workspace-wire--decoded
     "RosterOpenSection"
     (list :label (zettel-workspace-wire--decode-message
                   "RosterOpenSection" 'label object
                   #'zettel-workspace-wire-decode-roster-open-section-label)
           :fold (zettel-workspace-wire--decode-oneof
                  "RosterOpenSection" 'fold object
                  '((expanded :expanded zettel-workspace-wire-decode-roster-open-section-expanded)
                    (collapsed :collapsed zettel-workspace-wire-decode-roster-open-section-collapsed)))))))

;;;; ---- The views and the roster ----

(defun zettel-workspace-wire-decode-roster-repository-view-space (value)
  "Decode one element of `RosterRepositoryView''s repeated `spaces'.
VALUE is an open row that MUST lead a repository's space: the view holds
one row per repository, the repository's lead, and every other space is a
row beneath one.  A top-level row with no space, or with a space of another
kind, is a breach."
  (let* ((open (zettel-workspace-wire-decode-roster-open-row value))
         (kind (plist-get (plist-get open :space) :kind)))
    (unless (eq (plist-get kind :arm) :repository)
      (zettel-workspace-wire--fail "RosterRepositoryView" 'spaces
                             (format "a top-level row leads no repository's space (its space kind is %S)"
                                     (plist-get kind :arm))))
    open))

(defun zettel-workspace-wire-decode-roster-repository-view (value)
  "Decode VALUE as `RosterRepositoryView', `(:spaces LIST :open-count C)'.
The rail's one grouping: the open workspaces, one SPACE per repository,
each the repository's lead row (`RosterOpenRow' with a repository space),
its members its children.  THE WHOLE OPEN SECTION IS THIS ONE TREE.
Order is the resolver's; clients do not re-sort."
  (let ((object (zettel-workspace-wire--object "RosterRepositoryView" value)))
    (zettel-workspace-wire--check-keys "RosterRepositoryView" object '(spaces openCount))
    (zettel-workspace-wire--decoded
     "RosterRepositoryView"
     (list :spaces (zettel-workspace-wire--decode-repeated
                    "RosterRepositoryView" 'spaces object
                    #'zettel-workspace-wire-decode-roster-repository-view-space)
           :open-count (zettel-workspace-wire--decode-message
                        "RosterRepositoryView" 'openCount object
                        #'zettel-workspace-wire-decode-roster-open-count)))))

(defun zettel-workspace-wire-decode-roster-current-workspace-workspace (value)
  "Decode `RosterCurrentWorkspace''s `workspace' field VALUE."
  (zettel-workspace-wire-decode-workspace-ref value))

(defun zettel-workspace-wire-decode-roster-current-workspace (value)
  "Decode VALUE as `RosterCurrentWorkspace'.
The plist is `(:workspace REF :selection-id ID :switch-started-at-ms MS
:departure-landing LANDING)'.
REF is compared against a row's workspace by IDENTITY, never against a
display name, which is not unique.  ID (\"\" when unset) and MS (nil when
unset) key and time the sidebar's paint of the selection; Emacs reads
neither, and they are decoded because the codec refuses unknown fields.
LANDING is the workspace a close of REF lands the user on, nil when no
other tab is drawn (`zettel-workspace--teardown-landing-target')."
  (let ((object (zettel-workspace-wire--object "RosterCurrentWorkspace" value)))
    (zettel-workspace-wire--check-keys "RosterCurrentWorkspace" object
                                 '(workspace selectionId switchStartedAtMs departureLanding))
    (zettel-workspace-wire--decoded
     "RosterCurrentWorkspace"
     (list :workspace (zettel-workspace-wire--decode-message
                       "RosterCurrentWorkspace" 'workspace object
                       #'zettel-workspace-wire-decode-roster-current-workspace-workspace)
           :selection-id (zettel-workspace-wire--decode-string
                          "RosterCurrentWorkspace" 'selectionId object)
           :switch-started-at-ms (zettel-workspace-wire--decode-optional-int64
                                  "RosterCurrentWorkspace" 'switchStartedAtMs object)
           :departure-landing (zettel-workspace-wire--decode-optional-message
                               "RosterCurrentWorkspace" 'departureLanding object
                               #'zettel-workspace-wire-decode-workspace-ref)))))

(defun zettel-workspace-wire-decode-roster-version (value)
  "Decode VALUE as `RosterVersion', a plist `(:text :released-at)'.
The Zettel release the webview draws in the rail's header; the tab
bar reads nothing off it.  `released-at' is the release's date as the
RFC 3339 string protobuf's JSON mapping gives a Timestamp.  Decoded
because the codec refuses unknown fields."
  (let ((object (zettel-workspace-wire--object "RosterVersion" value)))
    (zettel-workspace-wire--check-keys "RosterVersion" object '(text releasedAt))
    (zettel-workspace-wire--decoded
     "RosterVersion"
     (list :text (zettel-workspace-wire--decode-string "RosterVersion" 'text object)
           :released-at (zettel-workspace-wire--decode-optional-string
                         "RosterVersion" 'releasedAt object)))))

(defun zettel-workspace-wire-decode-workspace-roster-repository (value)
  "Decode `WorkspaceRoster''s `repository' field VALUE."
  (zettel-workspace-wire-decode-roster-repository-view value))

(defun zettel-workspace-wire-decode-workspace-roster-backlog (value)
  "Decode `WorkspaceRoster''s `backlog' field VALUE."
  (zettel-workspace-wire-decode-roster-backlog-section value))

(defun zettel-workspace-wire-decode-workspace-roster-open (value)
  "Decode `WorkspaceRoster''s `open' field VALUE."
  (zettel-workspace-wire-decode-roster-open-section value))


;;;; ---- The sidebar's apps: the switcher and the thread section ----
;;
;; Emacs draws neither (the webapp's rail does), but it reads both: the
;; thread section is where Emacs learns the threads it opens workspaces for
;; and picks among (threads.el), and the switcher is decoded whole so a
;; roster carrying it is a roster this codec reads.

(defun zettel-workspace-wire-decode-roster-text (message-name value)
  "Decode VALUE as MESSAGE-NAME, a message whose one field is `text'."
  (let ((object (zettel-workspace-wire--object message-name value)))
    (zettel-workspace-wire--check-keys message-name object '(text))
    (zettel-workspace-wire--decode-string message-name 'text object)))

(defun zettel-workspace-wire-decode-sidebar-app (value)
  "Decode VALUE as `SidebarApp', the arm keyword `:workspaces' or `:chat'."
  (let ((object (zettel-workspace-wire--object "SidebarApp" value)))
    (zettel-workspace-wire--check-keys "SidebarApp" object '(workspaces chat))
    (plist-get
     (zettel-workspace-wire--decode-oneof
      "SidebarApp" 'app object
      '((workspaces :workspaces zettel-workspace-wire-decode-sidebar-app-workspaces)
        (chat :chat zettel-workspace-wire-decode-sidebar-app-chat)))
     :arm)))

(defun zettel-workspace-wire-decode-sidebar-app-workspaces (value)
  "Decode VALUE as the empty `SidebarAppWorkspaces'."
  (zettel-workspace-wire--decode-empty "SidebarAppWorkspaces" value))

(defun zettel-workspace-wire-decode-sidebar-app-chat (value)
  "Decode VALUE as the empty `SidebarAppChat'."
  (zettel-workspace-wire--decode-empty "SidebarAppChat" value))

(defun zettel-workspace-wire-decode-roster-app-switcher-title (value)
  "Decode `RosterAppSwitcher''s `title' field VALUE as its text."
  (zettel-workspace-wire-decode-roster-text "RosterAppSwitcherTitle" value))

(defun zettel-workspace-wire-decode-roster-app-switcher-option-label (value)
  "Decode `RosterAppSwitcherOption''s `label' field VALUE as its text."
  (zettel-workspace-wire-decode-roster-text "RosterAppSwitcherOptionLabel" value))


(defun zettel-workspace-wire-decode-roster-app-switcher-option-shown (value)
  "Decode VALUE as the empty `RosterAppSwitcherOptionShown' and return t."
  (zettel-workspace-wire--decode-empty "RosterAppSwitcherOptionShown" value)
  t)

(defun zettel-workspace-wire-decode-roster-app-switcher-option (value)
  "Decode VALUE as `RosterAppSwitcherOption', `(:label :app :shown)'."
  (let ((object (zettel-workspace-wire--object "RosterAppSwitcherOption" value)))
    (zettel-workspace-wire--check-keys "RosterAppSwitcherOption" object '(label app shown))
    (zettel-workspace-wire--decoded
     "RosterAppSwitcherOption"
     (list :label (zettel-workspace-wire--decode-message
                   "RosterAppSwitcherOption" 'label object
                   #'zettel-workspace-wire-decode-roster-app-switcher-option-label)
           :app (zettel-workspace-wire--decode-message
                 "RosterAppSwitcherOption" 'app object #'zettel-workspace-wire-decode-sidebar-app)
           :shown (zettel-workspace-wire--decode-optional-message
                   "RosterAppSwitcherOption" 'shown object
                   #'zettel-workspace-wire-decode-roster-app-switcher-option-shown)))))

(defun zettel-workspace-wire-decode-roster-app-switcher (value)
  "Decode VALUE as `RosterAppSwitcher', `(:title :shown :options)'.
SHOWN is the app keyword the rail shows, which follows the selection."
  (let ((object (zettel-workspace-wire--object "RosterAppSwitcher" value)))
    (zettel-workspace-wire--check-keys "RosterAppSwitcher" object '(title shown options))
    (zettel-workspace-wire--decoded
     "RosterAppSwitcher"
     (list :title (zettel-workspace-wire--decode-message
                   "RosterAppSwitcher" 'title object
                   #'zettel-workspace-wire-decode-roster-app-switcher-title)
           :shown (zettel-workspace-wire--decode-message
                   "RosterAppSwitcher" 'shown object #'zettel-workspace-wire-decode-sidebar-app)
           :options (zettel-workspace-wire--decode-repeated
                     "RosterAppSwitcher" 'options object
                     #'zettel-workspace-wire-decode-roster-app-switcher-option)))))

;;;; ---- The section heading's menu ----
;;
;; Open, Recently Merged and Backlog are mutually exclusive under one
;; heading (A6); Emacs draws no rail, but its number keys select the rows of
;; the section shown (B25), so the shown arm is read, and the options are
;; decoded whole so a roster carrying them is a roster this codec reads.

(defun zettel-workspace-wire-decode-roster-shown-section-open (value)
  "Decode VALUE as the empty `RosterShownSectionOpen'."
  (zettel-workspace-wire--decode-empty "RosterShownSectionOpen" value))

(defun zettel-workspace-wire-decode-roster-shown-section-recently-merged (value)
  "Decode VALUE as the empty `RosterShownSectionRecentlyMerged'."
  (zettel-workspace-wire--decode-empty "RosterShownSectionRecentlyMerged" value))

(defun zettel-workspace-wire-decode-roster-shown-section-backlog (value)
  "Decode VALUE as the empty `RosterShownSectionBacklog'."
  (zettel-workspace-wire--decode-empty "RosterShownSectionBacklog" value))

(defun zettel-workspace-wire-decode-roster-shown-section (value)
  "Decode VALUE as `RosterShownSection', the arm keyword of the section shown.
One of `:open', `:recently-merged' or `:backlog'.  THE ARM IS THE SECTION:
unset is malformed, and an arm this codec does not know is an unknown
field."
  (plist-get
   (zettel-workspace-wire--decode-oneof-message
    "RosterShownSection" 'section value
    '((open :open zettel-workspace-wire-decode-roster-shown-section-open)
      (recentlyMerged :recently-merged zettel-workspace-wire-decode-roster-shown-section-recently-merged)
      (backlog :backlog zettel-workspace-wire-decode-roster-shown-section-backlog)))
   :arm))

(defun zettel-workspace-wire-decode-roster-section-menu-option-label (value)
  "Decode `RosterSectionMenuOption''s `label' field VALUE as its text."
  (zettel-workspace-wire-decode-roster-text "RosterSectionMenuOptionLabel" value))

(defun zettel-workspace-wire-decode-roster-section-menu-option-shown (value)
  "Decode VALUE as the empty `RosterSectionMenuOptionShown' and return t."
  (zettel-workspace-wire--decode-empty "RosterSectionMenuOptionShown" value)
  t)

(defun zettel-workspace-wire-decode-roster-section-menu-option (value)
  "Decode VALUE as `RosterSectionMenuOption', `(:label :section :shown)'.
SECTION is the option's section keyword; SHOWN is t on the option drawn
with the check mark, the section shown, and nil on the other two."
  (let ((object (zettel-workspace-wire--object "RosterSectionMenuOption" value)))
    (zettel-workspace-wire--check-keys "RosterSectionMenuOption" object '(label section shown))
    (zettel-workspace-wire--decoded
     "RosterSectionMenuOption"
     (list :label (zettel-workspace-wire--decode-message
                   "RosterSectionMenuOption" 'label object
                   #'zettel-workspace-wire-decode-roster-section-menu-option-label)
           :section (zettel-workspace-wire--decode-message
                     "RosterSectionMenuOption" 'section object
                     #'zettel-workspace-wire-decode-roster-shown-section)
           :shown (zettel-workspace-wire--decode-optional-message
                   "RosterSectionMenuOption" 'shown object
                   #'zettel-workspace-wire-decode-roster-section-menu-option-shown)))))

(defun zettel-workspace-wire-decode-roster-section-menu (value)
  "Decode VALUE as `RosterSectionMenu', `(:shown SECTION :options OPTIONS)'.
SECTION is the shown section's keyword
(`zettel-workspace-wire-decode-roster-shown-section'), the one
`zettel-workspace-roster-shown-section' answers."
  (let ((object (zettel-workspace-wire--object "RosterSectionMenu" value)))
    (zettel-workspace-wire--check-keys "RosterSectionMenu" object '(shown options))
    (zettel-workspace-wire--decoded
     "RosterSectionMenu"
     (list :shown (zettel-workspace-wire--decode-message
                   "RosterSectionMenu" 'shown object
                   #'zettel-workspace-wire-decode-roster-shown-section)
           :options (zettel-workspace-wire--decode-repeated
                     "RosterSectionMenu" 'options object
                     #'zettel-workspace-wire-decode-roster-section-menu-option)))))

(defun zettel-workspace-wire-decode-roster-thread-new-button (value)
  "Decode VALUE as `RosterThreadNewButton', its label."
  (let ((object (zettel-workspace-wire--object "RosterThreadNewButton" value)))
    (zettel-workspace-wire--check-keys "RosterThreadNewButton" object '(label))
    (zettel-workspace-wire--decode-string "RosterThreadNewButton" 'label object)))

(defun zettel-workspace-wire-decode-roster-thread-name (value)
  "Decode `RosterThreadRow''s `name' field VALUE as its text."
  (zettel-workspace-wire-decode-roster-text "RosterThreadName" value))

(defun zettel-workspace-wire-decode-roster-thread-summary (value)
  "Decode `RosterThreadRow''s `summary' field VALUE as its text."
  (zettel-workspace-wire-decode-roster-text "RosterThreadSummary" value))

(defun zettel-workspace-wire-decode-roster-thread-current (value)
  "Decode VALUE as the empty `RosterThreadCurrent' and return t."
  (zettel-workspace-wire--decode-empty "RosterThreadCurrent" value)
  t)

(defun zettel-workspace-wire-decode-roster-thread-open (value)
  "Decode VALUE as the empty `RosterThreadOpen'."
  (zettel-workspace-wire--decode-empty "RosterThreadOpen" value))

(defun zettel-workspace-wire-decode-roster-thread-archived (value)
  "Decode VALUE as the empty `RosterThreadArchived'."
  (zettel-workspace-wire--decode-empty "RosterThreadArchived" value))

(defun zettel-workspace-wire-decode-roster-thread-standing (value)
  "Decode VALUE as `RosterThreadStanding', `(:arm :open|:archived :value nil)'.
THE ARM IS THE STANDING, so an unset one is a contract breach."
  (let ((object (zettel-workspace-wire--object "RosterThreadStanding" value)))
    (zettel-workspace-wire--check-keys "RosterThreadStanding" object '(open archived))
    (zettel-workspace-wire--decoded
     "RosterThreadStanding"
     (zettel-workspace-wire--decode-oneof
      "RosterThreadStanding" 'standing object
      '((open :open zettel-workspace-wire-decode-roster-thread-open)
        (archived :archived zettel-workspace-wire-decode-roster-thread-archived))))))

;;;; ---- A thread's outline ----
;;
;; The webapp's rail draws it; Emacs reads it whole, so a roster carrying it
;; is a roster this codec reads.

(defun zettel-workspace-wire-decode-learn-node-id (value)
  "Decode VALUE as `learn.v1.NodeId', the node's id string."
  (let ((object (zettel-workspace-wire--object "NodeId" value)))
    (zettel-workspace-wire--check-keys "NodeId" object '(id))
    (zettel-workspace-wire--decode-string "NodeId" 'id object)))

(defun zettel-workspace-wire-decode-roster-thread-outline-label (value)
  "Decode VALUE as `RosterThreadOutlineLabel', `(:text S :question Q)'.
TEXT is what a row draws (the question's abbreviation, or the question
while it has none); QUESTION is the question whole."
  (let ((object (zettel-workspace-wire--object "RosterThreadOutlineLabel" value)))
    (zettel-workspace-wire--check-keys "RosterThreadOutlineLabel" object '(text question))
    (list :text (zettel-workspace-wire--decode-string "RosterThreadOutlineLabel" 'text object)
          :question (zettel-workspace-wire--decode-string "RosterThreadOutlineLabel" 'question object))))

(defun zettel-workspace-wire-decode-roster-thread-outline-crumb (value)
  "Decode VALUE as `RosterThreadOutlineCrumb', `(:node ID :label L)'.
LABEL is a decoded `RosterThreadOutlineLabel'."
  (let ((object (zettel-workspace-wire--object "RosterThreadOutlineCrumb" value)))
    (zettel-workspace-wire--check-keys "RosterThreadOutlineCrumb" object '(node label))
    (list :node (zettel-workspace-wire--decode-message
                 "RosterThreadOutlineCrumb" 'node object #'zettel-workspace-wire-decode-learn-node-id)
          :label (zettel-workspace-wire--decode-message
                  "RosterThreadOutlineCrumb" 'label object
                  #'zettel-workspace-wire-decode-roster-thread-outline-label))))

(defun zettel-workspace-wire-decode-roster-thread-outline-breadcrumb-whole (value)
  "Decode VALUE as `RosterThreadOutlineBreadcrumbWhole', its crumbs."
  (let ((object (zettel-workspace-wire--object "RosterThreadOutlineBreadcrumbWhole" value)))
    (zettel-workspace-wire--check-keys "RosterThreadOutlineBreadcrumbWhole" object '(crumbs))
    (zettel-workspace-wire--decode-repeated "RosterThreadOutlineBreadcrumbWhole" 'crumbs object
                                      #'zettel-workspace-wire-decode-roster-thread-outline-crumb)))

(defun zettel-workspace-wire-decode-roster-thread-outline-breadcrumb-elided (value)
  "Decode VALUE as `RosterThreadOutlineBreadcrumbElided'.
The result is `(:first C :omitted N :last C)'."
  (let ((object (zettel-workspace-wire--object "RosterThreadOutlineBreadcrumbElided" value)))
    (zettel-workspace-wire--check-keys "RosterThreadOutlineBreadcrumbElided" object '(first omitted last))
    (list :first (zettel-workspace-wire--decode-message
                  "RosterThreadOutlineBreadcrumbElided" 'first object
                  #'zettel-workspace-wire-decode-roster-thread-outline-crumb)
          :omitted (zettel-workspace-wire--decode-uint32 "RosterThreadOutlineBreadcrumbElided" 'omitted object)
          :last (zettel-workspace-wire--decode-message
                 "RosterThreadOutlineBreadcrumbElided" 'last object
                 #'zettel-workspace-wire-decode-roster-thread-outline-crumb))))

(defconst zettel-workspace-wire-roster-thread-outline-breadcrumb-arms
  '((whole :whole zettel-workspace-wire-decode-roster-thread-outline-breadcrumb-whole)
    (elided :elided zettel-workspace-wire-decode-roster-thread-outline-breadcrumb-elided))
  "`RosterThreadOutlineBreadcrumb.extent''s arms: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun zettel-workspace-wire-decode-roster-thread-outline-breadcrumb (value)
  "Decode VALUE as `RosterThreadOutlineBreadcrumb', its extent oneof."
  (zettel-workspace-wire--decode-oneof-message "RosterThreadOutlineBreadcrumb" 'extent value
                                         zettel-workspace-wire-roster-thread-outline-breadcrumb-arms))

(defun zettel-workspace-wire-decode-roster-thread-outline-folded (value)
  "Decode VALUE as `RosterThreadOutlineFolded', the folded runs' count."
  (let ((object (zettel-workspace-wire--object "RosterThreadOutlineFolded" value)))
    (zettel-workspace-wire--check-keys "RosterThreadOutlineFolded" object '(runs))
    (zettel-workspace-wire--decode-uint32 "RosterThreadOutlineFolded" 'runs object)))

(defconst zettel-workspace-wire-roster-thread-outline-place-arms
  '((off :off (lambda (v) (zettel-workspace-wire--decode-empty "RosterThreadOutlineOff" v)))
    (onPath :on-path (lambda (v) (zettel-workspace-wire--decode-empty "RosterThreadOutlineOnPath" v)))
    (shown :shown (lambda (v) (zettel-workspace-wire--decode-empty "RosterThreadOutlineShown" v))))
  "`RosterThreadOutlinePlace.place''s arms: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun zettel-workspace-wire-decode-roster-thread-outline-place (value)
  "Decode VALUE as `RosterThreadOutlinePlace', its place arm's keyword."
  (plist-get (zettel-workspace-wire--decode-oneof-message "RosterThreadOutlinePlace" 'place value
                                                    zettel-workspace-wire-roster-thread-outline-place-arms)
             :arm))

(defun zettel-workspace-wire-decode-roster-thread-outline-row (value)
  "Decode VALUE as `RosterThreadOutlineRow',
`(:node ID :label L :depth N :turns N :folded N :place P)', LABEL a
decoded `RosterThreadOutlineLabel', FOLDED nil when nothing folds below
the row."
  (let ((object (zettel-workspace-wire--object "RosterThreadOutlineRow" value)))
    (zettel-workspace-wire--check-keys "RosterThreadOutlineRow" object '(node label depth turns folded place))
    (list :node (zettel-workspace-wire--decode-message
                 "RosterThreadOutlineRow" 'node object #'zettel-workspace-wire-decode-learn-node-id)
          :label (zettel-workspace-wire--decode-message
                  "RosterThreadOutlineRow" 'label object #'zettel-workspace-wire-decode-roster-thread-outline-label)
          :depth (zettel-workspace-wire--decode-uint32 "RosterThreadOutlineRow" 'depth object)
          :turns (zettel-workspace-wire--decode-uint32 "RosterThreadOutlineRow" 'turns object)
          :folded (zettel-workspace-wire--decode-optional-message
                   "RosterThreadOutlineRow" 'folded object #'zettel-workspace-wire-decode-roster-thread-outline-folded)
          :place (zettel-workspace-wire--decode-message
                  "RosterThreadOutlineRow" 'place object #'zettel-workspace-wire-decode-roster-thread-outline-place))))

(defun zettel-workspace-wire-decode-roster-thread-outline (value)
  "Decode VALUE as `RosterThreadOutline', `(:breadcrumb B :rows ROWS)'."
  (let ((object (zettel-workspace-wire--object "RosterThreadOutline" value)))
    (zettel-workspace-wire--check-keys "RosterThreadOutline" object '(breadcrumb rows))
    (list :breadcrumb (zettel-workspace-wire--decode-optional-message
                       "RosterThreadOutline" 'breadcrumb object
                       #'zettel-workspace-wire-decode-roster-thread-outline-breadcrumb)
          :rows (zettel-workspace-wire--decode-repeated "RosterThreadOutline" 'rows object
                                                  #'zettel-workspace-wire-decode-roster-thread-outline-row))))

(defun zettel-workspace-wire-decode-roster-thread-row (value)
  "Decode VALUE as `RosterThreadRow',
`(:thread REF :name :summary :current :standing S :outline O :visibility V
:last-interacted LI)'.
SUMMARY is nil when none is set; CURRENT is t on the selected thread;
VISIBILITY is `zettel-workspace-wire-decode-roster-row-visibility''s,
`:selected'
only on the thread that is the selection;
STANDING is `zettel-workspace-wire-decode-roster-thread-standing''s; OUTLINE is
nil on every row but the current thread's.  LAST-INTERACTED is
`(:at-ms MS)', the thread='s interaction recency, or nil when the user
never interacted with it."
  (let ((object (zettel-workspace-wire--object "RosterThreadRow" value)))
    (zettel-workspace-wire--check-keys "RosterThreadRow" object '(thread name summary current standing outline visibility lastInteracted))
    (zettel-workspace-wire--decoded
     "RosterThreadRow"
     (list :thread (zettel-workspace-wire--decode-message
                    "RosterThreadRow" 'thread object #'zettel-workspace-wire-decode-workspace-ref)
           :name (zettel-workspace-wire--decode-message
                  "RosterThreadRow" 'name object #'zettel-workspace-wire-decode-roster-thread-name)
           :summary (zettel-workspace-wire--decode-optional-message
                     "RosterThreadRow" 'summary object
                     #'zettel-workspace-wire-decode-roster-thread-summary)
           :current (zettel-workspace-wire--decode-optional-message
                     "RosterThreadRow" 'current object
                     #'zettel-workspace-wire-decode-roster-thread-current)
           :standing (zettel-workspace-wire--decode-message
                      "RosterThreadRow" 'standing object
                      #'zettel-workspace-wire-decode-roster-thread-standing)
           :outline (zettel-workspace-wire--decode-optional-message
                     "RosterThreadRow" 'outline object
                     #'zettel-workspace-wire-decode-roster-thread-outline)
           :visibility (zettel-workspace-wire--decode-message
                        "RosterThreadRow" 'visibility object
                        #'zettel-workspace-wire-decode-roster-row-visibility)
           :last-interacted (zettel-workspace-wire--decode-optional-message
                             "RosterThreadRow" 'lastInteracted object
                             #'zettel-workspace-wire-decode-roster-thread-last-interacted)))))

(defun zettel-workspace-wire-decode-roster-thread-last-interacted (value)
  "Decode VALUE as `RosterThreadLastInteracted', a plist `(:at-ms)'.
A thread row\='s own copy of the interaction recency
\(`zettel-workspace-wire-decode-roster-row-last-interacted')."
  (zettel-workspace-wire-roster--decode-instant "RosterThreadLastInteracted" value))

(defun zettel-workspace-wire-decode-roster-thread-section (value)
  "Decode VALUE as `RosterThreadSection', `(:new-thread LABEL :rows ROWS)'.
ROWS are every open thread and then every archived one, each the one last
interacted with first."
  (let ((object (zettel-workspace-wire--object "RosterThreadSection" value)))
    (zettel-workspace-wire--check-keys "RosterThreadSection" object '(newThread rows))
    (zettel-workspace-wire--decoded
     "RosterThreadSection"
     (list :new-thread (zettel-workspace-wire--decode-message
                        "RosterThreadSection" 'newThread object
                        #'zettel-workspace-wire-decode-roster-thread-new-button)
           :rows (zettel-workspace-wire--decode-repeated
                  "RosterThreadSection" 'rows object
                  #'zettel-workspace-wire-decode-roster-thread-row)))))

(defun zettel-workspace-wire-decode-workspace-roster-current (value)
  "Decode `WorkspaceRoster''s optional `current' field VALUE."
  (zettel-workspace-wire-decode-roster-current-workspace value))

(defun zettel-workspace-wire-decode-workspace-roster-version (value)
  "Decode `WorkspaceRoster''s optional `version' field VALUE."
  (zettel-workspace-wire-decode-roster-version value))

(defun zettel-workspace-wire-decode-roster-cold-gate (value)
  "Decode VALUE as `RosterColdGate'.
Returns `(:workspace REF :row ID)'.  THE CARD IS THE WEBHOST\='S TO DRAW
\(webapp/src/host/gate.ts): Emacs hides the input from the host view\='s
gate, never from this one, so the card is checked to be a message and not
read further."
  (let ((object (zettel-workspace-wire--object "RosterColdGate" value)))
    (zettel-workspace-wire--check-keys "RosterColdGate" object '(workspace row gate))
    (zettel-workspace-wire--decode-message "RosterColdGate" 'gate object
                                     (lambda (gate) (zettel-workspace-wire--object "RosterColdGate.gate" gate)))
    (zettel-workspace-wire--decoded
     "RosterColdGate"
     (list :workspace (zettel-workspace-wire--decode-message
                       "RosterColdGate" 'workspace object
                       #'zettel-workspace-wire-decode-workspace-ref)
           :row (zettel-workspace-wire--decode-message
                 "RosterColdGate" 'row object
                 #'zettel-workspace-wire-decode-feed-id)))))

(defun zettel-workspace-wire-decode-workspace-roster (value)
  "Decode VALUE as `WorkspaceRoster', the WORKSPACES stream's snapshot.
Returns `(:repository V :open O :backlog H :current C-or-nil
:version V-or-nil :app-switcher A :section-menu S :threads T
:cold-gates G)'.  THERE IS
NO TAB BAR MESSAGE: the Open section's rows are the tab bar, each stating
its own tab.  The retired `recently_merged', `merge_queue', `closed' and
`revision' are streams (or the push's revision) of their own
\(`zettel-workspace-wire-decode-roster-push'), so each is an unknown field here."
  (let ((object (zettel-workspace-wire--object "WorkspaceRoster" value)))
    (zettel-workspace-wire--check-keys
     "WorkspaceRoster" object
     '(repository open backlog current version appSwitcher sectionMenu threads coldGates))
    (zettel-workspace-wire--decoded
     "WorkspaceRoster"
     (list :repository (zettel-workspace-wire--decode-message
                        "WorkspaceRoster" 'repository object
                        #'zettel-workspace-wire-decode-workspace-roster-repository)
           :open (zettel-workspace-wire--decode-message
                  "WorkspaceRoster" 'open object
                  #'zettel-workspace-wire-decode-workspace-roster-open)
           :backlog (zettel-workspace-wire--decode-message
                    "WorkspaceRoster" 'backlog object
                    #'zettel-workspace-wire-decode-workspace-roster-backlog)
           :current (zettel-workspace-wire--decode-optional-message
                     "WorkspaceRoster" 'current object
                     #'zettel-workspace-wire-decode-workspace-roster-current)
           :version (zettel-workspace-wire--decode-optional-message
                     "WorkspaceRoster" 'version object
                     #'zettel-workspace-wire-decode-workspace-roster-version)
           :app-switcher (zettel-workspace-wire--decode-message
                          "WorkspaceRoster" 'appSwitcher object
                          #'zettel-workspace-wire-decode-roster-app-switcher)
           :section-menu (zettel-workspace-wire--decode-message
                          "WorkspaceRoster" 'sectionMenu object
                          #'zettel-workspace-wire-decode-roster-section-menu)
           :threads (zettel-workspace-wire--decode-message
                     "WorkspaceRoster" 'threads object
                     #'zettel-workspace-wire-decode-roster-thread-section)
           :cold-gates (zettel-workspace-wire--decode-repeated
                        "WorkspaceRoster" 'coldGates object
                        #'zettel-workspace-wire-decode-roster-cold-gate)))))

;;;; ---- The push: the roster's streams and rows ----

(defun zettel-workspace-wire-decode-roster-push-whole (value)
  "Decode VALUE as the empty message `RosterPushWhole'."
  (zettel-workspace-wire--decode-empty "RosterPushWhole" value))

(defun zettel-workspace-wire-decode-roster-push-change (value)
  "Decode VALUE as `RosterPushChange', `(:base-revision N)'.
N is the revision of the push the subscription was sent immediately before."
  (let ((object (zettel-workspace-wire--object "RosterPushChange" value)))
    (zettel-workspace-wire--check-keys "RosterPushChange" object '(baseRevision))
    (zettel-workspace-wire--decoded
     "RosterPushChange"
     (list :base-revision (zettel-workspace-wire--decode-uint64
                           "RosterPushChange" 'baseRevision object)))))

(defun zettel-workspace-wire-decode-roster-push (value)
  "Decode VALUE as `RosterPush', the roster\='s streams and rows.
Returns `(:revision N :workspaces W :recently-merged M :finished F
:basis B :rows ROWS)'.  B is `(:arm :whole :value nil)' for the
subscription\='s whole roster or `(:arm :change :value (:base-revision N))'
for a change to the push before it; an unset basis is a breach.  W is the
workspaces TREE, every open and backlogged row of it carrying its identity
alone, and NIL WHEN ABSENT; ROWS are the whole rows whose content the push
carries, joined to the tree by identity.  Every stream is NIL WHEN ABSENT,
meaning UNCHANGED since the last push the subscription was sent, never
empty: whether a push applies is the consumer\='s to judge
\(`zettel-workspace-roster-apply-push'), because only it holds the revision and
the rows."
  (let ((object (zettel-workspace-wire--object "RosterPush" value)))
    (zettel-workspace-wire--check-keys
     "RosterPush" object
     '(revision workspaces recentlyMerged finished whole change rows))
    (zettel-workspace-wire--decoded
     "RosterPush"
     (list :revision (zettel-workspace-wire--decode-uint64 "RosterPush" 'revision object)
           :workspaces (zettel-workspace-wire--decode-optional-message
                        "RosterPush" 'workspaces object
                        #'zettel-workspace-wire-decode-workspace-roster)
           :recently-merged (zettel-workspace-wire--decode-optional-message
                             "RosterPush" 'recentlyMerged object
                             #'zettel-workspace-wire-decode-roster-merged-section)
           :finished (zettel-workspace-wire--decode-optional-message
                      "RosterPush" 'finished object
                      #'zettel-workspace-wire-decode-roster-finished-rows)
           :basis (zettel-workspace-wire--decode-oneof
                   "RosterPush" 'basis object
                   '((whole :whole zettel-workspace-wire-decode-roster-push-whole)
                     (change :change zettel-workspace-wire-decode-roster-push-change)))
           :rows (zettel-workspace-wire--decode-repeated
                  "RosterPush" 'rows object
                  #'zettel-workspace-wire-decode-roster-row)))))

;;;; ---- The rpc ----

(defun zettel-workspace-wire-encode-watch-workspace-roster-request (value)
  "Encode the WatchWorkspaceRosterRequest from VALUE — empty: the roster is global."
  (zettel-workspace-wire--encoded
   "WatchWorkspaceRosterRequest"
   (zettel-workspace-wire--encode-empty "WatchWorkspaceRosterRequest" value)))

(defun zettel-workspace-wire-decode-watch-workspace-roster-response-streams (value)
  "Decode `WatchWorkspaceRosterResponse''s `streams' push arm VALUE."
  (zettel-workspace-wire-decode-roster-push value))

(defun zettel-workspace-wire-decode-watch-workspace-roster-response-ending (value)
  "Decode `WatchWorkspaceRosterResponse''s `ending' push arm VALUE."
  (zettel-workspace-wire-decode-daemon-stream-ending value))

(defun zettel-workspace-wire-decode-watch-workspace-roster-response (value)
  "Decode VALUE as `WatchWorkspaceRosterResponse', `(:arm ARM :value V)'.
THE ARM IS WHAT THE FRAME CARRIES: `:streams' is a push of the roster's
streams (`zettel-workspace-wire-decode-roster-push'), and `:ending' (value nil)
is the planned end of the stream, its last frame before a clean end.  The
retired `roster' arm is an unknown field.  An unset oneof is a breach,
never an empty sidebar."
  (let ((object (zettel-workspace-wire--object "WatchWorkspaceRosterResponse" value)))
    (zettel-workspace-wire--check-keys "WatchWorkspaceRosterResponse" object '(streams ending))
    (zettel-workspace-wire--decoded
     "WatchWorkspaceRosterResponse"
     (zettel-workspace-wire--decode-oneof
      "WatchWorkspaceRosterResponse" 'push object
      '((streams :streams zettel-workspace-wire-decode-watch-workspace-roster-response-streams)
        (ending :ending zettel-workspace-wire-decode-watch-workspace-roster-response-ending))))))

;;;; ---- ListMergedWorkspaces: the merged rows, ten to a page ----
;;
;; A MERGED WORKSPACE IS IN NO STREAM, so whoever reads one (the switcher,
;; the name lookups, the log retention) reads it here, every page it needs
;; reached by one request (endpoint_list_merged_workspaces.proto).  The request is encoded whole or
;; refused before anything is sent.

(defun zettel-workspace-wire-encode-list-merged-workspaces-order (value)
  "Encode VALUE, `(:arm ARM)', as `ListMergedWorkspacesOrder'.
ARM is `:most-recently-merged' or `:most-recently-created', each an empty
message: the arm is the order.  An unset
or unknown order is refused: the daemon answers one as malformed."
  (zettel-workspace-wire--encoded
   "ListMergedWorkspacesOrder"
   (zettel-workspace-wire--encode-oneof
    "ListMergedWorkspacesOrder" 'order value
    (list (list :most-recently-merged 'mostRecentlyMerged
                (lambda (v) (zettel-workspace-wire--encode-empty "ListMergedWorkspacesOrderMerged" v)))
          (list :most-recently-created 'mostRecentlyCreated
                (lambda (v) (zettel-workspace-wire--encode-empty "ListMergedWorkspacesOrderCreated" v)))))))

(defun zettel-workspace-wire-encode-list-merged-workspaces-reach (value)
  "Encode VALUE, `(:arm ARM :value V)', as `ListMergedWorkspacesReach'.
ARM `:pages' reaches V pages, a positive integer; ARM `:to-last', whose V
is nil, reaches every page to the last.  An unset or unknown arm, and a
reach of no pages, are refused: the daemon answers each as malformed."
  (zettel-workspace-wire--encoded
   "ListMergedWorkspacesReach"
   (zettel-workspace-wire--encode-oneof
    "ListMergedWorkspacesReach" 'reach value
    (list (list :pages 'pages
                (lambda (pages)
                  (unless (and (natnump pages) (> pages 0))
                    (zettel-workspace-wire--fail "ListMergedWorkspacesReach" 'pages
                                           "expected a positive integer"))
                  pages))
          (list :to-last 'toLast
                (lambda (v) (zettel-workspace-wire--encode-empty "ListMergedWorkspacesReachToLast" v)))))))

(defun zettel-workspace-wire-encode-list-merged-workspaces-request (value)
  "Encode VALUE as `ListMergedWorkspacesRequest'.
VALUE is `(:repository REF-or-nil :order ORDER :page N :reach REACH)': a
nil REF asks for every repository's merged workspaces in one order, ORDER
is `zettel-workspace-wire-encode-list-merged-workspaces-order''s, N is the
0-based page, a non-negative integer, and REACH is
`zettel-workspace-wire-encode-list-merged-workspaces-reach''s, or nil for the
one page N names.  Page 0 is the proto3 default and rides the wire
omitted, as protojson spells it."
  (let ((page (plist-get value :page))
        (repository (plist-get value :repository))
        (reach (plist-get value :reach)))
    (unless (natnump page)
      (zettel-workspace-wire--fail "ListMergedWorkspacesRequest" 'page
                             "expected a non-negative integer"))
    (zettel-workspace-wire--encoded
     "ListMergedWorkspacesRequest"
     (append
      (when repository
        (list (cons 'repository (zettel-workspace-wire-encode-repository-ref repository))))
      (list (cons 'order (zettel-workspace-wire-encode-list-merged-workspaces-order
                          (plist-get value :order))))
      (unless (zerop page)
        (list (cons 'page page)))
      (when reach
        (list (cons 'reach (zettel-workspace-wire-encode-list-merged-workspaces-reach reach))))))))

(defun zettel-workspace-wire-decode-list-merged-workspaces-last (value)
  "Decode VALUE as `ListMergedWorkspacesSuccessLast', `(:rows ROWS)'.
The last page: ROWS, a `RosterMergedRows', may be empty."
  (let ((object (zettel-workspace-wire--object "ListMergedWorkspacesSuccessLast" value)))
    (zettel-workspace-wire--check-keys "ListMergedWorkspacesSuccessLast" object '(rows))
    (zettel-workspace-wire--decoded
     "ListMergedWorkspacesSuccessLast"
     (list :rows (zettel-workspace-wire--decode-message
                  "ListMergedWorkspacesSuccessLast" 'rows object
                  #'zettel-workspace-wire-decode-roster-merged-rows)))))

(defun zettel-workspace-wire-decode-list-merged-workspaces-more (value)
  "Decode VALUE as `ListMergedWorkspacesSuccessMore', `(:rows ROWS :omitted N)'.
A full page with N merged workspaces after it."
  (let ((object (zettel-workspace-wire--object "ListMergedWorkspacesSuccessMore" value)))
    (zettel-workspace-wire--check-keys "ListMergedWorkspacesSuccessMore" object '(rows omitted))
    (zettel-workspace-wire--decoded
     "ListMergedWorkspacesSuccessMore"
     (list :rows (zettel-workspace-wire--decode-message
                  "ListMergedWorkspacesSuccessMore" 'rows object
                  #'zettel-workspace-wire-decode-roster-merged-rows)
           :omitted (zettel-workspace-wire--decode-uint32
                     "ListMergedWorkspacesSuccessMore" 'omitted object)))))

(defun zettel-workspace-wire-decode-list-merged-workspaces-success (value)
  "Decode VALUE as `ListMergedWorkspacesSuccess'.
A plist `(:revision R :extent (:arm :last-or-:more :value V))'.  R is the
`RosterMergedRevision' of the set the page was resolved from; the ARM IS
THE COMPLETENESS, so no caller compares a count against the page size."
  (let ((object (zettel-workspace-wire--object "ListMergedWorkspacesSuccess" value)))
    (zettel-workspace-wire--check-keys "ListMergedWorkspacesSuccess" object '(revision last more))
    (zettel-workspace-wire--decoded
     "ListMergedWorkspacesSuccess"
     (list :revision (zettel-workspace-wire--decode-message
                      "ListMergedWorkspacesSuccess" 'revision object
                      #'zettel-workspace-wire-decode-roster-merged-revision)
           :extent (zettel-workspace-wire--decode-oneof
                    "ListMergedWorkspacesSuccess" 'extent object
                    '((last :last zettel-workspace-wire-decode-list-merged-workspaces-last)
                      (more :more zettel-workspace-wire-decode-list-merged-workspaces-more)))))))

(defun zettel-workspace-wire-decode-list-merged-workspaces-unknown-repository (value)
  "Decode VALUE as `ListMergedWorkspacesUnknownRepository', `(:repository REF)'."
  (let ((object (zettel-workspace-wire--object "ListMergedWorkspacesUnknownRepository" value)))
    (zettel-workspace-wire--check-keys "ListMergedWorkspacesUnknownRepository" object '(repository))
    (zettel-workspace-wire--decoded
     "ListMergedWorkspacesUnknownRepository"
     (list :repository (zettel-workspace-wire--decode-message
                        "ListMergedWorkspacesUnknownRepository" 'repository object
                        #'zettel-workspace-wire-decode-repository-ref)))))

(defun zettel-workspace-wire-decode-list-merged-workspaces-not-ready (value)
  "Decode VALUE as the empty `ListMergedWorkspacesNotReady': the arm is the fact."
  (zettel-workspace-wire--decode-empty "ListMergedWorkspacesNotReady" value))

(defun zettel-workspace-wire-decode-list-merged-workspaces-error (value)
  "Decode VALUE as `ListMergedWorkspacesError', `(:cause (:arm ARM :value V))'.
ARM is `:unknown-repository' or `:not-ready'."
  (let ((object (zettel-workspace-wire--object "ListMergedWorkspacesError" value)))
    (zettel-workspace-wire--check-keys "ListMergedWorkspacesError" object
                                 '(unknownRepository notReady))
    (zettel-workspace-wire--decoded
     "ListMergedWorkspacesError"
     (list :cause (zettel-workspace-wire--decode-oneof
                   "ListMergedWorkspacesError" 'cause object
                   '((unknownRepository :unknown-repository
                                        zettel-workspace-wire-decode-list-merged-workspaces-unknown-repository)
                     (notReady :not-ready zettel-workspace-wire-decode-list-merged-workspaces-not-ready)))))))

(defun zettel-workspace-wire-decode-list-merged-workspaces-response (value)
  "Decode VALUE as `ListMergedWorkspacesResponse', `(:arm ARM :value V)'.
ARM is `:success' or `:error'; an unset result is a breach."
  (let ((object (zettel-workspace-wire--object "ListMergedWorkspacesResponse" value)))
    (zettel-workspace-wire--check-keys "ListMergedWorkspacesResponse" object '(success error))
    (zettel-workspace-wire--decoded
     "ListMergedWorkspacesResponse"
     (zettel-workspace-wire--decode-oneof
      "ListMergedWorkspacesResponse" 'result object
      '((success :success zettel-workspace-wire-decode-list-merged-workspaces-success)
        (error :error zettel-workspace-wire-decode-list-merged-workspaces-error))))))

(provide 'wire-roster)

;;; wire-roster.el ends here
