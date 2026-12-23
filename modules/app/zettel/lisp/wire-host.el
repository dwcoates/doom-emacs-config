;;; wire-host.el --- protojson codec for the zettel.v1 HOST section -*- lexical-binding: t; -*-

;;; Commentary:

;; THE HOST SECTION'S CODEC.  Emacs is a HOST, not an author: its whole
;; workspace contribution is REGISTER (hand the daemon a dir, get back the
;; minted identity) and SELECT (the user switched tabs), plus the two streams
;; it holds — one WatchHostWorkspace per open workspace and the one
;; WatchDaemon — and the handover's AdoptHostWorkspace.  This file encodes
;; those requests and decodes those responses and pushes.
;;
;; The shared primitives, the validation invariant and the elisp shape all
;; live in `wire-common.el'; read its commentary first.
;;
;; TWO PLACES WHERE AN UNSET ONEOF IS LEGAL, both stated by the proto:
;;   - `HostSessionLive.vendor_info' — "Unset while no vendor conversation
;;     exists yet";
;; everything else unset is a contract breach that raises here.

;;; Code:

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function zettel-workspace-wire--check-keys "wire-common")
(declare-function zettel-workspace-wire-decode-daemon-new-thread-requested "wire-chat" (value))
(declare-function zettel-workspace-wire-decode-inside-temporary-directory "wire-common")
(declare-function zettel-workspace-wire--decode-bool "wire-common")
(declare-function zettel-workspace-wire--decode-empty "wire-common")
(declare-function zettel-workspace-wire--decode-int64 "wire-common")
(declare-function zettel-workspace-wire--decode-message "wire-common")
(declare-function zettel-workspace-wire--decode-oneof "wire-common")
(declare-function zettel-workspace-wire--decode-oneof-message "wire-common")
(declare-function zettel-workspace-wire--decode-uint32 "wire-common")
(declare-function zettel-workspace-wire--decode-optional-message "wire-common")
(declare-function zettel-workspace-wire--decode-optional-string "wire-common")
(declare-function zettel-workspace-wire--decode-uint64 "wire-common")
(declare-function zettel-workspace-wire--decode-roster-revision-success "wire-common")
(declare-function zettel-workspace-wire-decode-turn-id "wire-common")
(declare-function zettel-workspace-wire-decode-user-said "wire-common")
(declare-function zettel-workspace-wire--decode-optional-uint32 "wire-common")
(declare-function zettel-workspace-wire--decode-repeated "wire-common")
(declare-function zettel-workspace-wire--decode-repeated-string "wire-common")
(declare-function zettel-workspace-wire--decode-string "wire-common")
(declare-function zettel-workspace-wire--decode-required-string "wire-common")
(declare-function zettel-workspace-wire--require-string "wire-common")
(declare-function zettel-workspace-wire--require-fields "wire-common")
(declare-function zettel-workspace-wire-decode-not-yet-adopted "wire-common" (message-name value))
(declare-function zettel-workspace-wire--decoded "wire-common")
(declare-function zettel-workspace-wire--encode-empty "wire-common")
(declare-function zettel-workspace-wire--encode-oneof "wire-common")
(declare-function zettel-workspace-wire--encode-repeated "wire-common")
(declare-function zettel-workspace-wire-decode-roster-row "wire-roster" (value))
(declare-function zettel-workspace-wire--encode-string "wire-common")
(declare-function zettel-workspace-wire--encoded "wire-common")
(declare-function zettel-workspace-wire--fail "wire-common")
(declare-function zettel-workspace-wire--object "wire-common")
(declare-function zettel-workspace-wire-decode-drain-reason "wire-common")
(declare-function zettel-workspace-wire-decode-workspace-ref "wire-common")
(declare-function zettel-workspace-wire-decode-workspace-parent-not-open "wire-common")
(declare-function zettel-workspace-wire-decode-daemon-stream-ending "wire-common")
(declare-function zettel-workspace-wire-decode-create-workspace-error "wire-verbs")
(declare-function zettel-workspace-wire-decode-create-workspace-waiting-for-network "wire-verbs")
(declare-function zettel-workspace-wire-decode-create-workspace-waiting-for-requester-turn "wire-verbs")
(declare-function zettel-workspace-wire-decode-daemon-fault "wire-verbs")
(declare-function zettel-workspace-wire-decode-persistent-wifi-state "wire-verbs")
(declare-function zettel-workspace-wire--raw "wire-common")
(declare-function zettel-workspace-wire--present-p "wire-common")
(declare-function zettel-workspace-wire-decode-feed-id "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-bounce-died "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-bounce-unknown "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-adoption-window-expired "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-final-answer-unresolved "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-vendor-start-retrying "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-keepalive-undelivered "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-vendor-start-rejected "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-vendor-start-failed "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-classifier-failed "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-conversation-abandoned "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-daemon-state-unreadable "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-link-severed "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-resume-failed "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-session-absent "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-shim-died "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-shim-reported "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-shim-start-failed "wire-common")
(declare-function zettel-workspace-wire-decode-session-fault-watch-open-refused "wire-common")
(declare-function zettel-workspace-wire-decode-workspace-ref "wire-common")
(declare-function zettel-workspace-wire-encode-workspace-ref "wire-common")

;; wire-common.el is loaded immediately before this file by config.el's
;; module list; that ordering is the dependency, as it is everywhere else in
;; this module (no file here `require's a sibling).

;;;; ---- Leaf identities ----

(defun zettel-workspace-wire-decode-host-session-id (value)
  "Decode VALUE as `HostSessionId', a plist `(:value)'.
The echo token Emacs correlates transcripts, health probes and fault
windows against; sessions rotate under one workspace."
  (let ((object (zettel-workspace-wire--object "HostSessionId" value)))
    (zettel-workspace-wire--check-keys "HostSessionId" object '(value))
    (zettel-workspace-wire--decoded
     "HostSessionId"
     (list :value (zettel-workspace-wire--decode-string "HostSessionId" 'value object)))))

(defun zettel-workspace-wire-decode-host-generation-id (value)
  "Decode VALUE as `HostGenerationId', a plist `(:value)'.
Rotates on restart within one session; fault windows scope to it."
  (let ((object (zettel-workspace-wire--object "HostGenerationId" value)))
    (zettel-workspace-wire--check-keys "HostGenerationId" object '(value))
    (zettel-workspace-wire--decoded
     "HostGenerationId"
     (list :value (zettel-workspace-wire--decode-string "HostGenerationId" 'value object)))))

(defun zettel-workspace-wire-decode-host-vendor-claude (value)
  "Decode VALUE as `HostVendorClaude', a plist `(:session-id :config-dir)'.
`config_dir' names WHICH ACCOUNT the conversation belongs to."
  (let ((object (zettel-workspace-wire--object "HostVendorClaude" value)))
    (zettel-workspace-wire--check-keys "HostVendorClaude" object '(sessionId configDir))
    (zettel-workspace-wire--decoded
     "HostVendorClaude"
     (list :session-id (zettel-workspace-wire--decode-string
                        "HostVendorClaude" 'sessionId object)
           :config-dir (zettel-workspace-wire--decode-string
                        "HostVendorClaude" 'configDir object)))))

(defun zettel-workspace-wire-decode-host-fault-shim-start-failed (value)
  "Decode HostFault's `shim_start_failed' kind arm from VALUE as a
`SessionFaultShimStartFailed'."
  (zettel-workspace-wire-decode-session-fault-shim-start-failed value))

(defun zettel-workspace-wire-decode-host-fault-shim-died (value)
  "Decode HostFault's `shim_died' kind arm from VALUE as a
`SessionFaultShimDied'."
  (zettel-workspace-wire-decode-session-fault-shim-died value))

(defun zettel-workspace-wire-decode-host-fault-link-severed (value)
  "Decode HostFault's `link_severed' kind arm from VALUE as a
`SessionFaultLinkSevered'."
  (zettel-workspace-wire-decode-session-fault-link-severed value))

(defun zettel-workspace-wire-decode-host-fault-resume-failed (value)
  "Decode HostFault's `resume_failed' kind arm from VALUE as a
`SessionFaultResumeFailed'."
  (zettel-workspace-wire-decode-session-fault-resume-failed value))

(defun zettel-workspace-wire-decode-host-fault-bounce-died (value)
  "Decode HostFault's `bounce_died' kind arm from VALUE as a
`SessionFaultBounceDied'."
  (zettel-workspace-wire-decode-session-fault-bounce-died value))

(defun zettel-workspace-wire-decode-host-fault-bounce-unknown (value)
  "Decode HostFault's `bounce_unknown' kind arm from VALUE as a
`SessionFaultBounceUnknown'."
  (zettel-workspace-wire-decode-session-fault-bounce-unknown value))

(defun zettel-workspace-wire-decode-host-fault-classifier-failed (value)
  "Decode HostFault's `classifier_failed' kind arm from VALUE as a
`SessionFaultClassifierFailed'."
  (zettel-workspace-wire-decode-session-fault-classifier-failed value))

(defun zettel-workspace-wire-decode-host-fault-shim-reported (value)
  "Decode HostFault's `shim_reported' kind arm from VALUE as a
`SessionFaultShimReported'."
  (zettel-workspace-wire-decode-session-fault-shim-reported value))

(defun zettel-workspace-wire-decode-host-fault-conversation-abandoned (value)
  "Decode HostFault's `conversation_abandoned' kind arm from VALUE as a
`SessionFaultConversationAbandoned'."
  (zettel-workspace-wire-decode-session-fault-conversation-abandoned value))

(defun zettel-workspace-wire-decode-host-fault-session-absent (value)
  "Decode HostFault's `session_absent' kind arm from VALUE as a
`SessionFaultSessionAbsent'."
  (zettel-workspace-wire-decode-session-fault-session-absent value))

(defun zettel-workspace-wire-decode-host-fault-watch-open-refused (value)
  "Decode HostFault's `watch_open_refused' kind arm from VALUE as a
`SessionFaultWatchOpenRefused'."
  (zettel-workspace-wire-decode-session-fault-watch-open-refused value))

(defun zettel-workspace-wire-decode-host-fault-daemon-state-unreadable (value)
  "Decode HostFault's `daemon_state_unreadable' kind arm from VALUE as a
`SessionFaultDaemonStateUnreadable'."
  (zettel-workspace-wire-decode-session-fault-daemon-state-unreadable value))

(defun zettel-workspace-wire-decode-host-fault-adoption-window-expired (value)
  "Decode HostFault's `adoption_window_expired' kind arm from VALUE as a
`SessionFaultAdoptionWindowExpired'."
  (zettel-workspace-wire-decode-session-fault-adoption-window-expired value))

(defun zettel-workspace-wire-decode-host-fault-final-answer-unresolved (value)
  "Decode HostFault's `final_answer_unresolved' kind arm from VALUE as a
`SessionFaultFinalAnswerUnresolved'."
  (zettel-workspace-wire-decode-session-fault-final-answer-unresolved value))

(defun zettel-workspace-wire-decode-host-fault-vendor-start-retrying (value)
  "Decode HostFault's `vendor_start_retrying' kind arm from VALUE as a
`SessionFaultVendorStartRetrying'."
  (zettel-workspace-wire-decode-session-fault-vendor-start-retrying value))

(defun zettel-workspace-wire-decode-host-fault-vendor-start-rejected (value)
  "Decode HostFault's `vendor_start_rejected' kind arm from VALUE as a
`SessionFaultVendorStartRejected'."
  (zettel-workspace-wire-decode-session-fault-vendor-start-rejected value))

(defun zettel-workspace-wire-decode-host-fault-vendor-start-failed (value)
  "Decode HostFault's `vendor_start_failed' kind arm from VALUE as a
`SessionFaultVendorStartFailed'."
  (zettel-workspace-wire-decode-session-fault-vendor-start-failed value))

(defun zettel-workspace-wire-decode-host-fault-keepalive-undelivered (value)
  "Decode HostFault's `keepalive_undelivered' kind arm from VALUE as a
`SessionFaultKeepaliveUndelivered'."
  (zettel-workspace-wire-decode-session-fault-keepalive-undelivered value))

(defun zettel-workspace-wire-decode-host-fault-kind (value)
  "Decode HostFault's `kind' oneof from the object VALUE.
THE ARM IS THE FAULT CLASS: `detail' supplements it and never replaces
it, so a fault with no kind is a contract breach rather than a prose-only
fault the consumer would have to parse."
  (let ((object (zettel-workspace-wire--object "HostFault" value)))
    (zettel-workspace-wire--decode-oneof
     "HostFault" 'kind object
     '((shimStartFailed :shim-start-failed zettel-workspace-wire-decode-host-fault-shim-start-failed)
       (shimDied :shim-died zettel-workspace-wire-decode-host-fault-shim-died)
       (linkSevered :link-severed zettel-workspace-wire-decode-host-fault-link-severed)
       (resumeFailed :resume-failed zettel-workspace-wire-decode-host-fault-resume-failed)
       (bounceDied :bounce-died zettel-workspace-wire-decode-host-fault-bounce-died)
       (bounceUnknown :bounce-unknown zettel-workspace-wire-decode-host-fault-bounce-unknown)
       (classifierFailed :classifier-failed zettel-workspace-wire-decode-host-fault-classifier-failed)
       (shimReported :shim-reported zettel-workspace-wire-decode-host-fault-shim-reported)
       (conversationAbandoned :conversation-abandoned zettel-workspace-wire-decode-host-fault-conversation-abandoned)
       (sessionAbsent :session-absent zettel-workspace-wire-decode-host-fault-session-absent)
       (watchOpenRefused :watch-open-refused zettel-workspace-wire-decode-host-fault-watch-open-refused)
       (daemonStateUnreadable :daemon-state-unreadable zettel-workspace-wire-decode-host-fault-daemon-state-unreadable)
       (adoptionWindowExpired :adoption-window-expired zettel-workspace-wire-decode-host-fault-adoption-window-expired)
       (finalAnswerUnresolved :final-answer-unresolved zettel-workspace-wire-decode-host-fault-final-answer-unresolved)
       (vendorStartRetrying :vendor-start-retrying zettel-workspace-wire-decode-host-fault-vendor-start-retrying)
       (vendorStartRejected :vendor-start-rejected zettel-workspace-wire-decode-host-fault-vendor-start-rejected)
       (vendorStartFailed :vendor-start-failed zettel-workspace-wire-decode-host-fault-vendor-start-failed)
       (keepaliveUndelivered :keepalive-undelivered zettel-workspace-wire-decode-host-fault-keepalive-undelivered)))))

(defun zettel-workspace-wire-decode-host-fault (value)
  "Decode VALUE as `HostFault', a plist `(:detail :opened-at-ms :kind)'.
The kinds are the session controller's own fault vocabulary, shared
verbatim with SessionHealth's `SessionFault' — the stream reporting a
fault never changes its class."
  (let ((object (zettel-workspace-wire--object "HostFault" value)))
    (zettel-workspace-wire--check-keys
     "HostFault" object '(detail openedAtMs shimStartFailed shimDied linkSevered resumeFailed bounceDied bounceUnknown classifierFailed shimReported conversationAbandoned sessionAbsent watchOpenRefused daemonStateUnreadable adoptionWindowExpired finalAnswerUnresolved vendorStartRetrying vendorStartRejected vendorStartFailed keepaliveUndelivered))
    (zettel-workspace-wire--decoded
     "HostFault"
     (list :detail (zettel-workspace-wire--decode-string "HostFault" 'detail object)
           :opened-at-ms (zettel-workspace-wire--decode-int64
                          "HostFault" 'openedAtMs object)
           :kind (zettel-workspace-wire-decode-host-fault-kind object)))))

(defun zettel-workspace-wire-decode-host-workspace-naming (value)
  "Decode VALUE as `HostWorkspaceNaming', a plist `(:slug :title)'.
Both fields are OPTIONAL and stay unset until the daemon (slug) and the
vendor (title) have derived one; the MESSAGE itself is required, because a
buffer needs a name in every standing."
  (let ((object (zettel-workspace-wire--object "HostWorkspaceNaming" value)))
    (zettel-workspace-wire--check-keys "HostWorkspaceNaming" object '(slug title))
    (zettel-workspace-wire--decoded
     "HostWorkspaceNaming"
     (list :slug (zettel-workspace-wire--decode-optional-string
                  "HostWorkspaceNaming" 'slug object)
           :title (zettel-workspace-wire--decode-optional-string
                   "HostWorkspaceNaming" 'title object)))))

;;;; ---- HostBackfill ----

(defun zettel-workspace-wire-decode-host-backfill-none (value)
  "Decode VALUE as the empty message `HostBackfillNone'."
  (zettel-workspace-wire--decode-empty "HostBackfillNone" value))

(defun zettel-workspace-wire-decode-host-backfill-pending (value)
  "Decode VALUE as the empty message `HostBackfillPending'."
  (zettel-workspace-wire--decode-empty "HostBackfillPending" value))

(defun zettel-workspace-wire-decode-host-backfill-done (value)
  "Decode VALUE as the empty message `HostBackfillDone'."
  (zettel-workspace-wire--decode-empty "HostBackfillDone" value))

(defun zettel-workspace-wire-decode-host-backfill-failed (value)
  "Decode VALUE as `HostBackfillFailed', a plist `(:detail)'."
  (let ((object (zettel-workspace-wire--object "HostBackfillFailed" value)))
    (zettel-workspace-wire--check-keys "HostBackfillFailed" object '(detail))
    (zettel-workspace-wire--decoded
     "HostBackfillFailed"
     (list :detail (zettel-workspace-wire--decode-string
                    "HostBackfillFailed" 'detail object)))))

(defun zettel-workspace-wire-decode-host-backfill-state (value)
  "Decode `HostBackfill''s `state' oneof from VALUE.
The never-blue signal: a live session whose history never arrived is not
ready to show."
  (let ((object (zettel-workspace-wire--object "HostBackfill" value)))
    (zettel-workspace-wire--check-keys "HostBackfill" object '(none pending done failed))
    (zettel-workspace-wire--decode-oneof
     "HostBackfill" 'state object
     '((none :none zettel-workspace-wire-decode-host-backfill-none)
       (pending :pending zettel-workspace-wire-decode-host-backfill-pending)
       (done :done zettel-workspace-wire-decode-host-backfill-done)
       (failed :failed zettel-workspace-wire-decode-host-backfill-failed)))))

(defun zettel-workspace-wire-decode-host-backfill (value)
  "Decode VALUE as `HostBackfill', the oneof plist `(:arm :value)'."
  (zettel-workspace-wire--decoded
   "HostBackfill" (zettel-workspace-wire-decode-host-backfill-state value)))

;;;; ---- The composer gate ----

(defun zettel-workspace-wire-decode-host-composer-open (value)
  "Decode VALUE as the empty message `HostComposerOpen'."
  (zettel-workspace-wire--decode-empty "HostComposerOpen" value))

(defun zettel-workspace-wire-decode-host-composer-merging (value)
  "Decode VALUE as the empty message `HostComposerMerging'."
  (zettel-workspace-wire--decode-empty "HostComposerMerging" value))

(defun zettel-workspace-wire-decode-host-composer-draining (value)
  "Decode VALUE as the empty message `HostComposerDraining'."
  (zettel-workspace-wire--decode-empty "HostComposerDraining" value))

(defun zettel-workspace-wire-decode-host-composer-restarting (value)
  "Decode VALUE as the empty message `HostComposerRestarting'."
  (zettel-workspace-wire--decode-empty "HostComposerRestarting" value))

(defun zettel-workspace-wire-decode-host-session-live-composer (value)
  "Decode `HostSessionLive''s `composer' oneof from VALUE.
THE ARM IS THE GATE, and it exists only on the LIVE standing — the other
standings are blocked by their own nature.  Emacs renders the arm verbatim
as a fixed treatment; it never maps a value."
  (let ((object (zettel-workspace-wire--object "HostSessionLive" value)))
    (zettel-workspace-wire--decode-oneof
     "HostSessionLive" 'composer object
     '((open :open zettel-workspace-wire-decode-host-composer-open)
       (merging :merging zettel-workspace-wire-decode-host-composer-merging)
       (draining :draining zettel-workspace-wire-decode-host-composer-draining)
       (restarting :restarting zettel-workspace-wire-decode-host-composer-restarting)))))

;;;; ---- HostSessionLive and the session axis ----

(defun zettel-workspace-wire-decode-host-session-live-vendor-info (value)
  "Decode `HostSessionLive''s `vendor_info' oneof from VALUE.
THE ARM IS THE VENDOR.  UNSET IS LEGAL here and only here on this message:
the proto says the oneof stays unset while no vendor conversation exists
yet, so an absent arm decodes to nil rather than raising."
  (let ((object (zettel-workspace-wire--object "HostSessionLive" value)))
    (zettel-workspace-wire--decode-oneof
     "HostSessionLive" 'vendor_info object
     '((claude :claude zettel-workspace-wire-decode-host-vendor-claude))
     t)))

(defun zettel-workspace-wire-decode-host-session-live-generation (value)
  "Decode `HostSessionLive''s `generation' field VALUE as a HostGenerationId."
  (zettel-workspace-wire-decode-host-generation-id value))

(defun zettel-workspace-wire-decode-host-session-live-backfill (value)
  "Decode `HostSessionLive''s `backfill' field VALUE as a HostBackfill."
  (zettel-workspace-wire-decode-host-backfill value))

(defun zettel-workspace-wire-decode-host-session-live-faults (value)
  "Decode one element of `HostSessionLive''s repeated `faults' field VALUE."
  (zettel-workspace-wire-decode-host-fault value))

(defun zettel-workspace-wire-decode-host-session-live (value)
  "Decode VALUE as `HostSessionLive'.
Returns `(:generation G :shim-attached BOOL :vendor-info ONEOF :backfill
ONEOF :composer ONEOF :faults LIST)'.  `shim_attached' false means live but
momentarily unwired — the daemon between shim starts — and has no
treatment of its own."
  (let ((object (zettel-workspace-wire--object "HostSessionLive" value)))
    (zettel-workspace-wire--check-keys
     "HostSessionLive" object
     '(generation shimAttached claude backfill
                  open merging draining restarting faults))
    (zettel-workspace-wire--decoded
     "HostSessionLive"
     (list :generation (zettel-workspace-wire--decode-message
                        "HostSessionLive" 'generation object
                        #'zettel-workspace-wire-decode-host-session-live-generation)
           :shim-attached (zettel-workspace-wire--decode-bool
                           "HostSessionLive" 'shimAttached object)
           :vendor-info (zettel-workspace-wire-decode-host-session-live-vendor-info object)
           :backfill (zettel-workspace-wire--decode-message
                      "HostSessionLive" 'backfill object
                      #'zettel-workspace-wire-decode-host-session-live-backfill)
           :composer (zettel-workspace-wire-decode-host-session-live-composer object)
           :faults (zettel-workspace-wire--decode-repeated
                    "HostSessionLive" 'faults object
                    #'zettel-workspace-wire-decode-host-session-live-faults)))))

(defun zettel-workspace-wire-decode-host-session-terminal (value)
  "Decode VALUE as `HostSessionTerminal', a plist `(:rehydratable)'.
False means reopening starts a fresh vendor conversation."
  (let ((object (zettel-workspace-wire--object "HostSessionTerminal" value)))
    (zettel-workspace-wire--check-keys "HostSessionTerminal" object '(rehydratable))
    (zettel-workspace-wire--decoded
     "HostSessionTerminal"
     (list :rehydratable (zettel-workspace-wire--decode-bool
                          "HostSessionTerminal" 'rehydratable object)))))

(defun zettel-workspace-wire-decode-host-session-existing-id (value)
  "Decode `HostSessionExisting''s `id' field VALUE as a HostSessionId."
  (zettel-workspace-wire-decode-host-session-id value))

(defun zettel-workspace-wire-decode-host-session-existing-standing (value)
  "Decode `HostSessionExisting''s `standing' oneof from the object VALUE."
  (zettel-workspace-wire--decode-oneof
   "HostSessionExisting" 'standing value
   '((live :live zettel-workspace-wire-decode-host-session-live)
     (terminal :terminal zettel-workspace-wire-decode-host-session-terminal))))

(defun zettel-workspace-wire-decode-host-session-existing (value)
  "Decode VALUE as `HostSessionExisting', a plist `(:id :standing)'.
The identity is hoisted OVER the standing oneof because it is common to
every standing."
  (let ((object (zettel-workspace-wire--object "HostSessionExisting" value)))
    (zettel-workspace-wire--check-keys "HostSessionExisting" object '(id live terminal))
    (zettel-workspace-wire--decoded
     "HostSessionExisting"
     (list :id (zettel-workspace-wire--decode-message
                "HostSessionExisting" 'id object
                #'zettel-workspace-wire-decode-host-session-existing-id)
           :standing (zettel-workspace-wire-decode-host-session-existing-standing object)))))

(defun zettel-workspace-wire-decode-host-session-none (value)
  "Decode VALUE as the empty message `HostSessionNone'."
  (zettel-workspace-wire--decode-empty "HostSessionNone" value))

(defun zettel-workspace-wire-decode-host-workspace-session (value)
  "Decode `HostWorkspace''s `session' oneof from the object VALUE.
THE ARM IS WHETHER A SESSION EXISTS."
  (zettel-workspace-wire--decode-oneof
   "HostWorkspace" 'session value
   '((none :none zettel-workspace-wire-decode-host-session-none)
     (existing :existing zettel-workspace-wire-decode-host-session-existing))))

(defun zettel-workspace-wire-decode-host-held-prompt-edit-turn (value)
  "Decode HostHeldPromptEdit's `turn' field VALUE as a TurnId."
  (zettel-workspace-wire-decode-turn-id value))

(defun zettel-workspace-wire-decode-host-held-prompt-edit-said (value)
  "Decode HostHeldPromptEdit's `said' field VALUE as a UserSaid."
  (zettel-workspace-wire-decode-user-said value))

(defun zettel-workspace-wire-decode-host-held-prompt-edit (value)
  "Decode VALUE as `HostHeldPromptEdit', a plist `(:turn :said :edit)'.
The held prompt this workspace's editor is editing: the turn a commit or
cancel names, the content as the edit began, and the daemon-minted EDIT id
that tells a new edit from the one the composer already took."
  (let ((object (zettel-workspace-wire--object "HostHeldPromptEdit" value)))
    (zettel-workspace-wire--check-keys "HostHeldPromptEdit" object '(turn said edit))
    (zettel-workspace-wire--decoded
     "HostHeldPromptEdit"
     (list :turn (zettel-workspace-wire--decode-message
                  "HostHeldPromptEdit" 'turn object
                  #'zettel-workspace-wire-decode-host-held-prompt-edit-turn)
           :said (zettel-workspace-wire--decode-message
                  "HostHeldPromptEdit" 'said object
                  #'zettel-workspace-wire-decode-host-held-prompt-edit-said)
           :edit (zettel-workspace-wire--decode-uint64 "HostHeldPromptEdit" 'edit object)))))

(defconst zettel-workspace-wire-host-gate-arms
  '((coldGate :cold-gate zettel-workspace-wire-decode-host-gate-cold-gate))
  "HostGate's `kind' arms: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun zettel-workspace-wire-decode-host-gate-cold-gate (value)
  "Decode VALUE as the empty message `HostGateColdGate'."
  (zettel-workspace-wire--decode-empty "HostGateColdGate" value))

(defun zettel-workspace-wire-decode-host-gate (value)
  "Decode VALUE as `HostGate', a plist `(:arm :value)'.
The arm is the gate's kind.  SET-BUT-UNASSIGNED is legal: it is a gate this
build does not name, decoded as `(:arm nil :value nil)' so the gate's
presence still stands."
  (zettel-workspace-wire--decoded
   "HostGate"
   (or (zettel-workspace-wire--decode-oneof-message "HostGate" 'kind value
                                              zettel-workspace-wire-host-gate-arms t)
       (list :arm nil :value nil))))

;;;; ---- The standing ask ----

(defun zettel-workspace-wire-decode-host-ask-question-option (value)
  "Decode VALUE as `HostAskQuestionOption', a plist `(:label)'.
LABEL is the served option label, echoed verbatim by a pick."
  (let ((object (zettel-workspace-wire--object "HostAskQuestionOption" value)))
    (zettel-workspace-wire--check-keys "HostAskQuestionOption" object '(label))
    (zettel-workspace-wire--decoded
     "HostAskQuestionOption"
     (list :label (zettel-workspace-wire--decode-string "HostAskQuestionOption" 'label object)))))

(defun zettel-workspace-wire--decode-host-ask-options (message-name value)
  "Decode VALUE as MESSAGE-NAME, a message whose one field is `options'.
Both selection arms of `HostAskQuestion' carry exactly that shape, so the
plist is `(:options OPTIONS)' for either, OPTIONS in the served order."
  (let ((object (zettel-workspace-wire--object message-name value)))
    (zettel-workspace-wire--check-keys message-name object '(options))
    (zettel-workspace-wire--decoded
     message-name
     (list :options (zettel-workspace-wire--decode-repeated
                     message-name 'options object
                     #'zettel-workspace-wire-decode-host-ask-question-option)))))

(defun zettel-workspace-wire-decode-host-ask-question-single-select (value)
  "Decode VALUE as `HostAskQuestionSingleSelect', a plist `(:options)'."
  (zettel-workspace-wire--decode-host-ask-options "HostAskQuestionSingleSelect" value))

(defun zettel-workspace-wire-decode-host-ask-question-multi-select (value)
  "Decode VALUE as `HostAskQuestionMultiSelect', a plist `(:options)'."
  (zettel-workspace-wire--decode-host-ask-options "HostAskQuestionMultiSelect" value))

(defun zettel-workspace-wire-decode-host-ask-question (value)
  "Decode VALUE as `HostAskQuestion', a plist `(:question-text :selection)'.
SELECTION is `(:arm :single-select|:multi-select :value (:options))'; an
unset selection is a contract breach."
  (let ((object (zettel-workspace-wire--object "HostAskQuestion" value)))
    (zettel-workspace-wire--check-keys "HostAskQuestion" object
                                 '(questionText singleSelect multiSelect))
    (zettel-workspace-wire--decoded
     "HostAskQuestion"
     (list :question-text (zettel-workspace-wire--decode-string
                           "HostAskQuestion" 'questionText object)
           :selection (zettel-workspace-wire--decode-oneof
                       "HostAskQuestion" 'selection object
                       '((singleSelect :single-select
                                       zettel-workspace-wire-decode-host-ask-question-single-select)
                         (multiSelect :multi-select
                                      zettel-workspace-wire-decode-host-ask-question-multi-select)))))))

(defun zettel-workspace-wire-decode-host-ask-permission-standing-offered (value)
  "Decode VALUE as the empty message `HostAskPermissionStandingOffered'."
  (zettel-workspace-wire--decode-empty "HostAskPermissionStandingOffered" value))

(defun zettel-workspace-wire-decode-host-ask-permission (value)
  "Decode VALUE as `HostAskPermission', a plist `(:standing-offered)'.
STANDING-OFFERED is t when the field is present: presence is the fact."
  (let ((object (zettel-workspace-wire--object "HostAskPermission" value)))
    (zettel-workspace-wire--check-keys "HostAskPermission" object '(standingOffered))
    (zettel-workspace-wire--decode-optional-message
     "HostAskPermission" 'standingOffered object
     #'zettel-workspace-wire-decode-host-ask-permission-standing-offered)
    (zettel-workspace-wire--decoded
     "HostAskPermission"
     (list :standing-offered (and (zettel-workspace-wire--present-p object 'standingOffered) t)))))

(defun zettel-workspace-wire-decode-host-ask (value)
  "Decode VALUE as `HostAsk', a plist `(:row :kind)'.
ROW is the card's `FeedId' plist, echoed by the answer verbs.  KIND is
`(:arm :question|:permission :value V)'; an unset kind is a contract
breach."
  (let ((object (zettel-workspace-wire--object "HostAsk" value)))
    (zettel-workspace-wire--check-keys "HostAsk" object '(row question permission))
    (zettel-workspace-wire--decoded
     "HostAsk"
     (list :row (zettel-workspace-wire--decode-message
                 "HostAsk" 'row object #'zettel-workspace-wire-decode-feed-id)
           :kind (zettel-workspace-wire--decode-oneof
                  "HostAsk" 'kind object
                  '((question :question zettel-workspace-wire-decode-host-ask-question)
                    (permission :permission zettel-workspace-wire-decode-host-ask-permission)))))))

(defun zettel-workspace-wire-decode-host-workspace (value)
  "Decode VALUE as `HostWorkspace'.
The plist is `(:session :naming :held-prompt-edit :gate :ask
:composer-entries :initial-prompt)'.
`naming' is a REQUIRED message sitting beside the session oneof; its two
fields are the optional halves, not the message.  `held_prompt_edit' is
absent when no held-prompt edit stands, and its absence is that fact.
`gate' is absent when no gate stands, likewise, and `ask' when no question
or permission card stands on the root feed.  `composer_entries' is always
set: the composer's labels that answer nothing.  `initial_prompt' is
absent when the workspace was created without a prompt."
  (let ((object (zettel-workspace-wire--object "HostWorkspace" value)))
    (zettel-workspace-wire--check-keys "HostWorkspace" object
                                 '(none existing naming heldPromptEdit gate ask composerEntries
                                   initialPrompt))
    (zettel-workspace-wire--decoded
     "HostWorkspace"
     (list :session (zettel-workspace-wire-decode-host-workspace-session object)
           :naming (zettel-workspace-wire--decode-message
                    "HostWorkspace" 'naming object
                    #'zettel-workspace-wire-decode-host-workspace-naming)
           :held-prompt-edit (zettel-workspace-wire--decode-optional-message
                              "HostWorkspace" 'heldPromptEdit object
                              #'zettel-workspace-wire-decode-host-held-prompt-edit)
           :gate (zettel-workspace-wire--decode-optional-message
                  "HostWorkspace" 'gate object
                  #'zettel-workspace-wire-decode-host-gate)
           :ask (zettel-workspace-wire--decode-optional-message
                 "HostWorkspace" 'ask object
                 #'zettel-workspace-wire-decode-host-ask)
           :composer-entries (zettel-workspace-wire--decode-message
                              "HostWorkspace" 'composerEntries object
                              #'zettel-workspace-wire-decode-host-composer-entries)
           :initial-prompt (zettel-workspace-wire--decode-optional-message
                            "HostWorkspace" 'initialPrompt object
                            #'zettel-workspace-wire-decode-user-said)))))

(defun zettel-workspace-wire-decode-host-composer-entries (value)
  "Decode VALUE as `HostComposerEntries', the plist (:unanswered LABELS).
LABELS are the composer's entry labels that answer nothing, in order; an
absent field is none."
  (let ((object (zettel-workspace-wire--object "HostComposerEntries" value)))
    (zettel-workspace-wire--check-keys "HostComposerEntries" object '(unanswered))
    (zettel-workspace-wire--decoded
     "HostComposerEntries"
     (list :unanswered (zettel-workspace-wire--decode-repeated
                        "HostComposerEntries" 'unanswered object
                        (lambda (label)
                          (if (stringp label)
                              label
                            (zettel-workspace-wire--fail "HostComposerEntries" 'unanswered
                                                   "an element is not a string"))))))))

;;;; ---- The final-response click push ----

(defun zettel-workspace-wire-decode-host-workspace-final-response-clicked (value)
  "Decode VALUE as the empty message `HostWorkspaceFinalResponseClicked'.
The reader clicked a final response in the webview, selecting it, so
focusing the composer for the reply is all that is left."
  (zettel-workspace-wire--decode-empty "HostWorkspaceFinalResponseClicked" value))

;;;; ---- The chat highlight push ----

(defun zettel-workspace-wire-decode-host-workspace-chat-text-highlighted (value)
  "Decode VALUE as the empty message `HostWorkspaceChatTextHighlighted'.
The reader selected words in a chat thread's answer, so focusing the
composer for the question is all that is left."
  (zettel-workspace-wire--decode-empty "HostWorkspaceChatTextHighlighted" value))

;;;; ---- The response highlight push ----

(defun zettel-workspace-wire-decode-host-workspace-response-text-highlighted (value)
  "Decode VALUE as the empty message `HostWorkspaceResponseTextHighlighted'.
The reader highlighted words of a final response, so focusing the composer
for the revision is all that is left."
  (zettel-workspace-wire--decode-empty "HostWorkspaceResponseTextHighlighted" value))

;;;; ---- The response question push ----

(defun zettel-workspace-wire-decode-host-workspace-response-question (value)
  "Decode VALUE as `HostWorkspaceResponseQuestion', (:arm CHANGE :value nil).
CHANGE is `:asked', `:moved', `:withdrawn' or `:taken': the transition the
workspace's question about a final response made, each naming the edit of
the composer it asks for.  Every arm is an empty message."
  (let ((object (zettel-workspace-wire--object "HostWorkspaceResponseQuestion" value)))
    (zettel-workspace-wire--check-keys "HostWorkspaceResponseQuestion" object '(asked moved withdrawn taken))
    (zettel-workspace-wire--decoded
     "HostWorkspaceResponseQuestion"
     (zettel-workspace-wire--decode-oneof
      "HostWorkspaceResponseQuestion" 'change object
      (mapcar (lambda (arm)
                (let ((name (format "HostWorkspaceResponseQuestion%s" (capitalize (symbol-name arm)))))
                  (list arm (intern (format ":%s" arm))
                        (lambda (v) (zettel-workspace-wire--decode-empty name v)))))
              '(asked moved withdrawn taken))))))

;;;; ---- The load button push ----

(defun zettel-workspace-wire-decode-host-workspace-load-page-requested (value)
  "Decode VALUE as the empty message `HostWorkspaceLoadPageRequested'.
The user clicked the load button the webhost draws for this workspace\='s
held-back page; the daemon relayed the click, so loading the page is all
that is left."
  (zettel-workspace-wire--decode-empty "HostWorkspaceLoadPageRequested" value))

;;;; ---- The branch click push ----

(defun zettel-workspace-wire-decode-host-workspace-compose-entry (value)
  "Decode VALUE as `HostWorkspaceComposeEntry', (:label L).
The reader clicked a response's node in the webview, selecting the
response; the composer opens a blank entry answering LABEL.  The label is
never empty."
  (let ((object (zettel-workspace-wire--object "HostWorkspaceComposeEntry" value)))
    (zettel-workspace-wire--check-keys "HostWorkspaceComposeEntry" object '(label))
    (zettel-workspace-wire--decoded
     "HostWorkspaceComposeEntry"
     (list :label (zettel-workspace-wire--decode-required-string "HostWorkspaceComposeEntry" 'label object)))))

;;;; ---- The mentions push ----

(defun zettel-workspace-wire-decode-host-workspace-mentions (value)
  "Decode VALUE as `HostWorkspaceMentions', a plist `(:commands :workspaces)'.
Each is a list of names, the most recently mentioned first: COMMANDS
without their slash, WORKSPACES as the roster names them."
  (let* ((message "HostWorkspaceMentions")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "HostWorkspaceMentions" object '(commands workspaces))
    (zettel-workspace-wire--decoded
     message
     (list :commands (zettel-workspace-wire--decode-repeated-string message 'commands object)
           :workspaces (zettel-workspace-wire--decode-repeated-string message 'workspaces object)))))

;;;; ---- The composer selections push ----

(defun zettel-workspace-wire-decode-host-composer-selections (value)
  "Decode VALUE as `HostComposerSelections', a plist
\(:commands :workspaces :channels).
Each is a list of names, the most recently taken first: COMMANDS without
their slash, CHANNELS without their hash."
  (let* ((message "HostComposerSelections")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "HostComposerSelections" object '(commands workspaces channels))
    (zettel-workspace-wire--decoded
     message
     (list :commands (zettel-workspace-wire--decode-repeated-string message 'commands object)
           :workspaces (zettel-workspace-wire--decode-repeated-string message 'workspaces object)
           :channels (zettel-workspace-wire--decode-repeated-string message 'channels object)))))

;;;; ---- The mention targets push ----

(defun zettel-workspace-wire-decode-workspace-mention-repository (value)
  "Decode VALUE as `WorkspaceMentionRepository', its never-empty name string."
  (let ((object (zettel-workspace-wire--object "WorkspaceMentionRepository" value)))
    (zettel-workspace-wire--check-keys "WorkspaceMentionRepository" object '(name))
    (zettel-workspace-wire--decoded
     "WorkspaceMentionRepository"
     (zettel-workspace-wire--decode-required-string "WorkspaceMentionRepository" 'name object))))

(defun zettel-workspace-wire-decode-workspace-mention-name (value)
  "Decode VALUE as `WorkspaceMentionName', its never-empty text string."
  (let ((object (zettel-workspace-wire--object "WorkspaceMentionName" value)))
    (zettel-workspace-wire--check-keys "WorkspaceMentionName" object '(text))
    (zettel-workspace-wire--decoded
     "WorkspaceMentionName"
     (zettel-workspace-wire--decode-required-string "WorkspaceMentionName" 'text object))))

(defun zettel-workspace-wire-decode-workspace-mention-target (value)
  "Decode VALUE as `WorkspaceMentionTarget', a target plist.
The plist is (:name NAME :workspace WORKSPACE :standing STANDING
:repository REPOSITORY).  NAME is the name string, WORKSPACE its
`WorkspaceRef' plist, STANDING the oneof `(:arm ARM :value nil)' whose ARM
is `:open' or `:finished' (finished within the daemon's recent
window; never unset), and REPOSITORY the repository's name string, or
nil when the daemon stated none."
  (let* ((message "WorkspaceMentionTarget")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "WorkspaceMentionTarget" object '(name workspace open finished repository))
    (zettel-workspace-wire--decoded
     message
     (list :name (zettel-workspace-wire--decode-message
                  message 'name object #'zettel-workspace-wire-decode-workspace-mention-name)
           :workspace (zettel-workspace-wire--decode-message
                       message 'workspace object #'zettel-workspace-wire-decode-workspace-ref)
           :standing (zettel-workspace-wire--decode-oneof
                      message 'standing object
                      `((open :open ,(lambda (v) (zettel-workspace-wire--decode-empty "WorkspaceMentionTargetOpen" v)))
                        (finished :finished ,(lambda (v) (zettel-workspace-wire--decode-empty "WorkspaceMentionTargetFinished" v)))))
           :repository (zettel-workspace-wire--decode-optional-message
                        message 'repository object
                        #'zettel-workspace-wire-decode-workspace-mention-repository)))))

(defun zettel-workspace-wire-decode-workspace-mention-targets (value)
  "Decode VALUE as `WorkspaceMentionTargets', a list of target plists.
Each is `zettel-workspace-wire-decode-workspace-mention-target''s, in the
daemon's
order.  A name served twice is a contract breach: the daemon serves
distinct names only."
  (let* ((message "WorkspaceMentionTargets")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "WorkspaceMentionTargets" object '(targets))
    (let ((targets (zettel-workspace-wire--decode-repeated
                    message 'targets object #'zettel-workspace-wire-decode-workspace-mention-target))
          (seen (make-hash-table :test 'equal)))
      (dolist (target targets)
        (let ((name (plist-get target :name)))
          (when (gethash name seen)
            (zettel-workspace-wire--fail message 'targets (format "the name %S is served twice" name)))
          (puthash name t seen)))
      (zettel-workspace-wire--decoded message targets))))

;;;; ---- The selection push ----

(defun zettel-workspace-wire-decode-host-workspace-selection (value)
  "Decode VALUE as `HostWorkspaceSelection', a plist `(:kind KIND)'.
KIND is `:none', `:response', `:prompt' or `:bubble': which kind of row the
feed has selected, never the row, because Emacs never names it back.  Every
arm is empty, so a field riding one is refused.  An unset or doubled oneof
is a contract breach."
  (let ((object (zettel-workspace-wire--object "HostWorkspaceSelection" value)))
    (zettel-workspace-wire--check-keys "HostWorkspaceSelection" object '(none response prompt bubble))
    (let ((selection
           (zettel-workspace-wire--decoded
            "HostWorkspaceSelection"
            (zettel-workspace-wire--decode-oneof
             "HostWorkspaceSelection" 'selection object
             '((none :none zettel-workspace-wire-decode-host-workspace-selection-none)
               (response :response zettel-workspace-wire-decode-host-workspace-selection-response)
               (prompt :prompt zettel-workspace-wire-decode-host-workspace-selection-prompt)
               (bubble :bubble zettel-workspace-wire-decode-host-workspace-selection-bubble))))))
      (list :kind (plist-get selection :arm)))))

(defun zettel-workspace-wire-decode-host-workspace-selection-none (value)
  "Decode VALUE as the empty message `HostWorkspaceSelectionNone'."
  (zettel-workspace-wire--decode-empty "HostWorkspaceSelectionNone" value))

(defun zettel-workspace-wire-decode-host-workspace-selection-response (value)
  "Decode VALUE as the empty message `HostWorkspaceSelectionResponse'."
  (zettel-workspace-wire--decode-empty "HostWorkspaceSelectionResponse" value))

(defun zettel-workspace-wire-decode-host-workspace-selection-prompt (value)
  "Decode VALUE as the empty message `HostWorkspaceSelectionPrompt'."
  (zettel-workspace-wire--decode-empty "HostWorkspaceSelectionPrompt" value))

(defun zettel-workspace-wire-decode-host-workspace-selection-bubble (value)
  "Decode VALUE as the empty message `HostWorkspaceSelectionBubble'."
  (zettel-workspace-wire--decode-empty "HostWorkspaceSelectionBubble" value))

;;;; ---- The remaining WatchHostWorkspace push arms ----

(defun zettel-workspace-wire-decode-host-workspace-transferred (value)
  "Decode VALUE as `HostWorkspaceTransferred', which carries nothing used: nil.
Its retired `reload_page' is still declared and ignored, because the first
deploy after its retirement hands over from a daemon that still sends it."
  (let ((object (zettel-workspace-wire--object "HostWorkspaceTransferred" value)))
    (zettel-workspace-wire--check-keys "HostWorkspaceTransferred" object '(reloadPage))
    nil))

(defun zettel-workspace-wire-decode-host-workspace-transfer-withdrawn (value)
  "Decode VALUE as the empty message `HostWorkspaceTransferWithdrawn'."
  (zettel-workspace-wire--decode-empty "HostWorkspaceTransferWithdrawn" value))

(defun zettel-workspace-wire-decode-host-workspace-reload-webapp (value)
  "Decode VALUE as `HostWorkspaceReloadWebapp', a plist `(:webapp-build)'.
`webapp_build' is OPTIONAL: unset means a reload of the workspace's page
alone, on the build it runs."
  (let ((object (zettel-workspace-wire--object "HostWorkspaceReloadWebapp" value)))
    (zettel-workspace-wire--check-keys "HostWorkspaceReloadWebapp" object '(webappBuild))
    (zettel-workspace-wire--decoded
     "HostWorkspaceReloadWebapp"
     (list :webapp-build (zettel-workspace-wire--decode-optional-string
                          "HostWorkspaceReloadWebapp" 'webappBuild object)))))

(defun zettel-workspace-wire-decode-host-open-in-editor (value)
  "Decode VALUE as `HostOpenInEditor', a plist `(:path :line)'.
`line' is 1-indexed and OPTIONAL: unset means the file's top, or a
directory."
  (let ((object (zettel-workspace-wire--object "HostOpenInEditor" value)))
    (zettel-workspace-wire--check-keys "HostOpenInEditor" object '(path line))
    (zettel-workspace-wire--decoded
     "HostOpenInEditor"
     (list :path (zettel-workspace-wire--decode-string "HostOpenInEditor" 'path object)
           :line (zettel-workspace-wire--decode-optional-uint32
                  "HostOpenInEditor" 'line object)))))

(defun zettel-workspace-wire-decode-open-in-editor-commit-log (value)
  "Decode VALUE as `OpenInEditorCommitLog'.
The plist is `(:repository-dir :branch :commit)'.  Every field is
required: the daemon relays a target it validated."
  (let ((object (zettel-workspace-wire--object "OpenInEditorCommitLog" value)))
    (zettel-workspace-wire--check-keys "OpenInEditorCommitLog" object '(repositoryDir branch commit))
    (zettel-workspace-wire--decoded
     "OpenInEditorCommitLog"
     (list :repository-dir (zettel-workspace-wire--decode-string "OpenInEditorCommitLog" 'repositoryDir object)
           :branch (zettel-workspace-wire--decode-string "OpenInEditorCommitLog" 'branch object)
           :commit (zettel-workspace-wire--decode-string "OpenInEditorCommitLog" 'commit object)))))

;;;; ---- Editor evaluation: the `evaluate' push and its answer ----
;;
;; editor_evaluation.proto.  The daemon pushes an agent's elisp on the host
;; stream with a token; the editor evaluates it in its one handler
;; (evaluate.el) and answers AnswerEditorEvaluation with the token, unchanged.

(defun zettel-workspace-wire-decode-editor-evaluation-token (value)
  "Decode VALUE as `EditorEvaluationToken', a plist (:value STRING).
The token is opaque to the editor, which only echoes it back."
  (let ((object (zettel-workspace-wire--object "EditorEvaluationToken" value)))
    (zettel-workspace-wire--check-keys "EditorEvaluationToken" object '(value))
    (zettel-workspace-wire--decoded
     "EditorEvaluationToken"
     (list :value (zettel-workspace-wire--decode-string "EditorEvaluationToken" 'value object)))))

(defun zettel-workspace-wire-encode-editor-evaluation-token (value)
  "Encode the `EditorEvaluationToken' plist VALUE (:value STRING)."
  (list (cons 'value (zettel-workspace-wire--encode-string
                      "EditorEvaluationToken" 'value (plist-get value :value)))))

(defun zettel-workspace-wire-decode-daemon-evaluate (value)
  "Decode VALUE as `DaemonEvaluate', a plist (:workspace :token :text).
The workspace is the REF of the one whose agent asked, held by this
editor or not.
The token is REQUIRED: an evaluation that cannot be answered is a breach."
  (let ((object (zettel-workspace-wire--object "DaemonEvaluate" value)))
    (zettel-workspace-wire--check-keys "DaemonEvaluate" object '(workspace token text))
    (zettel-workspace-wire--decoded
     "DaemonEvaluate"
     (list :workspace (zettel-workspace-wire--decode-message
                       "DaemonEvaluate" 'workspace object
                       #'zettel-workspace-wire-decode-workspace-ref)
           :token (zettel-workspace-wire--decode-message
                   "DaemonEvaluate" 'token object
                   #'zettel-workspace-wire-decode-editor-evaluation-token)
           :text (zettel-workspace-wire--decode-string "DaemonEvaluate" 'text object)))))

(defun zettel-workspace-wire--decode-workspace-event (message value)
  "Decode VALUE as MESSAGE, a daemon-stream event naming one workspace.
The plist (:workspace REF): the one shape a banner click, a rail click
and a made project share, each naming the workspace, held by this editor
or not.  The
workspace is REQUIRED: an event naming none switches nowhere."
  (let ((object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys message object '(workspace))
    (zettel-workspace-wire--decoded
     message
     (list :workspace (zettel-workspace-wire--decode-message
                       message 'workspace object
                       #'zettel-workspace-wire-decode-workspace-ref)))))

(defun zettel-workspace-wire-decode-daemon-workspace-notification-clicked (value)
  "Decode VALUE as `DaemonWorkspaceNotificationClicked', (:workspace REF).
The user clicked REF's desktop banner, held by this editor or not."
  (zettel-workspace-wire--decode-workspace-event "DaemonWorkspaceNotificationClicked" value))

(defun zettel-workspace-wire-decode-narrow-keys-to-selection (value)
  "Decode VALUE as the empty message `NarrowKeysToSelection'."
  (zettel-workspace-wire--decode-empty "NarrowKeysToSelection" value))

(defun zettel-workspace-wire-encode-narrow-keys-to-selection (value)
  "Encode VALUE as the empty message `NarrowKeysToSelection'."
  (zettel-workspace-wire--encode-empty "NarrowKeysToSelection" value))

(defun zettel-workspace-wire-decode-daemon-workspace-select-requested (value)
  "Decode VALUE as `DaemonWorkspaceSelectRequested', (:workspace REF).
The user clicked REF's row in a page's rail, held by this editor or not.
A shift-click carries `narrowKeys' (`NarrowKeysToSelection', empty: its
presence is the ask), decoded as `:narrow-keys t' after REF; a plain click
carries no `:narrow-keys'."
  (let* ((message "DaemonWorkspaceSelectRequested")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys message object '(workspace narrowKeys))
    (zettel-workspace-wire--decode-optional-message
     message 'narrowKeys object #'zettel-workspace-wire-decode-narrow-keys-to-selection)
    (zettel-workspace-wire--decoded
     message
     (append
      (list :workspace (zettel-workspace-wire--decode-message
                        message 'workspace object
                        #'zettel-workspace-wire-decode-workspace-ref))
      (when (zettel-workspace-wire--present-p object 'narrowKeys)
        (list :narrow-keys t))))))

(defun zettel-workspace-wire-decode-daemon-add-repository-requested (value)
  "Decode VALUE as the empty `DaemonAddRepositoryRequested'.
The sidebar's \"Add existing\" button was clicked: open the repository picker."
  (zettel-workspace-wire--decode-empty "DaemonAddRepositoryRequested" value))

(defun zettel-workspace-wire-decode-daemon-project-created (value)
  "Decode VALUE as `DaemonProjectCreated', (:workspace REF).
The sidebar's new-project form made a project; REF is its main worktree's
workspace, which this editor does not hold yet."
  (zettel-workspace-wire--decode-workspace-event "DaemonProjectCreated" value))

(defun zettel-workspace-wire-encode-editor-evaluation-value (value)
  "Encode the `EditorEvaluationValue' plist VALUE (:printed P :readable B).
An unreadable value omits `readable', its proto3 default."
  (append
   (list (cons 'printed (zettel-workspace-wire--encode-string
                         "EditorEvaluationValue" 'printed (plist-get value :printed))))
   (when (plist-get value :readable)
     (list (cons 'readable t)))))

(defun zettel-workspace-wire-encode-editor-evaluation-read-error (value)
  "Encode the `EditorEvaluationReadError' plist VALUE (:message M)."
  (list (cons 'message (zettel-workspace-wire--encode-string
                        "EditorEvaluationReadError" 'message (plist-get value :message)))))

(defun zettel-workspace-wire-encode-editor-evaluation-eval-error (value)
  "Encode the `EditorEvaluationEvalError' plist VALUE.
VALUE is (:error-symbol S :data-printed D :message M), each a string."
  (let ((message "EditorEvaluationEvalError"))
    (list (cons 'errorSymbol (zettel-workspace-wire--encode-string
                              message 'errorSymbol (plist-get value :error-symbol)))
          (cons 'dataPrinted (zettel-workspace-wire--encode-string
                              message 'dataPrinted (plist-get value :data-printed)))
          (cons 'message (zettel-workspace-wire--encode-string
                          message 'message (plist-get value :message))))))

(defun zettel-workspace-wire-encode-editor-evaluation-outcome (value)
  "Encode the `EditorEvaluationOutcome' plist VALUE.
VALUE is (:outcome ONEOF :messages LINES).
ONEOF's arm is `:value', `:read-error' or `:eval-error'; it is required.
LINES are the `*Messages*' lines the evaluation added, oldest first."
  (let ((message "EditorEvaluationOutcome")
        (lines (plist-get value :messages)))
    (append
     (zettel-workspace-wire--encode-oneof
      message 'outcome (plist-get value :outcome)
      '((:value value zettel-workspace-wire-encode-editor-evaluation-value)
        (:read-error readError zettel-workspace-wire-encode-editor-evaluation-read-error)
        (:eval-error evalError zettel-workspace-wire-encode-editor-evaluation-eval-error)))
     (when lines
       (list (cons 'messages
                   (zettel-workspace-wire--encode-repeated
                    message 'messages lines
                    (lambda (line) (zettel-workspace-wire--encode-string message 'messages line)))))))))

;;;; ---- AnswerEditorEvaluation ----

(defun zettel-workspace-wire-encode-answer-editor-evaluation-request (value)
  "Encode the AnswerEditorEvaluationRequest plist VALUE.
VALUE is (:workspace REF :token TOKEN :outcome OUTCOME), all required."
  (let ((message "AnswerEditorEvaluationRequest"))
    (dolist (field '((:workspace . workspace) (:token . token) (:outcome . outcome)))
      (unless (plist-get value (car field))
        (zettel-workspace-wire--fail message (cdr field) "required message field is absent")))
    (zettel-workspace-wire--encoded
     message
     (list (cons 'workspace (zettel-workspace-wire-encode-workspace-ref (plist-get value :workspace)))
           (cons 'token (zettel-workspace-wire-encode-editor-evaluation-token (plist-get value :token)))
           (cons 'outcome (zettel-workspace-wire-encode-editor-evaluation-outcome
                           (plist-get value :outcome)))))))

(defun zettel-workspace-wire-decode-answer-editor-evaluation-success (value)
  "Decode VALUE as the empty `AnswerEditorEvaluationSuccess'."
  (zettel-workspace-wire--decode-empty "AnswerEditorEvaluationSuccess" value))

(defun zettel-workspace-wire-decode-answer-editor-evaluation-unknown-token (value)
  "Decode VALUE as the empty `AnswerEditorEvaluationUnknownToken'."
  (zettel-workspace-wire--decode-empty "AnswerEditorEvaluationUnknownToken" value))

(defun zettel-workspace-wire-decode-answer-editor-evaluation-error (value)
  "Decode VALUE as `AnswerEditorEvaluationError', a plist (:cause ONEOF)."
  (let ((object (zettel-workspace-wire--object "AnswerEditorEvaluationError" value)))
    (zettel-workspace-wire--check-keys "AnswerEditorEvaluationError" object '(unknownToken))
    (zettel-workspace-wire--decoded
     "AnswerEditorEvaluationError"
     (list :cause (zettel-workspace-wire--decode-oneof
                   "AnswerEditorEvaluationError" 'cause object
                   '((unknownToken :unknown-token
                                   zettel-workspace-wire-decode-answer-editor-evaluation-unknown-token)))))))

(defun zettel-workspace-wire-decode-answer-editor-evaluation-response (value)
  "Decode VALUE as `AnswerEditorEvaluationResponse'.  THE ARM IS THE OUTCOME."
  (let ((object (zettel-workspace-wire--object "AnswerEditorEvaluationResponse" value)))
    (zettel-workspace-wire--check-keys "AnswerEditorEvaluationResponse" object '(success error))
    (zettel-workspace-wire--decoded
     "AnswerEditorEvaluationResponse"
     (zettel-workspace-wire--decode-oneof
      "AnswerEditorEvaluationResponse" 'result object
      '((success :success zettel-workspace-wire-decode-answer-editor-evaluation-success)
        (error :error zettel-workspace-wire-decode-answer-editor-evaluation-error))))))

;;;; ---- WatchHostWorkspace ----

(defun zettel-workspace-wire-encode-watch-host-workspace-request-workspace (value)
  "Encode `WatchHostWorkspaceRequest''s `workspace' field VALUE."
  (zettel-workspace-wire-encode-workspace-ref value))

(defun zettel-workspace-wire-encode-watch-host-workspace-request (value)
  "Encode the WatchHostWorkspaceRequest plist VALUE `(:workspace REF :editor ID)'.
ID is this Emacs process's identity (`zettel-workspace-editor-instance'): the
daemon keeps what this editor reports of the workspace's page only while
one of its own host streams of the workspace stands."
  (zettel-workspace-wire--require-fields "WatchHostWorkspaceRequest" value '(:workspace :editor))
  (zettel-workspace-wire--encoded
   "WatchHostWorkspaceRequest"
   (list (cons 'workspace
               (zettel-workspace-wire-encode-watch-host-workspace-request-workspace
                (plist-get value :workspace)))
         (cons 'editor (zettel-workspace-wire-encode-editor-instance (plist-get value :editor))))))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-host (value)
  "Decode the `host' push arm VALUE as a HostWorkspace."
  (zettel-workspace-wire-decode-host-workspace value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-final-response-clicked (value)
  "Decode the `final_response_clicked' push arm VALUE."
  (zettel-workspace-wire-decode-host-workspace-final-response-clicked value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-chat-text-highlighted (value)
  "Decode the `chat_text_highlighted' push arm VALUE."
  (zettel-workspace-wire-decode-host-workspace-chat-text-highlighted value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-response-text-highlighted (value)
  "Decode the `response_text_highlighted' push arm VALUE."
  (zettel-workspace-wire-decode-host-workspace-response-text-highlighted value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-response-question (value)
  "Decode the `response_question' push arm VALUE."
  (zettel-workspace-wire-decode-host-workspace-response-question value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-load-page-requested (value)
  "Decode the `load_page_requested' push arm VALUE."
  (zettel-workspace-wire-decode-host-workspace-load-page-requested value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-compose-entry (value)
  "Decode the `compose_entry' push arm VALUE."
  (zettel-workspace-wire-decode-host-workspace-compose-entry value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-mentions (value)
  "Decode the `mentions' push arm VALUE as its `(:commands :workspaces)' plist."
  (zettel-workspace-wire-decode-host-workspace-mentions value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-composer-selections (value)
  "Decode the `composer_selections' push arm VALUE as its
`(:commands :workspaces :channels)' plist."
  (zettel-workspace-wire-decode-host-composer-selections value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-mention-targets (value)
  "Decode the `mention_targets' push arm VALUE as its list of target plists."
  (zettel-workspace-wire-decode-workspace-mention-targets value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-selection (value)
  "Decode the `selection' push arm VALUE as its `(:kind KIND)' plist."
  (zettel-workspace-wire-decode-host-workspace-selection value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-transferred (value)
  "Decode the `transferred' push arm VALUE."
  (zettel-workspace-wire-decode-host-workspace-transferred value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-transfer-withdrawn (value)
  "Decode the `transfer_withdrawn' push arm VALUE."
  (zettel-workspace-wire-decode-host-workspace-transfer-withdrawn value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-reload-webapp (value)
  "Decode the `reload_webapp' push arm VALUE."
  (zettel-workspace-wire-decode-host-workspace-reload-webapp value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-open-in-editor (value)
  "Decode the `open_in_editor' push arm VALUE."
  (zettel-workspace-wire-decode-host-open-in-editor value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-open-commit-log (value)
  "Decode the `open_commit_log' push arm VALUE."
  (zettel-workspace-wire-decode-open-in-editor-commit-log value))

(defun zettel-workspace-wire-decode-open-in-editor-terminal-command (value)
  "Decode VALUE as `OpenInEditorTerminalCommand'.
Returns a plist (:command STRING)."
  (let ((object (zettel-workspace-wire--object "OpenInEditorTerminalCommand" value)))
    (zettel-workspace-wire--check-keys "OpenInEditorTerminalCommand" object '(command))
    (zettel-workspace-wire--decoded
     "OpenInEditorTerminalCommand"
     (list :command (zettel-workspace-wire--decode-string "OpenInEditorTerminalCommand" 'command object)))))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-run-in-terminal (value)
  "Decode the `run_in_terminal' push arm VALUE."
  (zettel-workspace-wire-decode-open-in-editor-terminal-command value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-ending (value)
  "Decode the `ending' push arm VALUE."
  (zettel-workspace-wire-decode-daemon-stream-ending value))

(defun zettel-workspace-wire-decode-watch-host-workspace-response-push (value)
  "Decode `WatchHostWorkspaceResponse''s `push' oneof from the object VALUE."
  (zettel-workspace-wire--decode-oneof
   "WatchHostWorkspaceResponse" 'push value
   '((host :host zettel-workspace-wire-decode-watch-host-workspace-response-host)
     (transferred :transferred
                  zettel-workspace-wire-decode-watch-host-workspace-response-transferred)
     (transferWithdrawn :transfer-withdrawn
                        zettel-workspace-wire-decode-watch-host-workspace-response-transfer-withdrawn)
     (reloadWebapp :reload-webapp
                   zettel-workspace-wire-decode-watch-host-workspace-response-reload-webapp)
     (openInEditor :open-in-editor
                   zettel-workspace-wire-decode-watch-host-workspace-response-open-in-editor)
     (openCommitLog :open-commit-log
                    zettel-workspace-wire-decode-watch-host-workspace-response-open-commit-log)
     (runInTerminal :run-in-terminal
                    zettel-workspace-wire-decode-watch-host-workspace-response-run-in-terminal)
     (ending :ending zettel-workspace-wire-decode-watch-host-workspace-response-ending)
     (selection :selection zettel-workspace-wire-decode-watch-host-workspace-response-selection)
     (mentions :mentions zettel-workspace-wire-decode-watch-host-workspace-response-mentions)
     (composerSelections :composer-selections
                         zettel-workspace-wire-decode-watch-host-workspace-response-composer-selections)
     (mentionTargets :mention-targets
                     zettel-workspace-wire-decode-watch-host-workspace-response-mention-targets)
     (finalResponseClicked :final-response-clicked
                           zettel-workspace-wire-decode-watch-host-workspace-response-final-response-clicked)
     (loadPageRequested :load-page-requested
                        zettel-workspace-wire-decode-watch-host-workspace-response-load-page-requested)
     (composeEntry :compose-entry
                   zettel-workspace-wire-decode-watch-host-workspace-response-compose-entry)
     (chatTextHighlighted :chat-text-highlighted
                          zettel-workspace-wire-decode-watch-host-workspace-response-chat-text-highlighted)
     (responseTextHighlighted :response-text-highlighted
                              zettel-workspace-wire-decode-watch-host-workspace-response-response-text-highlighted)
     (responseQuestion :response-question
                       zettel-workspace-wire-decode-watch-host-workspace-response-response-question))))

(defun zettel-workspace-wire-decode-watch-host-workspace-response (value)
  "Decode VALUE as `WatchHostWorkspaceResponse', the push oneof plist."
  (let ((object (zettel-workspace-wire--object "WatchHostWorkspaceResponse" value)))
    (zettel-workspace-wire--check-keys
     "WatchHostWorkspaceResponse" object
     '(host transferred reloadWebapp openInEditor openCommitLog runInTerminal ending selection
       finalResponseClicked loadPageRequested composeEntry chatTextHighlighted
       transferWithdrawn responseTextHighlighted responseQuestion mentions mentionTargets
       composerSelections))
    (zettel-workspace-wire--decoded
     "WatchHostWorkspaceResponse"
     (zettel-workspace-wire-decode-watch-host-workspace-response-push object))))

;;;; ---- RegisterWorkspace ----

(defun zettel-workspace-wire-encode-register-workspace-request (value)
  "Encode the RegisterWorkspaceRequest plist VALUE `(:dir)'.
A PATH, not an identity: the daemon normalizes it and mints the identity."
  (zettel-workspace-wire--encoded
   "RegisterWorkspaceRequest"
   (list (cons 'dir (zettel-workspace-wire--encode-string
                     "RegisterWorkspaceRequest" 'dir (plist-get value :dir))))))

(defun zettel-workspace-wire-decode-register-workspace-success-workspace (value)
  "Decode `RegisterWorkspaceSuccess''s `workspace' field VALUE."
  (zettel-workspace-wire-decode-workspace-ref value))

(defun zettel-workspace-wire-decode-register-workspace-success (value)
  "Decode VALUE as `RegisterWorkspaceSuccess'.
A plist `(:workspace REF)'."
  (let ((object (zettel-workspace-wire--object "RegisterWorkspaceSuccess" value)))
    (zettel-workspace-wire--check-keys "RegisterWorkspaceSuccess" object '(workspace))
    (zettel-workspace-wire--decoded
     "RegisterWorkspaceSuccess"
     (list :workspace (zettel-workspace-wire--decode-message
                       "RegisterWorkspaceSuccess" 'workspace object
                       #'zettel-workspace-wire-decode-register-workspace-success-workspace)))))

(defun zettel-workspace-wire-decode-register-workspace-not-a-worktree (value)
  "Decode VALUE as the empty message `RegisterWorkspaceNotAWorktree'.
The dir exists but is not a git worktree the daemon can adopt."
  (zettel-workspace-wire--decode-empty "RegisterWorkspaceNotAWorktree" value))

(defun zettel-workspace-wire-decode-register-workspace-error-not-a-worktree (value)
  "Decode RegisterWorkspaceError's `not_a_worktree' cause arm from VALUE."
  (zettel-workspace-wire-decode-register-workspace-not-a-worktree value))

(defun zettel-workspace-wire-decode-register-workspace-error-inside-temporary-directory (value)
  "Decode RegisterWorkspaceError's `inside_temporary_directory' cause arm.
The dir lies inside a temporary directory, which Zettel does not
register; VALUE carries the canonical `dir' and `temporary_root'."
  (zettel-workspace-wire-decode-inside-temporary-directory
   "RegisterWorkspaceInsideTemporaryDirectory" value))

(defun zettel-workspace-wire-decode-register-workspace-transferring-away (value)
  "Decode VALUE as `RegisterWorkspaceTransferringAway', a plist (`:address').
This daemon handed the workspace to its successor, where it registers;
dial `address'."
  (let ((object (zettel-workspace-wire--object "RegisterWorkspaceTransferringAway" value)))
    (zettel-workspace-wire--check-keys "RegisterWorkspaceTransferringAway" object '(address))
    (zettel-workspace-wire--decoded
     "RegisterWorkspaceTransferringAway"
     (list :address (zettel-workspace-wire--decode-string
                    "RegisterWorkspaceTransferringAway" 'address object)))))

(defun zettel-workspace-wire-decode-register-workspace-error-transferring-away (value)
  "Decode RegisterWorkspaceError's `transferring_away' cause arm from VALUE."
  (zettel-workspace-wire-decode-register-workspace-transferring-away value))

(defun zettel-workspace-wire-decode-register-workspace-error-cause (value)
  "Decode RegisterWorkspaceError's `cause' oneof from the object VALUE.
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((object (zettel-workspace-wire--object "RegisterWorkspaceError" value)))
    (zettel-workspace-wire--check-keys "RegisterWorkspaceError" object
                                 '(notAWorktree insideTemporaryDirectory parentNotOpen transferringAway))
    (zettel-workspace-wire--decode-oneof
     "RegisterWorkspaceError" 'cause object
     '((notAWorktree :not-a-worktree zettel-workspace-wire-decode-register-workspace-error-not-a-worktree)
       (insideTemporaryDirectory :inside-temporary-directory
                                 zettel-workspace-wire-decode-register-workspace-error-inside-temporary-directory)
       (parentNotOpen :parent-not-open zettel-workspace-wire-decode-workspace-parent-not-open)
       (transferringAway :transferring-away
                         zettel-workspace-wire-decode-register-workspace-error-transferring-away)))))

(defun zettel-workspace-wire-decode-register-workspace-error (value)
  "Decode VALUE as `RegisterWorkspaceError', a plist (:cause ONEOF)."
  (zettel-workspace-wire--decoded
   "RegisterWorkspaceError"
   (list :cause (zettel-workspace-wire-decode-register-workspace-error-cause value))))

(defun zettel-workspace-wire-decode-register-workspace-response-result (value)
  "Decode `RegisterWorkspaceResponse''s `result' oneof from the object VALUE."
  (zettel-workspace-wire--decode-oneof
   "RegisterWorkspaceResponse" 'result value
   '((success :success zettel-workspace-wire-decode-register-workspace-success)
     (error :error zettel-workspace-wire-decode-register-workspace-error))))

(defun zettel-workspace-wire-decode-register-workspace-response (value)
  "Decode VALUE as `RegisterWorkspaceResponse'.  THE ARM IS THE OUTCOME."
  (let ((object (zettel-workspace-wire--object "RegisterWorkspaceResponse" value)))
    (zettel-workspace-wire--check-keys "RegisterWorkspaceResponse" object '(success error))
    (zettel-workspace-wire--decoded
     "RegisterWorkspaceResponse"
     (zettel-workspace-wire-decode-register-workspace-response-result object))))

;;;; ---- RegisterWorkspaces ----

(defun zettel-workspace-wire-encode-register-workspaces-request (value)
  "Encode the RegisterWorkspacesRequest plist VALUE `(:dirs DIRS)'.
DIRS is the list of every directory re-announced in one call, PATHS the
daemon normalizes, in the order the answer\='s outcomes follow."
  (let ((message "RegisterWorkspacesRequest"))
    (zettel-workspace-wire--encoded
     message
     (list (cons 'dirs (zettel-workspace-wire--encode-repeated
                        message 'dirs (plist-get value :dirs)
                        (lambda (dir) (zettel-workspace-wire--encode-string message 'dirs dir))))))))

(defun zettel-workspace-wire-decode-register-workspaces-failed (value)
  "Decode VALUE as `RegisterWorkspacesFailed', a plist `(:cause TEXT)'.
The registration broke on the daemon\='s side; TEXT is for the record."
  (let ((object (zettel-workspace-wire--object "RegisterWorkspacesFailed" value)))
    (zettel-workspace-wire--check-keys "RegisterWorkspacesFailed" object '(cause))
    (list :cause (zettel-workspace-wire--decode-string "RegisterWorkspacesFailed" 'cause object))))

(defun zettel-workspace-wire-decode-register-workspaces-outcome (value)
  "Decode VALUE as `RegisterWorkspacesOutcome', `(:dir DIR :outcome ONEOF)'.
DIR echoes the request; THE ARM IS THE OUTCOME (`:registered',
`:refused' or `:failed'), and exactly one is set."
  (let* ((message "RegisterWorkspacesOutcome")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "RegisterWorkspacesOutcome" object '(dir registered refused failed))
    (zettel-workspace-wire--decoded
     message
     (list :dir (zettel-workspace-wire--decode-required-string message 'dir object)
           :outcome (zettel-workspace-wire--decode-oneof
                     message 'outcome object
                     '((registered :registered zettel-workspace-wire-decode-register-workspace-success)
                       (refused :refused zettel-workspace-wire-decode-register-workspace-error)
                       (failed :failed zettel-workspace-wire-decode-register-workspaces-failed)))))))

(defun zettel-workspace-wire-decode-register-workspaces-response (value)
  "Decode VALUE as `RegisterWorkspacesResponse', `(:outcomes OUTCOMES)'.
One outcome per requested dir, in request order; the batch itself has no
failure arm, since every failure is one dir\='s."
  (let ((object (zettel-workspace-wire--object "RegisterWorkspacesResponse" value)))
    (zettel-workspace-wire--check-keys "RegisterWorkspacesResponse" object '(outcomes))
    (zettel-workspace-wire--decoded
     "RegisterWorkspacesResponse"
     (list :outcomes (zettel-workspace-wire--decode-repeated
                      "RegisterWorkspacesResponse" 'outcomes object
                      #'zettel-workspace-wire-decode-register-workspaces-outcome)))))

;;;; ---- SelectWorkspace ----

(defun zettel-workspace-wire-encode-select-workspace-request-workspace (value)
  "Encode `SelectWorkspaceRequest''s `workspace' field VALUE."
  (zettel-workspace-wire-encode-workspace-ref value))

(defun zettel-workspace-wire-encode-select-workspace-request (value)
  "Encode the SelectWorkspaceRequest plist VALUE.
VALUE is `(:workspace REF :keep-selection-history BOOL
:switch-started-at-ms MS :narrow-keys BOOL
:rollback ROLLBACK)'.  A true `keep_selection_history'
marks a step of the recency walk; false is proto3's default and is omitted.
MS, the Unix-millisecond instant the user's switch began, is omitted when
nil: a select no keystroke began carries none.  A true `:narrow-keys' (the
select of a rail row's shift-click) sends `narrowKeys' as the empty
`NarrowKeysToSelection'; nil omits it.  ROLLBACK, when set, is a
`SelectionRollback' plist (`zettel-workspace-wire-encode-selection-rollback')."
  (zettel-workspace-wire--require-fields "SelectWorkspaceRequest" value '(:workspace))
  (let ((started (plist-get value :switch-started-at-ms)))
    (unless (or (null started) (integerp started))
      (zettel-workspace-wire--fail "SelectWorkspaceRequest" 'switchStartedAtMs
                             "not an integer"))
    (zettel-workspace-wire--encoded
     "SelectWorkspaceRequest"
     (append
      (list (cons 'workspace
                  (zettel-workspace-wire-encode-select-workspace-request-workspace
                   (plist-get value :workspace))))
      (when (plist-get value :keep-selection-history)
        (list (cons 'keepSelectionHistory t)))
      (when started
        (list (cons 'switchStartedAtMs started)))
      (when (plist-get value :narrow-keys)
        (list (cons 'narrowKeys (zettel-workspace-wire-encode-narrow-keys-to-selection nil))))
      (when (plist-get value :rollback)
        (list (cons 'rollback (zettel-workspace-wire-encode-selection-rollback
                               (plist-get value :rollback)))))))))

(defun zettel-workspace-wire-encode-selection-rollback (value)
  "Encode the SelectionRollback plist VALUE, `(:unshown REF :cause CAUSE)'.
CAUSE is `(:arm :no-perspective)' or `(:arm :switch-failed :value (:error
TEXT))', the editor's reason it could not show the workspace REF names."
  (zettel-workspace-wire--require-fields "SelectionRollback" value '(:unshown :cause))
  (let* ((cause (plist-get value :cause))
         (arm (pcase (plist-get cause :arm)
                (:no-perspective (cons 'noPerspective (zettel-workspace-wire--encode-empty "SelectionRollbackNoPerspective" nil)))
                (:switch-failed
                 (let ((text (plist-get (plist-get cause :value) :error)))
                   (unless (stringp text)
                     (zettel-workspace-wire--fail "SelectionRollbackSwitchFailed" 'error "not a string"))
                   (cons 'switchFailed (zettel-workspace-wire--encoded "SelectionRollbackSwitchFailed"
                                                                 (list (cons 'error text))))))
                (other (zettel-workspace-wire--fail "SelectionRollbackCause" 'cause
                                              (format "unknown arm %S" other))))))
    (zettel-workspace-wire--encoded
     "SelectionRollback"
     (list (cons 'unshown (zettel-workspace-wire-encode-workspace-ref (plist-get value :unshown)))
           (cons 'cause (zettel-workspace-wire--encoded "SelectionRollbackCause" (list arm)))))))

(defun zettel-workspace-wire-decode-select-workspace-success (value)
  "Decode VALUE as `SelectWorkspaceSuccess', `(:roster-revision N)'.
N is the roster revision the selection is in; a revision the wire omits is
zero, as proto3 writes it."
  (zettel-workspace-wire--decode-roster-revision-success "SelectWorkspaceSuccess" value))

(defun zettel-workspace-wire-decode-select-workspace-unknown-workspace (value)
  "Decode VALUE as the empty message `SelectWorkspaceUnknownWorkspace'.
The workspace id is not in the daemon's registry."
  (zettel-workspace-wire--decode-empty "SelectWorkspaceUnknownWorkspace" value))

(defun zettel-workspace-wire-decode-select-workspace-workspace-ref-mismatch (value)
  "Decode VALUE as `SelectWorkspaceWorkspaceRefMismatch', a plist (`:registry-
dir').
The echoed dir disagrees with the registry's dir for this id."
  (let ((object (zettel-workspace-wire--object "SelectWorkspaceWorkspaceRefMismatch" value)))
    (zettel-workspace-wire--check-keys "SelectWorkspaceWorkspaceRefMismatch" object '(registryDir))
    (zettel-workspace-wire--decoded
     "SelectWorkspaceWorkspaceRefMismatch"
     (list :registry-dir (zettel-workspace-wire--decode-string
                    "SelectWorkspaceWorkspaceRefMismatch" 'registryDir object)))))

(defun zettel-workspace-wire-decode-select-workspace-transferring-away (value)
  "Decode VALUE as `SelectWorkspaceTransferringAway', a plist (`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((object (zettel-workspace-wire--object "SelectWorkspaceTransferringAway" value)))
    (zettel-workspace-wire--check-keys "SelectWorkspaceTransferringAway" object '(address))
    (zettel-workspace-wire--decoded
     "SelectWorkspaceTransferringAway"
     (list :address (zettel-workspace-wire--decode-string
                    "SelectWorkspaceTransferringAway" 'address object)))))

(defun zettel-workspace-wire-decode-select-workspace-not-yet-adopted (value)
  "Decode VALUE as `SelectWorkspaceNotYetAdopted', `(:address A)'.
A joining daemon has not finished adopting this workspace yet."
  (zettel-workspace-wire-decode-not-yet-adopted "SelectWorkspaceNotYetAdopted" value))

(defun zettel-workspace-wire-decode-select-workspace-standing-down (value)
  "Decode VALUE as the empty message `SelectWorkspaceStandingDown'.
This daemon is standing down and starts no session; the selection is
recorded and the client re-asserts it on the daemon that serves next."
  (zettel-workspace-wire--decode-empty "SelectWorkspaceStandingDown" value))

(defun zettel-workspace-wire-decode-select-workspace-error-standing-down (value)
  "Decode SelectWorkspaceError's `standing_down' cause arm from VALUE."
  (zettel-workspace-wire-decode-select-workspace-standing-down value))

(defun zettel-workspace-wire-decode-select-workspace-error-unknown-workspace (value)
  "Decode SelectWorkspaceError's `unknown_workspace' cause arm from VALUE."
  (zettel-workspace-wire-decode-select-workspace-unknown-workspace value))

(defun zettel-workspace-wire-decode-select-workspace-error-workspace-ref-mismatch (value)
  "Decode SelectWorkspaceError's `workspace_ref_mismatch' cause arm from VALUE."
  (zettel-workspace-wire-decode-select-workspace-workspace-ref-mismatch value))

(defun zettel-workspace-wire-decode-select-workspace-error-transferring-away (value)
  "Decode SelectWorkspaceError's `transferring_away' cause arm from VALUE."
  (zettel-workspace-wire-decode-select-workspace-transferring-away value))

(defun zettel-workspace-wire-decode-select-workspace-error-not-yet-adopted (value)
  "Decode SelectWorkspaceError's `not_yet_adopted' cause arm from VALUE."
  (zettel-workspace-wire-decode-select-workspace-not-yet-adopted value))

(defun zettel-workspace-wire-decode-select-workspace-error-cause (value)
  "Decode SelectWorkspaceError's `cause' oneof from the object VALUE.
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((object (zettel-workspace-wire--object "SelectWorkspaceError" value)))
    (zettel-workspace-wire--check-keys "SelectWorkspaceError" object '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted standingDown))
    (zettel-workspace-wire--decode-oneof
     "SelectWorkspaceError" 'cause object
     '((unknownWorkspace :unknown-workspace zettel-workspace-wire-decode-select-workspace-error-unknown-workspace)
       (workspaceRefMismatch :workspace-ref-mismatch zettel-workspace-wire-decode-select-workspace-error-workspace-ref-mismatch)
       (transferringAway :transferring-away zettel-workspace-wire-decode-select-workspace-error-transferring-away)
       (notYetAdopted :not-yet-adopted zettel-workspace-wire-decode-select-workspace-error-not-yet-adopted)
       (standingDown :standing-down zettel-workspace-wire-decode-select-workspace-error-standing-down)))))

(defun zettel-workspace-wire-decode-select-workspace-error (value)
  "Decode VALUE as `SelectWorkspaceError', a plist (:cause ONEOF)."
  (zettel-workspace-wire--decoded
   "SelectWorkspaceError"
   (list :cause (zettel-workspace-wire-decode-select-workspace-error-cause value))))

(defun zettel-workspace-wire-decode-select-workspace-response-result (value)
  "Decode `SelectWorkspaceResponse''s `result' oneof from the object VALUE."
  (zettel-workspace-wire--decode-oneof
   "SelectWorkspaceResponse" 'result value
   '((success :success zettel-workspace-wire-decode-select-workspace-success)
     (error :error zettel-workspace-wire-decode-select-workspace-error))))

(defun zettel-workspace-wire-decode-select-workspace-response (value)
  "Decode VALUE as `SelectWorkspaceResponse'.  THE ARM IS THE OUTCOME."
  (let ((object (zettel-workspace-wire--object "SelectWorkspaceResponse" value)))
    (zettel-workspace-wire--check-keys "SelectWorkspaceResponse" object '(success error))
    (zettel-workspace-wire--decoded
     "SelectWorkspaceResponse"
     (zettel-workspace-wire-decode-select-workspace-response-result object))))

;;;; ---- The workspace-subject verbs' one shape ----

;; A WORKSPACE-SUBJECT VERB names one workspace and answers success or the
;; four refusals the daemon's subject guard raises (`subjectFor'): unknown
;; workspace, ref mismatch, transferring away, not yet adopted.  Every such
;; verb whose success is empty shares the codec below, named by its rpc
;; NAME, so no two copies of the same refusal decoding can drift.

(defun zettel-workspace-wire--encode-subject-request (name value)
  "Encode the NAME request plist VALUE `(:workspace REF)'.
NAME is the rpc's name, e.g. \"ReportPageUnloading\"."
  (let ((message (concat name "Request")))
    (zettel-workspace-wire--require-fields message value '(:workspace))
    (zettel-workspace-wire--encoded
     message
     (list (cons 'workspace (zettel-workspace-wire-encode-workspace-ref (plist-get value :workspace)))))))

(defun zettel-workspace-wire--decode-subject-string-refusal (message key field value)
  "Decode VALUE as MESSAGE, whose one string FIELD (wire KEY) is its fact."
  (let ((object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys message object (list key))
    (zettel-workspace-wire--decoded
     message (list field (zettel-workspace-wire--decode-string message key object)))))

(defun zettel-workspace-wire--decode-subject-error (name value)
  "Decode VALUE as the NAME rpc's Error, a plist (:cause ONEOF).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let* ((message (concat name "Error"))
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys
     message object '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted))
    (zettel-workspace-wire--decoded
     message
     (list :cause
           (zettel-workspace-wire--decode-oneof
            message 'cause object
            `((unknownWorkspace
               :unknown-workspace
               ,(lambda (v) (zettel-workspace-wire--decode-empty (concat name "UnknownWorkspace") v)))
              (workspaceRefMismatch
               :workspace-ref-mismatch
               ,(lambda (v) (zettel-workspace-wire--decode-subject-string-refusal
                             (concat name "WorkspaceRefMismatch") 'registryDir :registry-dir v)))
              (transferringAway
               :transferring-away
               ,(lambda (v) (zettel-workspace-wire--decode-subject-string-refusal
                             (concat name "TransferringAway") 'address :address v)))
              (notYetAdopted
               :not-yet-adopted
               ,(lambda (v) (zettel-workspace-wire-decode-not-yet-adopted (concat name "NotYetAdopted") v)))))))))

(defun zettel-workspace-wire--decode-subject-response (name value)
  "Decode VALUE as the NAME rpc's Response.  THE ARM IS THE OUTCOME.
The success arm is the empty NAME Success message."
  (let* ((message (concat name "Response"))
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys message object '(success error))
    (zettel-workspace-wire--decoded
     message
     (zettel-workspace-wire--decode-oneof
      message 'result object
      `((success :success ,(lambda (v) (zettel-workspace-wire--decode-empty (concat name "Success") v)))
        (error :error ,(lambda (v) (zettel-workspace-wire--decode-subject-error name v))))))))

;;;; ---- ReportPageUnloading ----

(defun zettel-workspace-wire-encode-report-page-unloading-request (value)
  "Encode the ReportPageUnloadingRequest plist VALUE `(:workspace REF)'.
Emacs's report that it is about to unload the workspace's page on purpose."
  (zettel-workspace-wire--encode-subject-request "ReportPageUnloading" value))

(defun zettel-workspace-wire-decode-report-page-unloading-response (value)
  "Decode VALUE as `ReportPageUnloadingResponse'.  THE ARM IS THE OUTCOME."
  (zettel-workspace-wire--decode-subject-response "ReportPageUnloading" value))

;;;; ---- ReportPageState ----

(defconst zettel-workspace-wire--page-load-reasons
  '((:shown shown "ReportPageStateLoadShown")
    (:allocated allocated "ReportPageStateLoadAllocated")
    (:slot slot "ReportPageStateLoadSlot")
    (:load-requested loadRequested "ReportPageStateLoadRequested")
    (:ungated ungated "ReportPageStateLoadUngated")
    (:held-before-reasons heldBeforeReasons "ReportPageStateLoadHeldBeforeReasons"))
  "Every `ReportPageStateLoadReason' arm: (KEYWORD WIRE-KEY MESSAGE).")

(defconst zettel-workspace-wire--page-unload-reasons
  '((:deallocated deallocated "ReportPageStateUnloadDeallocated")
    (:detached detached "ReportPageStateUnloadDetached")
    (:released released "ReportPageStateUnloadReleased"))
  "Every `ReportPageStateUnloadReason' arm: (KEYWORD WIRE-KEY MESSAGE).")

(defun zettel-workspace-wire--encode-page-reason (message-name reasons reason)
  "Encode REASON, a keyword of REASONS, as the reason oneof of MESSAGE-NAME."
  (let ((arm (assq reason reasons)))
    (unless arm
      (zettel-workspace-wire--fail message-name 'reason "unknown reason"))
    (zettel-workspace-wire--encoded
     message-name
     (list (cons (nth 1 arm) (zettel-workspace-wire--encode-empty (nth 2 arm) nil))))))

(defun zettel-workspace-wire-encode-page-web-process (pid)
  "Encode PID, a page view's web content process id, as `PageWebProcess'.
A pid that is not a positive integer is a caller defect and signals."
  (unless (and (integerp pid) (> pid 0))
    (zettel-workspace-wire--fail "PageWebProcess" 'pid (format "expected a positive integer, got %S" pid)))
  (zettel-workspace-wire--encoded "PageWebProcess" (list (cons 'pid pid))))

(defun zettel-workspace-wire-encode-report-page-state-request-report (value)
  "Encode `ReportPageStateRequest''s oneof `report' VALUE.
VALUE is `(:arm ARM :value REASON [:pid PID])': ARM `:loaded' or `:held'
with REASON a load reason (`:shown', `:allocated', `:slot',
`:load-requested', `:ungated', `:held-before-reasons' for `:held' only)
and PID the page view's web content process when it has one,
`:unloaded' with REASON an unload reason (`:deallocated', `:detached',
`:released'), or `:not-held' with REASON nil."
  (let* ((pid (plist-get value :pid))
         (load (lambda (message)
                 (lambda (reason)
                   (zettel-workspace-wire--encoded
                    message
                    (append
                     (list (cons 'reason (zettel-workspace-wire--encode-page-reason
                                          "ReportPageStateLoadReason"
                                          zettel-workspace-wire--page-load-reasons reason)))
                     (and pid (list (cons 'webProcess (zettel-workspace-wire-encode-page-web-process pid))))))))))
    (zettel-workspace-wire--encode-oneof
     "ReportPageStateRequest" 'report (list :arm (plist-get value :arm) :value (plist-get value :value))
     `((:loaded loaded ,(funcall load "ReportPageStateLoaded"))
       (:held held ,(funcall load "ReportPageStateHeld"))
       (:unloaded unloaded
                  ,(lambda (reason)
                     (zettel-workspace-wire--encoded
                      "ReportPageStateUnloaded"
                      (list (cons 'reason (zettel-workspace-wire--encode-page-reason
                                           "ReportPageStateUnloadReason"
                                           zettel-workspace-wire--page-unload-reasons reason))))))
       (:not-held notHeld ,(lambda (v) (zettel-workspace-wire--encode-empty "ReportPageStateNotHeld" v)))))))

(defun zettel-workspace-wire-encode-report-page-state-request (value)
  "Encode ReportPageStateRequest VALUE.
VALUE is `(:workspace REF :report REPORT :editor ID)'.
Emacs's report of whether its web view holds the workspace's page, and
why; REPORT is as
`zettel-workspace-wire-encode-report-page-state-request-report'
takes it, and ID is this Emacs process's identity
(`zettel-workspace-editor-instance'), so the report sets and forgets only this
editor's page."
  (zettel-workspace-wire--require-fields "ReportPageStateRequest" value '(:workspace :report :editor))
  (zettel-workspace-wire--encoded
   "ReportPageStateRequest"
   (append
    (cons (cons 'workspace (zettel-workspace-wire-encode-workspace-ref (plist-get value :workspace)))
          (zettel-workspace-wire-encode-report-page-state-request-report (plist-get value :report)))
    (list (cons 'editor (zettel-workspace-wire-encode-editor-instance (plist-get value :editor)))))))

(defun zettel-workspace-wire-decode-report-page-state-response (value)
  "Decode VALUE as `ReportPageStateResponse'.  THE ARM IS THE OUTCOME."
  (zettel-workspace-wire--decode-subject-response "ReportPageState" value))

;;;; ---- ReportUserInteraction ----

(defun zettel-workspace-wire-encode-user-interaction (value)
  "Encode VALUE, a keyword naming the user\='s act, as `UserInteraction'.
VALUE is `:feed-scrolled', `:composer-typed', `:feed-navigated' or
`:left-with-draft'; any
other is a caller defect and signals."
  (let ((arm (pcase value
               (:feed-scrolled '(feedScrolled . "UserInteractionFeedScrolled"))
               (:composer-typed '(composerTyped . "UserInteractionComposerTyped"))
               (:feed-navigated '(feedNavigated . "UserInteractionFeedNavigated"))
               (:left-with-draft '(leftWithDraft . "UserInteractionLeftWithDraft"))
               (_ (zettel-workspace-wire--fail "UserInteraction" 'kind
                                         (format "expected :feed-scrolled, :composer-typed, :feed-navigated or :left-with-draft, got %S" value))))))
    (zettel-workspace-wire--encoded
     "UserInteraction"
     (list (cons (car arm) (zettel-workspace-wire--encode-empty (cdr arm) nil))))))

(defun zettel-workspace-wire-encode-report-user-interaction-request (value)
  "Encode ReportUserInteractionRequest VALUE `(:workspace REF :interaction KIND)'.
The editor\='s report that the user interacted with the workspace; KIND is as
`zettel-workspace-wire-encode-user-interaction' takes it."
  (zettel-workspace-wire--require-fields "ReportUserInteractionRequest" value '(:workspace :interaction))
  (zettel-workspace-wire--encoded
   "ReportUserInteractionRequest"
   (list (cons 'workspace (zettel-workspace-wire-encode-workspace-ref (plist-get value :workspace)))
         (cons 'interaction (zettel-workspace-wire-encode-user-interaction (plist-get value :interaction))))))

(defun zettel-workspace-wire-decode-report-user-interaction-response (value)
  "Decode VALUE as `ReportUserInteractionResponse'.  THE ARM IS THE OUTCOME.
Recorded; the roster stream carries the row\='s viewed marker and recency."
  (zettel-workspace-wire--decode-subject-response "ReportUserInteraction" value))

;;;; ---- AdoptHostWorkspace ----

(defun zettel-workspace-wire-encode-adopt-host-workspace-request-workspace (value)
  "Encode `AdoptHostWorkspaceRequest''s `workspace' field VALUE."
  (zettel-workspace-wire-encode-workspace-ref value))

(defun zettel-workspace-wire-encode-adopt-host-workspace-request (value)
  "Encode the AdoptHostWorkspaceRequest plist VALUE `(:workspace REF)'.
The VERB identifies the participant — Emacs and the webview have sibling
adopt verbs — so nothing in the request self-declares the caller's kind."
  (zettel-workspace-wire--require-fields "AdoptHostWorkspaceRequest" value '(:workspace))
  (zettel-workspace-wire--encoded
   "AdoptHostWorkspaceRequest"
   (list (cons 'workspace
               (zettel-workspace-wire-encode-adopt-host-workspace-request-workspace
                (plist-get value :workspace))))))

(defun zettel-workspace-wire-decode-adopt-host-workspace-success (value)
  "Decode VALUE as the empty message `AdoptHostWorkspaceSuccess'.
Adoption is COMPLETE: re-subscribe the workspace's streams here now."
  (zettel-workspace-wire--decode-empty "AdoptHostWorkspaceSuccess" value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-unknown-workspace (value)
  "Decode VALUE as the empty message `AdoptHostWorkspaceUnknownWorkspace'.
The workspace id is not in the daemon's registry."
  (zettel-workspace-wire--decode-empty "AdoptHostWorkspaceUnknownWorkspace" value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-workspace-ref-mismatch (value)
  "Decode VALUE as `AdoptHostWorkspaceWorkspaceRefMismatch', a plist
(`:registry-dir').
The echoed dir disagrees with the registry's dir for this id."
  (let ((object (zettel-workspace-wire--object "AdoptHostWorkspaceWorkspaceRefMismatch" value)))
    (zettel-workspace-wire--check-keys "AdoptHostWorkspaceWorkspaceRefMismatch" object '(registryDir))
    (zettel-workspace-wire--decoded
     "AdoptHostWorkspaceWorkspaceRefMismatch"
     (list :registry-dir (zettel-workspace-wire--decode-string
                    "AdoptHostWorkspaceWorkspaceRefMismatch" 'registryDir object)))))

(defun zettel-workspace-wire-decode-adopt-host-workspace-transferring-away (value)
  "Decode VALUE as `AdoptHostWorkspaceTransferringAway', a plist (`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((object (zettel-workspace-wire--object "AdoptHostWorkspaceTransferringAway" value)))
    (zettel-workspace-wire--check-keys "AdoptHostWorkspaceTransferringAway" object '(address))
    (zettel-workspace-wire--decoded
     "AdoptHostWorkspaceTransferringAway"
     (list :address (zettel-workspace-wire--decode-string
                    "AdoptHostWorkspaceTransferringAway" 'address object)))))

(defun zettel-workspace-wire-decode-adopt-host-workspace-not-yet-adopted (value)
  "Decode VALUE as `AdoptHostWorkspaceNotYetAdopted', `(:address A)'.
A joining daemon has not finished adopting this workspace yet."
  (zettel-workspace-wire-decode-not-yet-adopted "AdoptHostWorkspaceNotYetAdopted" value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-no-transfer-announced (value)
  "Decode VALUE as the empty message `AdoptHostWorkspaceNoTransferAnnounced'.
No transfer was announced for this workspace."
  (zettel-workspace-wire--decode-empty "AdoptHostWorkspaceNoTransferAnnounced" value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-participant-not-expected (value)
  "Decode VALUE as the empty message `AdoptHostWorkspaceParticipantNotExpected'.
The caller's stream was not open at announcement."
  (zettel-workspace-wire--decode-empty "AdoptHostWorkspaceParticipantNotExpected" value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-transfer-deferred (value)
  "Decode VALUE as the empty message `AdoptHostWorkspaceTransferDeferred'.
The successor refused a mid-work adoption; the incumbent serves the
workspace until it is free and its next `transferred' push is the cue."
  (zettel-workspace-wire--decode-empty "AdoptHostWorkspaceTransferDeferred" value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-error-unknown-workspace (value)
  "Decode AdoptHostWorkspaceError's `unknown_workspace' cause arm from VALUE."
  (zettel-workspace-wire-decode-adopt-host-workspace-unknown-workspace value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-error-workspace-ref-mismatch (value)
  "Decode AdoptHostWorkspaceError's `workspace_ref_mismatch' cause arm from
VALUE."
  (zettel-workspace-wire-decode-adopt-host-workspace-workspace-ref-mismatch value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-error-transferring-away (value)
  "Decode AdoptHostWorkspaceError's `transferring_away' cause arm from VALUE."
  (zettel-workspace-wire-decode-adopt-host-workspace-transferring-away value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-error-not-yet-adopted (value)
  "Decode AdoptHostWorkspaceError's `not_yet_adopted' cause arm from VALUE."
  (zettel-workspace-wire-decode-adopt-host-workspace-not-yet-adopted value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-error-no-transfer-announced (value)
  "Decode AdoptHostWorkspaceError's `no_transfer_announced' cause arm from
VALUE."
  (zettel-workspace-wire-decode-adopt-host-workspace-no-transfer-announced value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-error-participant-not-expected (value)
  "Decode AdoptHostWorkspaceError's `participant_not_expected' cause arm from
VALUE."
  (zettel-workspace-wire-decode-adopt-host-workspace-participant-not-expected value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-error-transfer-deferred (value)
  "Decode AdoptHostWorkspaceError's `transfer_deferred' cause arm from VALUE."
  (zettel-workspace-wire-decode-adopt-host-workspace-transfer-deferred value))

(defun zettel-workspace-wire-decode-adopt-host-workspace-error-cause (value)
  "Decode AdoptHostWorkspaceError's `cause' oneof from the object VALUE.
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((object (zettel-workspace-wire--object "AdoptHostWorkspaceError" value)))
    (zettel-workspace-wire--check-keys "AdoptHostWorkspaceError" object '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted noTransferAnnounced participantNotExpected transferDeferred))
    (zettel-workspace-wire--decode-oneof
     "AdoptHostWorkspaceError" 'cause object
     '((unknownWorkspace :unknown-workspace zettel-workspace-wire-decode-adopt-host-workspace-error-unknown-workspace)
       (workspaceRefMismatch :workspace-ref-mismatch zettel-workspace-wire-decode-adopt-host-workspace-error-workspace-ref-mismatch)
       (transferringAway :transferring-away zettel-workspace-wire-decode-adopt-host-workspace-error-transferring-away)
       (notYetAdopted :not-yet-adopted zettel-workspace-wire-decode-adopt-host-workspace-error-not-yet-adopted)
       (noTransferAnnounced :no-transfer-announced zettel-workspace-wire-decode-adopt-host-workspace-error-no-transfer-announced)
       (participantNotExpected :participant-not-expected zettel-workspace-wire-decode-adopt-host-workspace-error-participant-not-expected)
       (transferDeferred :transfer-deferred zettel-workspace-wire-decode-adopt-host-workspace-error-transfer-deferred)))))

(defun zettel-workspace-wire-decode-adopt-host-workspace-error (value)
  "Decode VALUE as `AdoptHostWorkspaceError', a plist (:cause ONEOF)."
  (zettel-workspace-wire--decoded
   "AdoptHostWorkspaceError"
   (list :cause (zettel-workspace-wire-decode-adopt-host-workspace-error-cause value))))

(defun zettel-workspace-wire-decode-adopt-host-workspace-response-result (value)
  "Decode `AdoptHostWorkspaceResponse''s `result' oneof from the object VALUE."
  (zettel-workspace-wire--decode-oneof
   "AdoptHostWorkspaceResponse" 'result value
   '((success :success zettel-workspace-wire-decode-adopt-host-workspace-success)
     (error :error zettel-workspace-wire-decode-adopt-host-workspace-error))))

(defun zettel-workspace-wire-decode-adopt-host-workspace-response (value)
  "Decode VALUE as `AdoptHostWorkspaceResponse'.  THE ARM IS THE OUTCOME."
  (let ((object (zettel-workspace-wire--object "AdoptHostWorkspaceResponse" value)))
    (zettel-workspace-wire--check-keys "AdoptHostWorkspaceResponse" object '(success error))
    (zettel-workspace-wire--decoded
     "AdoptHostWorkspaceResponse"
     (zettel-workspace-wire-decode-adopt-host-workspace-response-result object))))

;;;; ---- WatchDaemon ----

;;;; ---- EditorFocus ----

(defun zettel-workspace-wire-encode-editor-focus-focused (value)
  "Encode the empty message `EditorFocusFocused' from VALUE."
  (zettel-workspace-wire--encode-empty "EditorFocusFocused" value))

(defun zettel-workspace-wire-encode-editor-focus-unfocused (value)
  "Encode the empty message `EditorFocusUnfocused' from VALUE."
  (zettel-workspace-wire--encode-empty "EditorFocusUnfocused" value))

(defun zettel-workspace-wire-encode-editor-focus (value)
  "Encode `EditorFocus' from VALUE, the oneof plist `(:arm :focused)' or
`(:arm :unfocused)'.  THE ARM IS THE FOCUS, and it is REQUIRED: a focus
naming neither is refused HERE, before anything is sent."
  (zettel-workspace-wire--encoded
   "EditorFocus"
   (zettel-workspace-wire--encode-oneof
    "EditorFocus" 'focus value
    '((:focused focused zettel-workspace-wire-encode-editor-focus-focused)
      (:unfocused unfocused zettel-workspace-wire-encode-editor-focus-unfocused)))))

(defun zettel-workspace-wire-editor-focus (focused)
  "Answer the `EditorFocus' oneof plist for FOCUSED, non-nil or nil."
  (list :arm (if focused :focused :unfocused)))

;;;; ---- ReportEditorFocus ----

(defun zettel-workspace-wire-encode-report-editor-focus-request (value)
  "Encode the ReportEditorFocusRequest plist VALUE `(:focus F)'.
The focus is REQUIRED."
  (zettel-workspace-wire--require-fields "ReportEditorFocusRequest" value '(:focus))
  (zettel-workspace-wire--encoded
   "ReportEditorFocusRequest"
   (list (cons 'focus (zettel-workspace-wire-encode-editor-focus
                       (plist-get value :focus))))))

(defun zettel-workspace-wire-decode-report-editor-focus-no-gain (value)
  "Decode VALUE as the empty `ReportEditorFocusNoGain'.
The report was no focus gain, so it claimed nothing."
  (zettel-workspace-wire--decode-empty "ReportEditorFocusNoGain" value))

(defun zettel-workspace-wire-decode-report-editor-focus-nothing-held (value)
  "Decode VALUE as the empty `ReportEditorFocusNothingHeld'.
The report was a gain and the daemon held no banner."
  (zettel-workspace-wire--decode-empty "ReportEditorFocusNothingHeld" value))

(defun zettel-workspace-wire-decode-report-editor-focus-banner-claimed (value)
  "Decode VALUE as `ReportEditorFocusBannerClaimed', a plist (:workspace REF).
REF is the newest held banner's workspace, which Emacs selects."
  (let ((object (zettel-workspace-wire--object "ReportEditorFocusBannerClaimed" value)))
    (zettel-workspace-wire--check-keys "ReportEditorFocusBannerClaimed" object '(workspace))
    (zettel-workspace-wire--decoded
     "ReportEditorFocusBannerClaimed"
     (list :workspace (zettel-workspace-wire--decode-message
                       "ReportEditorFocusBannerClaimed" 'workspace object
                       #'zettel-workspace-wire-decode-workspace-ref)))))

(defun zettel-workspace-wire-decode-report-editor-focus-success-claim (value)
  "Decode `ReportEditorFocusSuccess''s `claim' oneof from the object VALUE."
  (zettel-workspace-wire--decode-oneof
   "ReportEditorFocusSuccess" 'claim value
   '((noGain :no-gain zettel-workspace-wire-decode-report-editor-focus-no-gain)
     (nothingHeld :nothing-held zettel-workspace-wire-decode-report-editor-focus-nothing-held)
     (banner :banner zettel-workspace-wire-decode-report-editor-focus-banner-claimed))))

(defun zettel-workspace-wire-decode-report-editor-focus-success (value)
  "Decode VALUE as `ReportEditorFocusSuccess', a plist (:claim ONEOF).
THE ARM IS THE ANSWER: `:banner' names the workspace a focus gain claimed,
`:nothing-held' and `:no-gain' name nothing."
  (let ((object (zettel-workspace-wire--object "ReportEditorFocusSuccess" value)))
    (zettel-workspace-wire--check-keys "ReportEditorFocusSuccess" object '(noGain nothingHeld banner))
    (zettel-workspace-wire--decoded
     "ReportEditorFocusSuccess"
     (list :claim (zettel-workspace-wire-decode-report-editor-focus-success-claim object)))))

(defun zettel-workspace-wire-decode-report-editor-focus-no-emacs-stream (value)
  "Decode VALUE as the empty `ReportEditorFocusNoEmacsStream'."
  (zettel-workspace-wire--decode-empty "ReportEditorFocusNoEmacsStream" value))

(defun zettel-workspace-wire-decode-report-editor-focus-error-cause (value)
  "Decode `ReportEditorFocusError''s `cause' oneof from the object VALUE."
  (zettel-workspace-wire--decode-oneof
   "ReportEditorFocusError" 'cause value
   '((noEmacsStream :no-emacs-stream
                    zettel-workspace-wire-decode-report-editor-focus-no-emacs-stream))))

(defun zettel-workspace-wire-decode-report-editor-focus-error (value)
  "Decode VALUE as `ReportEditorFocusError', a plist (:cause ONEOF)."
  (let ((object (zettel-workspace-wire--object "ReportEditorFocusError" value)))
    (zettel-workspace-wire--check-keys "ReportEditorFocusError" object '(noEmacsStream))
    (zettel-workspace-wire--decoded
     "ReportEditorFocusError"
     (list :cause (zettel-workspace-wire-decode-report-editor-focus-error-cause object)))))

(defun zettel-workspace-wire-decode-report-editor-focus-response-result (value)
  "Decode `ReportEditorFocusResponse''s `result' oneof from the object VALUE."
  (zettel-workspace-wire--decode-oneof
   "ReportEditorFocusResponse" 'result value
   '((success :success zettel-workspace-wire-decode-report-editor-focus-success)
     (error :error zettel-workspace-wire-decode-report-editor-focus-error))))

(defun zettel-workspace-wire-decode-report-editor-focus-response (value)
  "Decode VALUE as `ReportEditorFocusResponse'.  THE ARM IS THE OUTCOME."
  (let ((object (zettel-workspace-wire--object "ReportEditorFocusResponse" value)))
    (zettel-workspace-wire--check-keys "ReportEditorFocusResponse" object '(success error))
    (zettel-workspace-wire--decoded
     "ReportEditorFocusResponse"
     (zettel-workspace-wire-decode-report-editor-focus-response-result object))))

(defun zettel-workspace-wire-encode-editor-instance (value)
  "Encode `EditorInstance' from the string VALUE, this Emacs process's identity.
REQUIRED and never empty wherever Emacs names itself (its daemon stream,
its host streams, its page reports): an empty one is refused HERE, before
anything is sent."
  (zettel-workspace-wire--require-string "EditorInstance" 'value value)
  (zettel-workspace-wire--encoded
   "EditorInstance"
   (list (cons 'value (zettel-workspace-wire--encode-string "EditorInstance" 'value value)))))

(defun zettel-workspace-wire-encode-watch-daemon-emacs (value)
  "Encode `WatchDaemonEmacs' from VALUE.
VALUE is the plist `(:elisp-build BUILD :focus F :instance I)', plus the
OPTIONAL `:pid' PID of this Emacs process, which the daemon measures in its
process metrics while the stream stands
\(`zettel-workspace-wire-encode-editor-process').
The build is REQUIRED and never empty: a watch without it is refused,
because a deploy could not tell whether this Emacs runs the checkout's
elisp.  An empty one is refused HERE, before anything is sent.  The focus
is REQUIRED too: the daemon decides every desktop banner on it from the
stream's first instant (`zettel-workspace-wire-encode-editor-focus').  So is the
INSTANCE, this Emacs process's identity, the same on every stream it
opens: a new one is how the daemon tells a full Emacs restart from a
reconnect (`zettel-workspace-wire-encode-editor-instance')."
  (let ((build (plist-get value :elisp-build)))
    (zettel-workspace-wire--require-string "WatchDaemonEmacs" 'elispBuild build)
    (zettel-workspace-wire--require-fields "WatchDaemonEmacs" value '(:focus :instance))
    (zettel-workspace-wire--encoded
     "WatchDaemonEmacs"
     (append
      (list (cons 'elispBuild (zettel-workspace-wire--encode-string
                               "WatchDaemonEmacs" 'elispBuild build))
            (cons 'focus (zettel-workspace-wire-encode-editor-focus
                          (plist-get value :focus)))
            (cons 'instance (zettel-workspace-wire-encode-editor-instance
                             (plist-get value :instance))))
      (when (plist-member value :pid)
        (list (cons 'process (zettel-workspace-wire-encode-editor-process
                              (plist-get value :pid)))))))))

(defun zettel-workspace-wire-encode-editor-process (pid)
  "Encode `EditorProcess' from PID, this Emacs's process id.
A pid that is not a positive integer is refused HERE, before anything is sent."
  (unless (and (integerp pid) (> pid 0))
    (zettel-workspace-wire--fail "EditorProcess" 'pid "not a positive integer"))
  (zettel-workspace-wire--encoded "EditorProcess" (list (cons 'pid pid))))

(defun zettel-workspace-wire-encode-watch-daemon-request-emacs (value)
  "Encode `WatchDaemonRequest''s `emacs' client arm from VALUE."
  (zettel-workspace-wire-encode-watch-daemon-emacs value))

(defun zettel-workspace-wire-encode-watch-daemon-request (value)
  "Encode the WatchDaemonRequest from VALUE `(:client ONEOF)'.
THE ARM IS THE CLIENT, and it is REQUIRED.  Emacs only ever connects as
`emacs', stating the elisp it has loaded; the `webview' arm is a
browser's, so this codec has no spelling for it and refuses it as an
unknown arm."
  (zettel-workspace-wire--encoded
   "WatchDaemonRequest"
   (zettel-workspace-wire--encode-oneof
    "WatchDaemonRequest" 'client (plist-get value :client)
    '((:emacs emacs zettel-workspace-wire-encode-watch-daemon-request-emacs)))))

(defun zettel-workspace-wire-decode-daemon-shutdown-self-merge-rollout (value)
  "Decode VALUE as the empty `DaemonShutdownSelfMergeRollout'."
  (zettel-workspace-wire--decode-empty "DaemonShutdownSelfMergeRollout" value))

(defun zettel-workspace-wire-decode-daemon-shutdown-scheduled-drain-reason (value)
  "Decode `DaemonShutdownScheduledDrain''s `reason' field VALUE."
  (zettel-workspace-wire-decode-drain-reason value))

(defun zettel-workspace-wire-decode-daemon-shutdown-scheduled-drain (value)
  "Decode VALUE as `DaemonShutdownScheduledDrain', a plist `(:reason)'."
  (let ((object (zettel-workspace-wire--object "DaemonShutdownScheduledDrain" value)))
    (zettel-workspace-wire--check-keys "DaemonShutdownScheduledDrain" object '(reason))
    (zettel-workspace-wire--decoded
     "DaemonShutdownScheduledDrain"
     (list :reason (zettel-workspace-wire--decode-message
                    "DaemonShutdownScheduledDrain" 'reason object
                    #'zettel-workspace-wire-decode-daemon-shutdown-scheduled-drain-reason)))))

(defun zettel-workspace-wire-decode-daemon-shutdown-immediate-reason (value)
  "Decode `DaemonShutdownImmediate''s `reason' field VALUE."
  (zettel-workspace-wire-decode-drain-reason value))

(defun zettel-workspace-wire-decode-daemon-shutdown-immediate (value)
  "Decode VALUE as `DaemonShutdownImmediate', a plist `(:reason)'."
  (let ((object (zettel-workspace-wire--object "DaemonShutdownImmediate" value)))
    (zettel-workspace-wire--check-keys "DaemonShutdownImmediate" object '(reason))
    (zettel-workspace-wire--decoded
     "DaemonShutdownImmediate"
     (list :reason (zettel-workspace-wire--decode-message
                    "DaemonShutdownImmediate" 'reason object
                    #'zettel-workspace-wire-decode-daemon-shutdown-immediate-reason)))))

(defun zettel-workspace-wire-decode-daemon-shutdown-cause-kind (value)
  "Decode `DaemonShutdownCause''s `kind' oneof from the object VALUE."
  (zettel-workspace-wire--decode-oneof
   "DaemonShutdownCause" 'kind value
   '((selfMergeRollout :self-merge-rollout
                       zettel-workspace-wire-decode-daemon-shutdown-self-merge-rollout)
     (scheduledDrain :scheduled-drain
                     zettel-workspace-wire-decode-daemon-shutdown-scheduled-drain)
     (immediate :immediate zettel-workspace-wire-decode-daemon-shutdown-immediate))))

(defun zettel-workspace-wire-decode-daemon-shutdown-cause (value)
  "Decode VALUE as `DaemonShutdownCause'.  THE ARM IS THE CAUSE."
  (let ((object (zettel-workspace-wire--object "DaemonShutdownCause" value)))
    (zettel-workspace-wire--check-keys
     "DaemonShutdownCause" object '(selfMergeRollout scheduledDrain immediate))
    (zettel-workspace-wire--decoded
     "DaemonShutdownCause"
     (zettel-workspace-wire-decode-daemon-shutdown-cause-kind object))))

(defun zettel-workspace-wire-decode-daemon-shutdown-announced-cause (value)
  "Decode `DaemonShutdownAnnounced''s `cause' field VALUE."
  (zettel-workspace-wire-decode-daemon-shutdown-cause value))

(defun zettel-workspace-wire-decode-daemon-shutdown-announced (value)
  "Decode VALUE as `DaemonShutdownAnnounced'.
Returns `(:address A-or-nil :cause ONEOF :expected-outage-ms N
:minted-at-ms N)'.  An UNSET address is a PLAIN BOUNCE: no successor is
up, so the client waits out the outage instead of dual-attaching."
  (let ((object (zettel-workspace-wire--object "DaemonShutdownAnnounced" value)))
    (zettel-workspace-wire--check-keys
     "DaemonShutdownAnnounced" object '(address cause expectedOutageMs mintedAtMs))
    (zettel-workspace-wire--decoded
     "DaemonShutdownAnnounced"
     (list :address (zettel-workspace-wire--decode-optional-string
                     "DaemonShutdownAnnounced" 'address object)
           :cause (zettel-workspace-wire--decode-message
                   "DaemonShutdownAnnounced" 'cause object
                   #'zettel-workspace-wire-decode-daemon-shutdown-announced-cause)
           :expected-outage-ms (zettel-workspace-wire--decode-int64
                                "DaemonShutdownAnnounced" 'expectedOutageMs object)
           :minted-at-ms (zettel-workspace-wire--decode-int64
                          "DaemonShutdownAnnounced" 'mintedAtMs object)))))

(defun zettel-workspace-wire-decode-daemon-drain-scheduled-reason (value)
  "Decode `DaemonDrainScheduled''s `reason' field VALUE."
  (zettel-workspace-wire-decode-drain-reason value))

(defun zettel-workspace-wire-decode-daemon-drain-scheduled (value)
  "Decode VALUE as `DaemonDrainScheduled', a plist `(:at-ms :reason)'.
The standing schedule, re-pushed to late subscribers."
  (let ((object (zettel-workspace-wire--object "DaemonDrainScheduled" value)))
    (zettel-workspace-wire--check-keys "DaemonDrainScheduled" object '(atMs reason))
    (zettel-workspace-wire--decoded
     "DaemonDrainScheduled"
     (list :at-ms (zettel-workspace-wire--decode-int64 "DaemonDrainScheduled" 'atMs object)
           :reason (zettel-workspace-wire--decode-message
                    "DaemonDrainScheduled" 'reason object
                    #'zettel-workspace-wire-decode-daemon-drain-scheduled-reason)))))

(defun zettel-workspace-wire-decode-daemon-elisp-current (value)
  "Decode VALUE as `DaemonElispCurrent', a plist `(:build)'.
The build is REQUIRED: it is the checkout\='s elisp build this Emacs\='s
was found to match, and an empty one is a contract breach, never a
verdict to accept the link on."
  (let ((object (zettel-workspace-wire--object "DaemonElispCurrent" value)))
    (zettel-workspace-wire--check-keys "DaemonElispCurrent" object '(build))
    (let ((build (zettel-workspace-wire--decode-string "DaemonElispCurrent" 'build object)))
      (zettel-workspace-wire--require-string "DaemonElispCurrent" 'build build)
      (zettel-workspace-wire--decoded "DaemonElispCurrent" (list :build build)))))

(defun zettel-workspace-wire-decode-daemon-reload-elisp (value)
  "Decode VALUE as `DaemonReloadElisp', a plist `(:module-root :build)'.
BOTH ARE REQUIRED: the root is what Emacs checks against its own before it
loads anything, and the build is what it reports from then on.  An empty
one is a contract breach, never a reload to attempt."
  (let ((object (zettel-workspace-wire--object "DaemonReloadElisp" value)))
    (zettel-workspace-wire--check-keys "DaemonReloadElisp" object '(moduleRoot build))
    (let ((root (zettel-workspace-wire--decode-string "DaemonReloadElisp" 'moduleRoot object))
          (build (zettel-workspace-wire--decode-string "DaemonReloadElisp" 'build object)))
      (zettel-workspace-wire--require-string "DaemonReloadElisp" 'moduleRoot root)
      (zettel-workspace-wire--require-string "DaemonReloadElisp" 'build build)
      (zettel-workspace-wire--decoded
       "DaemonReloadElisp"
       (list :module-root root :build build)))))

(defun zettel-workspace-wire-decode-daemon-reload-webhost (value)
  "Decode VALUE as `DaemonReloadWebhost', a plist `(:build)'.
The build is REQUIRED: it is what the host is reloaded onto, and an empty
one is a contract breach, never a reload to attempt."
  (let ((object (zettel-workspace-wire--object "DaemonReloadWebhost" value)))
    (zettel-workspace-wire--check-keys "DaemonReloadWebhost" object '(build))
    (zettel-workspace-wire--decoded
     "DaemonReloadWebhost"
     (list :build (zettel-workspace-wire--decode-required-string "DaemonReloadWebhost" 'build object)))))

(defun zettel-workspace-wire-decode-daemon-drain-cancelled (value)
  "Decode VALUE as the empty `DaemonDrainCancelled' — presence is the fact."
  (zettel-workspace-wire--decode-empty "DaemonDrainCancelled" value))

;;;; ---- ReportRecencyReach ----

(defun zettel-workspace-wire--encode-recency-reach-presses (message-name value)
  "Encode VALUE `(:presses N)' as MESSAGE-NAME, N a positive integer."
  (let ((presses (plist-get value :presses)))
    (unless (and (integerp presses) (> presses 0))
      (zettel-workspace-wire--fail message-name 'presses "expected a positive integer"))
    (zettel-workspace-wire--encoded message-name (list (cons 'presses presses)))))

(defun zettel-workspace-wire-encode-recency-reach (value)
  "Encode VALUE as `RecencyReach': `(:workspace REF :direction D)'.
D is `(:arm :older|:newer :value (:presses N))', the chord that reaches
the workspace's tab in fewer presses and how many."
  (zettel-workspace-wire--require-fields "RecencyReach" value '(:workspace))
  (zettel-workspace-wire--encoded
   "RecencyReach"
   (cons (cons 'workspace (zettel-workspace-wire-encode-workspace-ref (plist-get value :workspace)))
         (zettel-workspace-wire--encode-oneof
          "RecencyReach" 'direction (plist-get value :direction)
          `((:older older ,(lambda (v) (zettel-workspace-wire--encode-recency-reach-presses "RecencyReachOlder" v)))
            (:newer newer ,(lambda (v) (zettel-workspace-wire--encode-recency-reach-presses "RecencyReachNewer" v))))))))

(defun zettel-workspace-wire-encode-report-recency-reach-request (value)
  "Encode ReportRecencyReachRequest VALUE `(:reaches REACHES)'.
REACHES is a list of `RecencyReach' plists, replacing the daemon's whole
reach; nil reports that no tab has one."
  (zettel-workspace-wire--encoded
   "ReportRecencyReachRequest"
   (list (cons 'reaches (zettel-workspace-wire--encode-repeated
                         "ReportRecencyReachRequest" 'reaches (plist-get value :reaches)
                         #'zettel-workspace-wire-encode-recency-reach)))))

(defun zettel-workspace-wire-decode-report-recency-reach-error (value)
  "Decode VALUE as `ReportRecencyReachError', a plist (:cause ONEOF)."
  (let ((object (zettel-workspace-wire--object "ReportRecencyReachError" value)))
    (zettel-workspace-wire--check-keys "ReportRecencyReachError" object '(noEmacsStream))
    (zettel-workspace-wire--decoded
     "ReportRecencyReachError"
     (list :cause (zettel-workspace-wire--decode-oneof
                   "ReportRecencyReachError" 'cause object
                   `((noEmacsStream :no-emacs-stream
                                    ,(lambda (v) (zettel-workspace-wire--decode-empty
                                                  "ReportRecencyReachNoEmacsStream" v)))))))))

(defun zettel-workspace-wire-decode-report-recency-reach-response (value)
  "Decode VALUE as `ReportRecencyReachResponse'.  THE ARM IS THE OUTCOME.
Success is empty; the error names its cause: no Emacs stream stands."
  (let ((object (zettel-workspace-wire--object "ReportRecencyReachResponse" value)))
    (zettel-workspace-wire--check-keys "ReportRecencyReachResponse" object '(success error))
    (zettel-workspace-wire--decoded
     "ReportRecencyReachResponse"
     (zettel-workspace-wire--decode-oneof
      "ReportRecencyReachResponse" 'result object
      `((success :success ,(lambda (v) (zettel-workspace-wire--decode-empty "ReportRecencyReachSuccess" v)))
        (error :error zettel-workspace-wire-decode-report-recency-reach-error))))))

;;;; ---- Workspace-mutation progress ------------------------------------

(defun zettel-workspace-wire-decode-workspace-create-stage-deriving-name (value)
  "Decode VALUE as the empty `WorkspaceCreateStageDerivingName'."
  (zettel-workspace-wire--decode-empty "WorkspaceCreateStageDerivingName" value))

(defun zettel-workspace-wire-decode-workspace-create-stage-creating-worktree (value)
  "Decode VALUE as the empty `WorkspaceCreateStageCreatingWorktree'."
  (zettel-workspace-wire--decode-empty "WorkspaceCreateStageCreatingWorktree" value))

(defun zettel-workspace-wire-decode-workspace-create-stage-starting-session (value)
  "Decode VALUE as the empty `WorkspaceCreateStageStartingSession'."
  (zettel-workspace-wire--decode-empty "WorkspaceCreateStageStartingSession" value))

(defun zettel-workspace-wire-decode-workspace-create-stage (value)
  "Decode `WorkspaceCreateStage' from VALUE into the stage keyword.
THE SET ARM IS THE STAGE, and every arm is an empty message, so the
keyword is the whole fact: `:deriving-name', `:creating-worktree' or
`:starting-session'.  An arm this codec does not hold is refused as an
unknown field by the key check -- logged at ERROR and signalled, never a
stage guessed at or dropped -- and an unset oneof is refused likewise."
  (let ((object (zettel-workspace-wire--object "WorkspaceCreateStage" value)))
    (zettel-workspace-wire--check-keys "WorkspaceCreateStage" object
                                 '(derivingName creatingWorktree startingSession))
    (zettel-workspace-wire--decoded
     "WorkspaceCreateStage"
     (plist-get
      (zettel-workspace-wire--decode-oneof
       "WorkspaceCreateStage" 'stage object
       '((derivingName :deriving-name
                       zettel-workspace-wire-decode-workspace-create-stage-deriving-name)
         (creatingWorktree :creating-worktree
                           zettel-workspace-wire-decode-workspace-create-stage-creating-worktree)
         (startingSession :starting-session
                          zettel-workspace-wire-decode-workspace-create-stage-starting-session)))
      :arm))))

(defun zettel-workspace-wire-decode-workspace-create-succeeded (value)
  "Decode `WorkspaceCreateSucceeded' from VALUE into `(:workspace REF :name N)'.
The minted identity a client selects and the name it announces."
  (let ((object (zettel-workspace-wire--object "WorkspaceCreateSucceeded" value)))
    (zettel-workspace-wire--check-keys "WorkspaceCreateSucceeded" object '(workspace name))
    (zettel-workspace-wire--decoded
     "WorkspaceCreateSucceeded"
     (list :workspace (zettel-workspace-wire--decode-message
                       "WorkspaceCreateSucceeded" 'workspace object
                       #'zettel-workspace-wire-decode-workspace-ref)
           :name (zettel-workspace-wire--decode-string
                  "WorkspaceCreateSucceeded" 'name object)))))

(defun zettel-workspace-wire-decode-workspace-create-failed-refusal (value)
  "Decode `WorkspaceCreateFailed''s `refusal' arm — a CreateWorkspaceError."
  (zettel-workspace-wire-decode-create-workspace-error value))

(defun zettel-workspace-wire-decode-workspace-create-failed (value)
  "Decode `WorkspaceCreateFailed' from VALUE into `(:arm ARM :value V)'.
THE ARM IS THE KIND OF FAILURE: a typed `refusal' the synchronous form
would answer, or an `internal' sentence it would fail the rpc with."
  (let ((object (zettel-workspace-wire--object "WorkspaceCreateFailed" value)))
    (zettel-workspace-wire--check-keys "WorkspaceCreateFailed" object '(refusal internal))
    (zettel-workspace-wire--decode-oneof
     "WorkspaceCreateFailed" 'cause object
     '((refusal :refusal zettel-workspace-wire-decode-workspace-create-failed-refusal)
       (internal :internal identity)))))

(defun zettel-workspace-wire-decode-workspace-create-progress (value)
  "Decode `WorkspaceCreateProgress' from VALUE into `(:arm STEP :value V)'.
THE ARM IS THE STEP: an intermediate `entered_stage' (whose value is the
stage keyword), the create held for the network (`waiting_for_network',
not terminal), the create held for its requester's first turn
(`waiting_for_requester_turn', not terminal), or a terminal `succeeded'
or `failed'.  The retired field-1 `stage' enum is not a key this codec
holds, so a push in that shape is refused as an unknown field rather than
misread."
  (let ((object (zettel-workspace-wire--object "WorkspaceCreateProgress" value)))
    (zettel-workspace-wire--check-keys "WorkspaceCreateProgress" object
                                 '(enteredStage succeeded failed waitingForNetwork
                                   waitingForRequesterTurn))
    (zettel-workspace-wire--decode-oneof
     "WorkspaceCreateProgress" 'step object
     '((enteredStage :entered-stage zettel-workspace-wire-decode-workspace-create-stage)
       (waitingForNetwork :waiting-for-network
                          zettel-workspace-wire-decode-create-workspace-waiting-for-network)
       (waitingForRequesterTurn
        :waiting-for-requester-turn
        zettel-workspace-wire-decode-create-workspace-waiting-for-requester-turn)
       (succeeded :succeeded zettel-workspace-wire-decode-workspace-create-succeeded)
       (failed :failed zettel-workspace-wire-decode-workspace-create-failed)))))

;; Each open-stage arm is an empty message: the arm being set is the whole
;; fact, so each decoder only checks the arm carries no fields.
(defun zettel-workspace-wire-decode-workspace-open-stage-checking-worktree (value)
  "Decode VALUE as the empty `WorkspaceOpenStageCheckingWorktree'."
  (zettel-workspace-wire--decode-empty "WorkspaceOpenStageCheckingWorktree" value))

(defun zettel-workspace-wire-decode-workspace-open-stage-starting-session (value)
  "Decode VALUE as the empty `WorkspaceOpenStageStartingSession'."
  (zettel-workspace-wire--decode-empty "WorkspaceOpenStageStartingSession" value))

(defun zettel-workspace-wire-decode-workspace-open-stage-clearing-finished (value)
  "Decode VALUE as the empty `WorkspaceOpenStageClearingFinished'."
  (zettel-workspace-wire--decode-empty "WorkspaceOpenStageClearingFinished" value))

(defun zettel-workspace-wire-decode-workspace-open-stage-checking-build (value)
  "Decode VALUE as the empty `WorkspaceOpenStageCheckingBuild'."
  (zettel-workspace-wire--decode-empty "WorkspaceOpenStageCheckingBuild" value))

(defun zettel-workspace-wire-decode-workspace-open-stage-restoring-worktree (value)
  "Decode VALUE as the empty `WorkspaceOpenStageRestoringWorktree'."
  (zettel-workspace-wire--decode-empty "WorkspaceOpenStageRestoringWorktree" value))

(defun zettel-workspace-wire-decode-workspace-open-stage (value)
  "Decode `WorkspaceOpenStage' from VALUE into the stage keyword.
THE SET ARM IS THE STAGE, and every arm is an empty message, so the
keyword is the whole fact: `:checking-worktree', `:restoring-worktree',
`:starting-session', `:clearing-finished' or
`:checking-build'.  An arm this codec does not hold is refused as an
unknown field by the key check -- logged at ERROR and signalled, never a
stage guessed at or dropped -- and an unset oneof is refused likewise."
  (let ((object (zettel-workspace-wire--object "WorkspaceOpenStage" value)))
    (zettel-workspace-wire--check-keys "WorkspaceOpenStage" object
                                 '(checkingWorktree restoringWorktree startingSession
                                   clearingFinished checkingBuild))
    (zettel-workspace-wire--decoded
     "WorkspaceOpenStage"
     (plist-get
      (zettel-workspace-wire--decode-oneof
       "WorkspaceOpenStage" 'stage object
       '((checkingWorktree :checking-worktree
                           zettel-workspace-wire-decode-workspace-open-stage-checking-worktree)
         (startingSession :starting-session
                          zettel-workspace-wire-decode-workspace-open-stage-starting-session)
         (clearingFinished :clearing-finished
                           zettel-workspace-wire-decode-workspace-open-stage-clearing-finished)
         (checkingBuild :checking-build
                        zettel-workspace-wire-decode-workspace-open-stage-checking-build)
         (restoringWorktree :restoring-worktree
                            zettel-workspace-wire-decode-workspace-open-stage-restoring-worktree)))
      :arm))))

(defun zettel-workspace-wire-decode-workspace-open-progress (value)
  "Decode `WorkspaceOpenProgress' from VALUE into `(:stage STAGE)'.
STAGE is the keyword its required `entered_stage' decodes to.  NO
TERMINAL STEP: an open is answered synchronously on its own rpc, so its
success and every refusal reach the caller there.  This message carries
only the wait that answer cannot express.  The retired field-1 `stage'
enum is not a key this codec holds, so a push in that shape is refused as
an unknown field rather than misread."
  (let ((object (zettel-workspace-wire--object "WorkspaceOpenProgress" value)))
    (zettel-workspace-wire--check-keys "WorkspaceOpenProgress" object '(enteredStage))
    (zettel-workspace-wire--decoded
     "WorkspaceOpenProgress"
     (list :stage (zettel-workspace-wire--decode-message
                   "WorkspaceOpenProgress" 'enteredStage object
                   #'zettel-workspace-wire-decode-workspace-open-stage)))))

(defun zettel-workspace-wire-decode-workspace-kill-succeeded (value)
  "Decode VALUE as the empty `WorkspaceKillSucceeded'."
  (zettel-workspace-wire--decode-empty "WorkspaceKillSucceeded" value))

(defun zettel-workspace-wire-decode-workspace-kill-failed (value)
  "Decode `WorkspaceKillFailed' from VALUE into `(:internal SENTENCE)'.
A kill has no typed refusal after its ack, so the sentence is the whole
account."
  (let ((object (zettel-workspace-wire--object "WorkspaceKillFailed" value)))
    (zettel-workspace-wire--check-keys "WorkspaceKillFailed" object '(internal))
    (zettel-workspace-wire--decoded
     "WorkspaceKillFailed"
     (list :internal (zettel-workspace-wire--decode-string "WorkspaceKillFailed" 'internal object)))))

(defun zettel-workspace-wire-decode-workspace-kill-progress (value)
  "Decode `WorkspaceKillProgress' from VALUE into `(:arm STEP :value V)'.
THE ARM IS THE END of an accepted kill: `succeeded' or `failed'."
  (let ((object (zettel-workspace-wire--object "WorkspaceKillProgress" value)))
    (zettel-workspace-wire--check-keys "WorkspaceKillProgress" object '(succeeded failed))
    (zettel-workspace-wire--decode-oneof
     "WorkspaceKillProgress" 'step object
     '((succeeded :succeeded zettel-workspace-wire-decode-workspace-kill-succeeded)
       (failed :failed zettel-workspace-wire-decode-workspace-kill-failed)))))

(defun zettel-workspace-wire-decode-workspace-mutation-progress-create (value)
  "Decode `WorkspaceMutationProgress''s `create' event arm from VALUE."
  (zettel-workspace-wire-decode-workspace-create-progress value))

(defun zettel-workspace-wire-decode-workspace-mutation-progress-open (value)
  "Decode `WorkspaceMutationProgress''s `open' event arm from VALUE."
  (zettel-workspace-wire-decode-workspace-open-progress value))

(defun zettel-workspace-wire-decode-workspace-mutation-progress-kill (value)
  "Decode `WorkspaceMutationProgress''s `kill' event arm from VALUE."
  (zettel-workspace-wire-decode-workspace-kill-progress value))

(defun zettel-workspace-wire-decode-workspace-mutation-progress (value)
  "Decode `WorkspaceMutationProgress' from VALUE.
Returns `(:op-id ID :event (:arm ARM :value V))'.  THE OP ID IS THE
CORRELATION KEY: a client matches this push to the operation it issued by
it, and drops any it does not recognize."
  (let ((object (zettel-workspace-wire--object "WorkspaceMutationProgress" value)))
    (zettel-workspace-wire--check-keys "WorkspaceMutationProgress" object '(opId create open kill))
    (zettel-workspace-wire--decoded
     "WorkspaceMutationProgress"
     (list :op-id (zettel-workspace-wire--decode-string "WorkspaceMutationProgress" 'opId object)
           :event (zettel-workspace-wire--decode-oneof
                   "WorkspaceMutationProgress" 'event object
                   '((create :create
                             zettel-workspace-wire-decode-workspace-mutation-progress-create)
                     (open :open
                           zettel-workspace-wire-decode-workspace-mutation-progress-open)
                     (kill :kill
                           zettel-workspace-wire-decode-workspace-mutation-progress-kill)))))))

(defun zettel-workspace-wire-decode-daemon-standing-fault-fault (value)
  "Decode `DaemonStandingFault''s `fault' field VALUE as a `DaemonFault'.
The typed fault is DaemonHealth's own, decoded by the one codec it has."
  (zettel-workspace-wire-decode-daemon-fault value))

(defun zettel-workspace-wire-decode-daemon-standing-fault (value)
  "Decode VALUE as `DaemonStandingFault'.
Returns `(:fault-id ID :line LINE :fault FAULT :opened-at-ms MS)'.  THE ID
AND THE LINE ARE REQUIRED: the id is what a client surfaces a fault once
by, and the line is the one sentence it shows, so an empty one is a
contract breach rather than a fault to echo as a blank."
  (let ((object (zettel-workspace-wire--object "DaemonStandingFault" value)))
    (zettel-workspace-wire--check-keys "DaemonStandingFault" object
                                 '(faultId line fault openedAtMs))
    (let ((id (zettel-workspace-wire--decode-string "DaemonStandingFault" 'faultId object))
          (line (zettel-workspace-wire--decode-string "DaemonStandingFault" 'line object)))
      (zettel-workspace-wire--require-string "DaemonStandingFault" 'faultId id)
      (zettel-workspace-wire--require-string "DaemonStandingFault" 'line line)
      (zettel-workspace-wire--decoded
       "DaemonStandingFault"
       (list :fault-id id
             :line line
             :fault (zettel-workspace-wire--decode-message
                     "DaemonStandingFault" 'fault object
                     #'zettel-workspace-wire-decode-daemon-standing-fault-fault)
             :opened-at-ms (zettel-workspace-wire--decode-int64
                            "DaemonStandingFault" 'openedAtMs object))))))

(defun zettel-workspace-wire-decode-daemon-faults-standing-faults (value)
  "Decode one element of `DaemonFaultsStanding''s repeated `faults' VALUE."
  (zettel-workspace-wire-decode-daemon-standing-fault value))

(defun zettel-workspace-wire-decode-daemon-faults-standing (value)
  "Decode VALUE as `DaemonFaultsStanding', a plist `(:faults LIST)'.
The daemon's WHOLE standing set of loud faults, oldest first; an empty
list is the daemon saying none stands."
  (let ((object (zettel-workspace-wire--object "DaemonFaultsStanding" value)))
    (zettel-workspace-wire--check-keys "DaemonFaultsStanding" object '(faults))
    (zettel-workspace-wire--decoded
     "DaemonFaultsStanding"
     (list :faults (zettel-workspace-wire--decode-repeated
                    "DaemonFaultsStanding" 'faults object
                    #'zettel-workspace-wire-decode-daemon-faults-standing-faults)))))

(defun zettel-workspace-wire-decode-watch-daemon-response-faults-standing (value)
  "Decode `WatchDaemonResponse''s `faults_standing' push arm VALUE."
  (zettel-workspace-wire-decode-daemon-faults-standing value))

;;;; ---- OpenTabs (endpoint_open_tabs.proto) ----

(defun zettel-workspace-wire--decode-open-tabs-ref (message-name object)
  "Decode OBJECT's REQUIRED `workspace' WorkspaceRef of MESSAGE-NAME."
  (zettel-workspace-wire--decode-message message-name 'workspace object
                                   #'zettel-workspace-wire-decode-workspace-ref))

(defun zettel-workspace-wire-encode-open-tabs-page-loading (value)
  "Encode VALUE as the empty `OpenTabsPageLoading'."
  (zettel-workspace-wire--encode-empty "OpenTabsPageLoading" value))

(defun zettel-workspace-wire-encode-open-tabs-page-none (value)
  "Encode VALUE as the empty `OpenTabsPageNone'."
  (zettel-workspace-wire--encode-empty "OpenTabsPageNone" value))

(defun zettel-workspace-wire-encode-open-tabs-workspace (value)
  "Encode the OpenTabsWorkspace plist VALUE `(:workspace REF :page ONEOF)'.
THE PAGE ARM IS REQUIRED: `:loading' when this Emacs is loading the
workspace's web page, `:none' when it draws none."
  (zettel-workspace-wire--require-fields "OpenTabsWorkspace" value '(:workspace))
  (zettel-workspace-wire--encoded
   "OpenTabsWorkspace"
   (cons (cons 'workspace (zettel-workspace-wire-encode-workspace-ref (plist-get value :workspace)))
         (zettel-workspace-wire--encode-oneof
          "OpenTabsWorkspace" 'page (plist-get value :page)
          '((:loading loading zettel-workspace-wire-encode-open-tabs-page-loading)
            (:none none zettel-workspace-wire-encode-open-tabs-page-none))))))

(defun zettel-workspace-wire-encode-open-tabs-request (value)
  "Encode the OpenTabsRequest plist VALUE `(:workspaces LIST)'.
An empty list is refused here: the daemon would refuse it as malformed."
  (let ((workspaces (plist-get value :workspaces)))
    (unless (and (listp workspaces) workspaces)
      (zettel-workspace-wire--fail "OpenTabsRequest" 'workspaces "expected a non-empty list"))
    (zettel-workspace-wire--encoded
     "OpenTabsRequest"
     (list (cons 'workspaces
                 (zettel-workspace-wire--encode-repeated
                  "OpenTabsRequest" 'workspaces workspaces
                  #'zettel-workspace-wire-encode-open-tabs-workspace))))))

(defun zettel-workspace-wire-decode-open-tabs-step-vendor-retrying (value)
  "Decode VALUE as `OpenTabsStepVendorRetrying', a plist `(:attempt N)'."
  (let ((object (zettel-workspace-wire--object "OpenTabsStepVendorRetrying" value)))
    (zettel-workspace-wire--check-keys "OpenTabsStepVendorRetrying" object '(attempt))
    (list :attempt (zettel-workspace-wire--decode-uint32
                    "OpenTabsStepVendorRetrying" 'attempt object))))

(defun zettel-workspace-wire-decode-open-tabs-step-vendor-rejected (value)
  "Decode VALUE as `OpenTabsStepVendorRejected', a plist `(:cause S)'."
  (let ((object (zettel-workspace-wire--object "OpenTabsStepVendorRejected" value)))
    (zettel-workspace-wire--check-keys "OpenTabsStepVendorRejected" object '(cause))
    (list :cause (zettel-workspace-wire--decode-string
                  "OpenTabsStepVendorRejected" 'cause object))))

(defmacro zettel-workspace-wire--define-empty-decoder (name message)
  "Define NAME decoding the empty MESSAGE."
  `(defun ,name (value)
     ,(format "Decode VALUE as the empty `%s'." message)
     (zettel-workspace-wire--decode-empty ,message value)))

(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-step-starting-session "OpenTabsStepStartingSession")
(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-step-waking "OpenTabsStepWaking")
(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-step-resuming "OpenTabsStepResuming")
(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-step-vendor-failed "OpenTabsStepVendorFailed")
(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-step-cold-gate "OpenTabsStepColdGate")
(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-step-offline "OpenTabsStepOffline")
(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-step-served "OpenTabsStepServed")
(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-step-page-connected "OpenTabsStepPageConnected")
(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-step-page-drawn "OpenTabsStepPageDrawn")
(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-step-conversation-read "OpenTabsStepConversationRead")
(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-step-resuming-cut-turn "OpenTabsStepResumingCutTurn")

(defconst zettel-workspace-wire-open-tabs-step-arms
  '((startingSession :starting-session zettel-workspace-wire-decode-open-tabs-step-starting-session)
    (waking :waking zettel-workspace-wire-decode-open-tabs-step-waking)
    (resuming :resuming zettel-workspace-wire-decode-open-tabs-step-resuming)
    (vendorRetrying :vendor-retrying zettel-workspace-wire-decode-open-tabs-step-vendor-retrying)
    (vendorRejected :vendor-rejected zettel-workspace-wire-decode-open-tabs-step-vendor-rejected)
    (vendorFailed :vendor-failed zettel-workspace-wire-decode-open-tabs-step-vendor-failed)
    (coldGate :cold-gate zettel-workspace-wire-decode-open-tabs-step-cold-gate)
    (offline :offline zettel-workspace-wire-decode-open-tabs-step-offline)
    (served :served zettel-workspace-wire-decode-open-tabs-step-served)
    (pageConnected :page-connected zettel-workspace-wire-decode-open-tabs-step-page-connected)
    (pageDrawn :page-drawn zettel-workspace-wire-decode-open-tabs-step-page-drawn)
    (conversationRead :conversation-read zettel-workspace-wire-decode-open-tabs-step-conversation-read)
    (resumingCutTurn :resuming-cut-turn zettel-workspace-wire-decode-open-tabs-step-resuming-cut-turn))
  "`OpenTabsStep.step''s arms: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun zettel-workspace-wire-decode-open-tabs-step (value)
  "Decode VALUE as `OpenTabsStep', a plist `(:workspace REF :at-ms N :step ONEOF)'."
  (let ((object (zettel-workspace-wire--object "OpenTabsStep" value)))
    (zettel-workspace-wire--check-keys
     "OpenTabsStep" object
     (append '(workspace atMs) (mapcar #'car zettel-workspace-wire-open-tabs-step-arms)))
    (zettel-workspace-wire--decoded
     "OpenTabsStep"
     (list :workspace (zettel-workspace-wire--decode-open-tabs-ref "OpenTabsStep" object)
           :at-ms (zettel-workspace-wire--decode-int64 "OpenTabsStep" 'atMs object)
           :step (zettel-workspace-wire--decode-oneof
                  "OpenTabsStep" 'step object zettel-workspace-wire-open-tabs-step-arms)))))

(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-opened-thread "OpenTabsOpenedThread")

(defconst zettel-workspace-wire-open-tabs-listing-arms
  '((row :row zettel-workspace-wire-decode-roster-row)
    (thread :thread zettel-workspace-wire-decode-open-tabs-opened-thread))
  "An opened answer's `listing''s arms: (WIRE-KEY ARM-KEYWORD DECODER).
`row' is the workspace's roster row; `thread' says the roster lists it as
a chat thread, which has no row.")

(defun zettel-workspace-wire-decode-open-tabs-opened-ready (value)
  "Decode VALUE as `OpenTabsOpenedReady', `(:listing ONEOF :roster-revision N)'.
LISTING is how the roster lists the workspace as of the answer, REQUIRED."
  (let ((object (zettel-workspace-wire--object "OpenTabsOpenedReady" value)))
    (zettel-workspace-wire--check-keys
     "OpenTabsOpenedReady" object
     (cons 'rosterRevision (mapcar #'car zettel-workspace-wire-open-tabs-listing-arms)))
    (list :listing (zettel-workspace-wire--decode-oneof
                    "OpenTabsOpenedReady" 'listing object
                    zettel-workspace-wire-open-tabs-listing-arms)
          :roster-revision (zettel-workspace-wire--decode-uint64
                            "OpenTabsOpenedReady" 'rosterRevision object))))
(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-opened-hidden "OpenTabsOpenedHidden")

(defun zettel-workspace-wire-decode-open-tabs-opened-failed (value)
  "Decode VALUE as `OpenTabsOpenedFailed'.
Returns `(:reason S :listing ONEOF :roster-revision N)', LISTING as in
`zettel-workspace-wire-decode-open-tabs-opened-ready'."
  (let ((object (zettel-workspace-wire--object "OpenTabsOpenedFailed" value)))
    (zettel-workspace-wire--check-keys
     "OpenTabsOpenedFailed" object
     (append '(reason rosterRevision) (mapcar #'car zettel-workspace-wire-open-tabs-listing-arms)))
    (list :reason (zettel-workspace-wire--decode-string "OpenTabsOpenedFailed" 'reason object)
          :listing (zettel-workspace-wire--decode-oneof
                    "OpenTabsOpenedFailed" 'listing object
                    zettel-workspace-wire-open-tabs-listing-arms)
          :roster-revision (zettel-workspace-wire--decode-uint64
                            "OpenTabsOpenedFailed" 'rosterRevision object))))

(zettel-workspace-wire--define-empty-decoder
 zettel-workspace-wire-decode-open-tabs-refused-unknown-workspace "OpenTabsRefusedUnknownWorkspace")
(defun zettel-workspace-wire-decode-open-tabs-refused-not-yet-adopted (value)
  "Decode VALUE as `OpenTabsRefusedNotYetAdopted', `(:address A)'."
  (zettel-workspace-wire-decode-not-yet-adopted "OpenTabsRefusedNotYetAdopted" value))

(defun zettel-workspace-wire-decode-open-tabs-refused-workspace-ref-mismatch (value)
  "Decode VALUE as `OpenTabsRefusedWorkspaceRefMismatch', `(:registry-dir S)'."
  (let ((object (zettel-workspace-wire--object "OpenTabsRefusedWorkspaceRefMismatch" value)))
    (zettel-workspace-wire--check-keys "OpenTabsRefusedWorkspaceRefMismatch" object '(registryDir))
    (list :registry-dir (zettel-workspace-wire--decode-string
                         "OpenTabsRefusedWorkspaceRefMismatch" 'registryDir object))))

(defun zettel-workspace-wire-decode-open-tabs-refused-transferring-away (value)
  "Decode VALUE as `OpenTabsRefusedTransferringAway', `(:address S)'."
  (let ((object (zettel-workspace-wire--object "OpenTabsRefusedTransferringAway" value)))
    (zettel-workspace-wire--check-keys "OpenTabsRefusedTransferringAway" object '(address))
    (list :address (zettel-workspace-wire--decode-string
                    "OpenTabsRefusedTransferringAway" 'address object))))

(defconst zettel-workspace-wire-open-tabs-refused-arms
  '((unknownWorkspace :unknown-workspace zettel-workspace-wire-decode-open-tabs-refused-unknown-workspace)
    (workspaceRefMismatch :workspace-ref-mismatch
                          zettel-workspace-wire-decode-open-tabs-refused-workspace-ref-mismatch)
    (transferringAway :transferring-away zettel-workspace-wire-decode-open-tabs-refused-transferring-away)
    (notYetAdopted :not-yet-adopted zettel-workspace-wire-decode-open-tabs-refused-not-yet-adopted))
  "`OpenTabsOpenedRefused.cause''s arms: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun zettel-workspace-wire-decode-open-tabs-opened-refused (value)
  "Decode VALUE as `OpenTabsOpenedRefused', a plist `(:cause ONEOF)'."
  (list :cause (zettel-workspace-wire--decode-oneof-message
                "OpenTabsOpenedRefused" 'cause value
                zettel-workspace-wire-open-tabs-refused-arms)))

(defconst zettel-workspace-wire-open-tabs-opened-arms
  '((ready :ready zettel-workspace-wire-decode-open-tabs-opened-ready)
    (failed :failed zettel-workspace-wire-decode-open-tabs-opened-failed)
    (hidden :hidden zettel-workspace-wire-decode-open-tabs-opened-hidden)
    (refused :refused zettel-workspace-wire-decode-open-tabs-opened-refused))
  "`OpenTabsOpened.outcome''s arms: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun zettel-workspace-wire-decode-open-tabs-opened (value)
  "Decode VALUE as `OpenTabsOpened', `(:workspace REF :at-ms N :outcome ONEOF)'."
  (let ((object (zettel-workspace-wire--object "OpenTabsOpened" value)))
    (zettel-workspace-wire--check-keys
     "OpenTabsOpened" object
     (append '(workspace atMs) (mapcar #'car zettel-workspace-wire-open-tabs-opened-arms)))
    (zettel-workspace-wire--decoded
     "OpenTabsOpened"
     (list :workspace (zettel-workspace-wire--decode-open-tabs-ref "OpenTabsOpened" object)
           :at-ms (zettel-workspace-wire--decode-int64 "OpenTabsOpened" 'atMs object)
           :outcome (zettel-workspace-wire--decode-oneof
                     "OpenTabsOpened" 'outcome object
                     zettel-workspace-wire-open-tabs-opened-arms)))))

(defun zettel-workspace-wire-decode-open-tabs-failed-workspace (value)
  "Decode VALUE as `OpenTabsFailedWorkspace', a plist `(:workspace REF :name S)'."
  (let ((object (zettel-workspace-wire--object "OpenTabsFailedWorkspace" value)))
    (zettel-workspace-wire--check-keys "OpenTabsFailedWorkspace" object '(workspace name))
    (list :workspace (zettel-workspace-wire--decode-open-tabs-ref "OpenTabsFailedWorkspace" object)
          :name (zettel-workspace-wire--decode-string "OpenTabsFailedWorkspace" 'name object))))

(defun zettel-workspace-wire-decode-open-tabs-finished (value)
  "Decode VALUE as `OpenTabsFinished', a plist `(:ready N :total N :failed LIST)'."
  (let ((object (zettel-workspace-wire--object "OpenTabsFinished" value)))
    (zettel-workspace-wire--check-keys "OpenTabsFinished" object '(ready total failed))
    (zettel-workspace-wire--decoded
     "OpenTabsFinished"
     (list :ready (zettel-workspace-wire--decode-uint32 "OpenTabsFinished" 'ready object)
           :total (zettel-workspace-wire--decode-uint32 "OpenTabsFinished" 'total object)
           :failed (zettel-workspace-wire--decode-repeated
                    "OpenTabsFinished" 'failed object
                    #'zettel-workspace-wire-decode-open-tabs-failed-workspace)))))

(defconst zettel-workspace-wire-open-tabs-frame-arms
  '((step :step zettel-workspace-wire-decode-open-tabs-step)
    (opened :opened zettel-workspace-wire-decode-open-tabs-opened)
    (finished :finished zettel-workspace-wire-decode-open-tabs-finished))
  "`OpenTabsResponse.frame''s arms: (WIRE-KEY ARM-KEYWORD DECODER).")

(defun zettel-workspace-wire-decode-open-tabs-response (value)
  "Decode VALUE as `OpenTabsResponse', the frame oneof plist.
THE ARM IS THE FRAME; an unset one is a contract breach."
  (zettel-workspace-wire--decoded
   "OpenTabsResponse"
   (zettel-workspace-wire--decode-oneof-message
    "OpenTabsResponse" 'frame value zettel-workspace-wire-open-tabs-frame-arms)))

(defconst zettel-workspace-wire-watch-daemon-push-arms
  '((shutdownAnnounced :shutdown-announced
                       zettel-workspace-wire-decode-daemon-shutdown-announced)
    (drainScheduled :drain-scheduled zettel-workspace-wire-decode-daemon-drain-scheduled)
    (drainCancelled :drain-cancelled zettel-workspace-wire-decode-daemon-drain-cancelled)
    (mutationProgress :mutation-progress
                      zettel-workspace-wire-decode-workspace-mutation-progress)
    (reloadElisp :reload-elisp zettel-workspace-wire-decode-watch-daemon-response-reload-elisp)
    (elispCurrent :elisp-current zettel-workspace-wire-decode-daemon-elisp-current)
    (ending :ending zettel-workspace-wire-decode-watch-daemon-response-ending)
    (faultsStanding :faults-standing
                    zettel-workspace-wire-decode-watch-daemon-response-faults-standing)
    (persistentWifi :persistent-wifi
                    zettel-workspace-wire-decode-watch-daemon-response-persistent-wifi)
    (reloadWebhost :reload-webhost zettel-workspace-wire-decode-daemon-reload-webhost)
    (newThreadRequested :new-thread-requested
                        zettel-workspace-wire-decode-daemon-new-thread-requested)
    (addRepositoryRequested :add-repository-requested
                            zettel-workspace-wire-decode-daemon-add-repository-requested)
    (notificationClicked :notification-clicked
                         zettel-workspace-wire-decode-daemon-workspace-notification-clicked)
    (selectRequested :select-requested
                     zettel-workspace-wire-decode-daemon-workspace-select-requested)
    (evaluate :evaluate zettel-workspace-wire-decode-daemon-evaluate)
    (projectCreated :project-created
                    zettel-workspace-wire-decode-daemon-project-created))
  "`WatchDaemonResponse.push''s arms: (WIRE-KEY ARM-KEYWORD DECODER).
They are the message's only fields, so the same table is its key list.")

(defun zettel-workspace-wire-decode-watch-daemon-response-persistent-wifi (value)
  "Decode `WatchDaemonResponse''s `persistent_wifi' push arm VALUE.
The machine's standing, decoded by the one codec it has (shared with
UpdatePersistentWifiMode's success)."
  (zettel-workspace-wire-decode-persistent-wifi-state value))

(defun zettel-workspace-wire-decode-watch-daemon-response-ending (value)
  "Decode `WatchDaemonResponse''s `ending' push arm VALUE."
  (zettel-workspace-wire-decode-daemon-stream-ending value))

(defun zettel-workspace-wire-decode-watch-daemon-response-reload-elisp (value)
  "Decode `WatchDaemonResponse''s `reload_elisp' push arm VALUE."
  (zettel-workspace-wire-decode-daemon-reload-elisp value))

(defun zettel-workspace-wire-decode-watch-daemon-response (value)
  "Decode VALUE as `WatchDaemonResponse', the push oneof plist."
  (zettel-workspace-wire--decoded
   "WatchDaemonResponse"
   (zettel-workspace-wire--decode-oneof-message
    "WatchDaemonResponse" 'push value zettel-workspace-wire-watch-daemon-push-arms)))

;;;; ---- ListSlashCommands ----

(defun zettel-workspace-wire-encode-list-slash-commands-request-workspace (value)
  "Encode `ListSlashCommandsRequest''s `workspace' field VALUE."
  (zettel-workspace-wire-encode-workspace-ref value))

(defun zettel-workspace-wire-encode-list-slash-commands-request (value)
  "Encode the ListSlashCommandsRequest plist VALUE `(:workspace REF)'.
The composer asks for every slash command the workspace's runtime answers."
  (zettel-workspace-wire--require-fields "ListSlashCommandsRequest" value '(:workspace))
  (zettel-workspace-wire--encoded
   "ListSlashCommandsRequest"
   (list (cons 'workspace
               (zettel-workspace-wire-encode-list-slash-commands-request-workspace
                (plist-get value :workspace))))))

(defun zettel-workspace-wire-decode-session-command-catalog-entry (value)
  "Decode VALUE as `SessionCommandCatalogEntry', a plist
\(:name :description :argument-hint :aliases :skill-file).
One command the runtime answers: its name WITHOUT the leading slash, and
the runtime's own description and argument hint, nil when it states none.
SKILL-FILE is the absolute path of a skill command's SKILL.md, nil for a
command with no file."
  (let* ((message "SessionCommandCatalogEntry")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys message object '(name description argumentHint aliases skillFile))
    (let ((name (zettel-workspace-wire--decode-string message 'name object)))
      (when (string-empty-p name)
        (zettel-workspace-wire--fail message 'name "a command name is never empty"))
      (zettel-workspace-wire--decoded
       message
       (list :name name
             :description (zettel-workspace-wire--decode-optional-string message 'description object)
             :argument-hint (zettel-workspace-wire--decode-optional-string message 'argumentHint object)
             :aliases (zettel-workspace-wire--decode-repeated-string message 'aliases object)
             :skill-file (zettel-workspace-wire--decode-optional-string message 'skillFile object))))))

(defun zettel-workspace-wire-decode-session-command-catalog (value)
  "Decode VALUE as `SessionCommandCatalog', a plist (:commands LIST).
The runtime's whole catalog, in the order the runtime listed it."
  (let* ((message "SessionCommandCatalog")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys message object '(commands))
    (zettel-workspace-wire--decoded
     message
     (list :commands (zettel-workspace-wire--decode-repeated
                      message 'commands object
                      #'zettel-workspace-wire-decode-session-command-catalog-entry)))))

(defun zettel-workspace-wire-decode-list-slash-commands-stated (value)
  "Decode VALUE as `ListSlashCommandsStated', a plist (:catalog CATALOG)."
  (let* ((message "ListSlashCommandsStated")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys message object '(catalog))
    (zettel-workspace-wire--decoded
     message
     (list :catalog (zettel-workspace-wire--decode-message
                     message 'catalog object
                     #'zettel-workspace-wire-decode-session-command-catalog)))))

(defun zettel-workspace-wire-decode-list-slash-commands-unstated (value)
  "Decode VALUE as the empty message `ListSlashCommandsUnstated'.
No session of the workspace has stated its catalog yet."
  (zettel-workspace-wire--decode-empty "ListSlashCommandsUnstated" value))

(defun zettel-workspace-wire-decode-list-slash-commands-success (value)
  "Decode VALUE as `ListSlashCommandsSuccess', the `catalog' oneof plist.
UNSTATED IS AN ANSWER: it arrives inside success, never as an error."
  (let* ((message "ListSlashCommandsSuccess")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys message object '(stated unstated))
    (zettel-workspace-wire--decoded
     message
     (zettel-workspace-wire--decode-oneof
      message 'catalog object
      '((stated :stated zettel-workspace-wire-decode-list-slash-commands-stated)
        (unstated :unstated zettel-workspace-wire-decode-list-slash-commands-unstated))))))

(defun zettel-workspace-wire-decode-list-slash-commands-workspace-ref-mismatch (value)
  "Decode VALUE as `ListSlashCommandsWorkspaceRefMismatch'.
The answer is a plist (`:registry-dir'): the echoed dir disagrees with the
registry's dir for this id."
  (let ((object (zettel-workspace-wire--object "ListSlashCommandsWorkspaceRefMismatch" value)))
    (zettel-workspace-wire--check-keys "ListSlashCommandsWorkspaceRefMismatch" object '(registryDir))
    (zettel-workspace-wire--decoded
     "ListSlashCommandsWorkspaceRefMismatch"
     (list :registry-dir (zettel-workspace-wire--decode-string
                          "ListSlashCommandsWorkspaceRefMismatch" 'registryDir object)))))

(defun zettel-workspace-wire-decode-list-slash-commands-transferring-away (value)
  "Decode VALUE as `ListSlashCommandsTransferringAway', a plist (`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((object (zettel-workspace-wire--object "ListSlashCommandsTransferringAway" value)))
    (zettel-workspace-wire--check-keys "ListSlashCommandsTransferringAway" object '(address))
    (zettel-workspace-wire--decoded
     "ListSlashCommandsTransferringAway"
     (list :address (zettel-workspace-wire--decode-string
                     "ListSlashCommandsTransferringAway" 'address object)))))

(defun zettel-workspace-wire-decode-list-slash-commands-error-unknown-workspace (value)
  "Decode ListSlashCommandsError's `unknown_workspace' cause arm from VALUE.
The workspace id is not in the daemon's registry."
  (zettel-workspace-wire--decode-empty "ListSlashCommandsUnknownWorkspace" value))

(defun zettel-workspace-wire-decode-list-slash-commands-error-workspace-ref-mismatch (value)
  "Decode ListSlashCommandsError's `workspace_ref_mismatch' cause arm from VALUE."
  (zettel-workspace-wire-decode-list-slash-commands-workspace-ref-mismatch value))

(defun zettel-workspace-wire-decode-list-slash-commands-error-transferring-away (value)
  "Decode ListSlashCommandsError's `transferring_away' cause arm from VALUE."
  (zettel-workspace-wire-decode-list-slash-commands-transferring-away value))

(defun zettel-workspace-wire-decode-list-slash-commands-error-not-yet-adopted (value)
  "Decode ListSlashCommandsError's `not_yet_adopted' cause arm from VALUE.
A joining daemon has not finished adopting this workspace yet."
  (zettel-workspace-wire-decode-not-yet-adopted "ListSlashCommandsNotYetAdopted" value))

(defun zettel-workspace-wire-decode-list-slash-commands-error (value)
  "Decode VALUE as `ListSlashCommandsError', a plist (:cause ONEOF).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach."
  (let ((object (zettel-workspace-wire--object "ListSlashCommandsError" value)))
    (zettel-workspace-wire--check-keys "ListSlashCommandsError" object
                                 '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted))
    (zettel-workspace-wire--decoded
     "ListSlashCommandsError"
     (list :cause
           (zettel-workspace-wire--decode-oneof
            "ListSlashCommandsError" 'cause object
            '((unknownWorkspace :unknown-workspace zettel-workspace-wire-decode-list-slash-commands-error-unknown-workspace)
              (workspaceRefMismatch :workspace-ref-mismatch zettel-workspace-wire-decode-list-slash-commands-error-workspace-ref-mismatch)
              (transferringAway :transferring-away zettel-workspace-wire-decode-list-slash-commands-error-transferring-away)
              (notYetAdopted :not-yet-adopted zettel-workspace-wire-decode-list-slash-commands-error-not-yet-adopted)))))))

(defun zettel-workspace-wire-decode-list-slash-commands-response (value)
  "Decode VALUE as `ListSlashCommandsResponse'.  THE ARM IS THE OUTCOME."
  (let ((object (zettel-workspace-wire--object "ListSlashCommandsResponse" value)))
    (zettel-workspace-wire--check-keys "ListSlashCommandsResponse" object '(success error))
    (zettel-workspace-wire--decoded
     "ListSlashCommandsResponse"
     (zettel-workspace-wire--decode-oneof
      "ListSlashCommandsResponse" 'result object
      '((success :success zettel-workspace-wire-decode-list-slash-commands-success)
        (error :error zettel-workspace-wire-decode-list-slash-commands-error))))))

;;;; ---- ListSlackChannels ----

(defun zettel-workspace-wire-encode-list-slack-channels-request (&optional _request)
  "Encode the empty ListSlackChannelsRequest.
The channels are the user's own, not a workspace's, so nothing is named."
  (zettel-workspace-wire--encoded "ListSlackChannelsRequest" nil))

(defun zettel-workspace-wire-decode-slack-channel-public (value)
  "Decode VALUE as the empty message `SlackChannelPublic'."
  (zettel-workspace-wire--decode-empty "SlackChannelPublic" value))

(defun zettel-workspace-wire-decode-slack-channel-private (value)
  "Decode VALUE as the empty message `SlackChannelPrivate'."
  (zettel-workspace-wire--decode-empty "SlackChannelPrivate" value))

(defun zettel-workspace-wire-decode-slack-channel (value)
  "Decode VALUE as `SlackChannel', a plist (:id :name :visibility :purpose).
NAME is the channel's name WITHOUT its `#'; VISIBILITY is the oneof plist
whose arm is `:public-channel' or `:private-channel'; PURPOSE is nil when
the channel states none."
  (let* ((message "SlackChannel")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "SlackChannel" object
                                 '(id name publicChannel privateChannel purpose))
    (let ((name (zettel-workspace-wire--decode-string message 'name object)))
      (when (string-empty-p name)
        (zettel-workspace-wire--fail message 'name "a channel name is never empty"))
      (zettel-workspace-wire--decoded
       message
       (list :id (zettel-workspace-wire--decode-string message 'id object)
             :name name
             :visibility (zettel-workspace-wire--decode-oneof
                          message 'visibility object
                          '((publicChannel :public-channel zettel-workspace-wire-decode-slack-channel-public)
                            (privateChannel :private-channel zettel-workspace-wire-decode-slack-channel-private)))
             :purpose (zettel-workspace-wire--decode-optional-string message 'purpose object))))))

(defun zettel-workspace-wire-decode-list-slack-channels-listed (value)
  "Decode VALUE as `ListSlackChannelsListed', a plist (:channels LIST)."
  (let* ((message "ListSlackChannelsListed")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "ListSlackChannelsListed" object '(channels))
    (zettel-workspace-wire--decoded
     message
     (list :channels (zettel-workspace-wire--decode-repeated
                      message 'channels object #'zettel-workspace-wire-decode-slack-channel)))))

(defun zettel-workspace-wire-decode-list-slack-channels-pending (value)
  "Decode VALUE as the empty message `ListSlackChannelsPending'.
The daemon's first read of the channels has not answered yet."
  (zettel-workspace-wire--decode-empty "ListSlackChannelsPending" value))

(defun zettel-workspace-wire-decode-list-slack-channels-off (value)
  "Decode VALUE as the empty message `ListSlackChannelsOff'.
The Slack features are off, so the daemon reads no channels."
  (zettel-workspace-wire--decode-empty "ListSlackChannelsOff" value))

(defun zettel-workspace-wire-decode-list-slack-channels-success (value)
  "Decode VALUE as `ListSlackChannelsSuccess', the `listing' oneof plist.
PENDING IS AN ANSWER: it arrives inside success, never as an error."
  (let* ((message "ListSlackChannelsSuccess")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "ListSlackChannelsSuccess" object '(listed pending off))
    (zettel-workspace-wire--decoded
     message
     (zettel-workspace-wire--decode-oneof
      message 'listing object
      '((listed :listed zettel-workspace-wire-decode-list-slack-channels-listed)
        (pending :pending zettel-workspace-wire-decode-list-slack-channels-pending)
        (off :off zettel-workspace-wire-decode-list-slack-channels-off))))))

(defun zettel-workspace-wire-decode-list-slack-channels-read-failed (value)
  "Decode VALUE as `ListSlackChannelsReadFailed', a plist (:detail TEXT)."
  (let* ((message "ListSlackChannelsReadFailed")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "ListSlackChannelsReadFailed" object '(detail))
    (zettel-workspace-wire--decoded
     message
     (list :detail (zettel-workspace-wire--decode-string message 'detail object)))))

(defun zettel-workspace-wire-decode-list-slack-channels-error (value)
  "Decode VALUE as `ListSlackChannelsError', a plist (:cause ONEOF).
THE ARM IS THE CAUSE, so an unset cause is a contract breach."
  (let* ((message "ListSlackChannelsError")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "ListSlackChannelsError" object '(readFailed))
    (zettel-workspace-wire--decoded
     message
     (list :cause
           (zettel-workspace-wire--decode-oneof
            message 'cause object
            '((readFailed :read-failed zettel-workspace-wire-decode-list-slack-channels-read-failed)))))))

(defun zettel-workspace-wire-decode-list-slack-channels-response (value)
  "Decode VALUE as `ListSlackChannelsResponse'.  THE ARM IS THE OUTCOME."
  (let* ((message "ListSlackChannelsResponse")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "ListSlackChannelsResponse" object '(success error))
    (zettel-workspace-wire--decoded
     message
     (zettel-workspace-wire--decode-oneof
      message 'result object
      '((success :success zettel-workspace-wire-decode-list-slack-channels-success)
        (error :error zettel-workspace-wire-decode-list-slack-channels-error))))))

;;;; ---- ReportComposerSelection ----

(defconst zettel-workspace-wire--composer-selection-arms
  '((:command command "ComposerSelectionCommand")
    (:workspace workspace "ComposerSelectionWorkspace")
    (:channel channel "ComposerSelectionChannel"))
  "Each `ComposerSelection' kind arm: its keyword, wire key and message name.
Every arm carries one required name, so one encoder serves them all.")

(defun zettel-workspace-wire--encode-composer-selection-name (message-name value)
  "Encode VALUE, the plist `(:name NAME)', as MESSAGE-NAME's one name field."
  (zettel-workspace-wire--require-fields message-name value '(:name))
  (zettel-workspace-wire--encoded
   message-name
   (list (cons 'name (zettel-workspace-wire--require-string
                      message-name 'name (plist-get value :name))))))

(defun zettel-workspace-wire-encode-composer-selection (value)
  "Encode VALUE as `ComposerSelection', the oneof plist `(:arm KIND :value
\(:name NAME))'.  KIND is `:command', `:workspace' or `:channel'; NAME is
never empty."
  (zettel-workspace-wire--encoded
   "ComposerSelection"
   (zettel-workspace-wire--encode-oneof
    "ComposerSelection" 'kind value
    (mapcar (pcase-lambda (`(,arm ,key ,message))
              (list arm key (lambda (v) (zettel-workspace-wire--encode-composer-selection-name message v))))
            zettel-workspace-wire--composer-selection-arms))))

(defun zettel-workspace-wire-encode-report-composer-selection-request (value)
  "Encode the ReportComposerSelectionRequest plist VALUE `(:selection SEL)'.
The record is the user's, not a workspace's, so no workspace is named."
  (zettel-workspace-wire--require-fields "ReportComposerSelectionRequest" value '(:selection))
  (zettel-workspace-wire--encoded
   "ReportComposerSelectionRequest"
   (list (cons 'selection (zettel-workspace-wire-encode-composer-selection
                           (plist-get value :selection))))))

(defun zettel-workspace-wire-decode-report-composer-selection-success (value)
  "Decode VALUE as the empty message `ReportComposerSelectionSuccess'."
  (zettel-workspace-wire--decode-empty "ReportComposerSelectionSuccess" value))

(defun zettel-workspace-wire-decode-report-composer-selection-not-recorded (value)
  "Decode VALUE as `ReportComposerSelectionNotRecorded', a plist (:detail TEXT)."
  (let* ((message "ReportComposerSelectionNotRecorded")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "ReportComposerSelectionNotRecorded" object '(detail))
    (zettel-workspace-wire--decoded
     message
     (list :detail (zettel-workspace-wire--decode-string message 'detail object)))))

(defun zettel-workspace-wire-decode-report-composer-selection-error (value)
  "Decode VALUE as `ReportComposerSelectionError', a plist (:cause ONEOF).
THE ARM IS THE CAUSE, so an unset cause is a contract breach."
  (let* ((message "ReportComposerSelectionError")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "ReportComposerSelectionError" object '(notRecorded))
    (zettel-workspace-wire--decoded
     message
     (list :cause
           (zettel-workspace-wire--decode-oneof
            message 'cause object
            '((notRecorded :not-recorded zettel-workspace-wire-decode-report-composer-selection-not-recorded)))))))

(defun zettel-workspace-wire-decode-report-composer-selection-response (value)
  "Decode VALUE as `ReportComposerSelectionResponse'.  THE ARM IS THE OUTCOME."
  (let* ((message "ReportComposerSelectionResponse")
         (object (zettel-workspace-wire--object message value)))
    (zettel-workspace-wire--check-keys "ReportComposerSelectionResponse" object '(success error))
    (zettel-workspace-wire--decoded
     message
     (zettel-workspace-wire--decode-oneof
      message 'result object
      '((success :success zettel-workspace-wire-decode-report-composer-selection-success)
        (error :error zettel-workspace-wire-decode-report-composer-selection-error))))))

(provide 'wire-host)

;;; wire-host.el ends here
