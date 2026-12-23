;;; wire-verbs.el --- protojson codec for the zettel.v1 verbs -*- lexical-binding: t; -*-

;;; Commentary:

;; The protojson CODEC for the zettel.v1 WORKSPACE VERBS and DAEMON-ADMIN
;; verbs Emacs calls: CreateWorkspace, RegisterRepository, OpenWorkspace,
;; KillWorkspace, FinishWorkspace, WithdrawWorkspaceFinish,
;; RestartWorkspace, SetWorkspacePriority, SetWorkspaceBacklogged,
;; SwapWorkspaces, MoveWorkspace, SubmitPrompt, UpdateShutdownSchedule, Deploy,
;; UpdateMergeQueue, UpdateRemoteControlMode, DaemonHealth, SessionHealth
;; and ReportLatencies.
;;
;; SCOPE.  This file owns exactly the messages declared in those endpoint
;; protos.  The shared leaf vocabularies — WorkspaceRef, RepositoryRef,
;; UserSaid, PromptOrigin, DrainReason, WorkspacePriority, TurnId — live in
;; `wire-common.el' and are reached through the fixed names declared below;
;; they are never re-implemented here.
;;
;; PROTO -> CODE MAPPING.  One BASE function per message, where that
;; message's validation lives exactly once, plus one dedicated function per
;; NON-PRIMITIVE USE SITE (a message-typed field or a oneof arm) that
;; delegates to the child's base.  Primitives get no wrapper.  Where a use
;; site's derived name would COLLIDE with the child's own base name (e.g. a
;; message `Foo' reached through a `foo' arm of its own parent, where both
;; spell `zettel-workspace-wire-{en,de}code-foo'), the base IS the use-site
;; function: the delegation would be the identity, and two definitions of one
;; name are not possible.
;;
;; WIRE SHAPE (binding, docs/overhaul/elisp-fanout.md §2).  Keys are
;; protojson lowerCamel symbols.  Bools are `t' / `:false'.  int64 is emitted
;; as an integer (Go accepts numbers) and accepted from callers as an integer
;; or a decimal string.  A set EMPTY MESSAGE is `nil', which `json-serialize'
;; writes as `{}' and `json-parse-string' reads back as `nil'.  Repeated
;; fields are lists on the elisp side.
;;
;; ELISP SHAPE.  Messages are plists with kebab-case keywords.  A oneof is
;; `(:arm KEYWORD :value V)', where V is the decoded arm message and `nil'
;; for an empty arm.  An OPTIONAL EMPTY MESSAGE — where presence itself is
;; the fact (CreateWorkspaceFork, CreateWorkspaceUngatedConsent) — is `t'
;; when present and nil when absent, because `nil' cannot express "set" for
;; a message with no fields.
;;
;; VALIDATION INVARIANT.  An unset non-optional field, an unset oneof, two
;; arms of one oneof, an unknown field and an unknown arm are all contract
;; breaches: each logs at ERROR and signals `zettel-workspace-wire-error' with data
;; (MESSAGE FIELD REASON).  Requests are built only from complete values, so
;; an incomplete request errors BEFORE it can be sent.
;;
;; Empty `<Rpc>Error' messages are deliberate: refusal arms are derived from
;; the daemon's real refusal sites as they are written.  A future arm
;; therefore arrives here as an UNKNOWN KEY and is refused loudly — by
;; design, so the arm is threaded through deliberately.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)

;; wire-common.el (concurrent sibling module) owns the shared leaf codecs and
;; the `zettel-workspace-wire-error' definition.
(declare-function zettel-workspace-wire--fail "zettel-workspace-wire-common" (message field reason))
(declare-function zettel-workspace-wire-decode-not-yet-adopted "zettel-workspace-wire-common" (message-name value))
(declare-function zettel-workspace-wire--decoded "zettel-workspace-wire-common" (message-name value))
(declare-function zettel-workspace-wire-decode-inside-temporary-directory "zettel-workspace-wire-common" (message-name value))
(declare-function zettel-workspace-wire--object "zettel-workspace-wire-common" (message-name value))
(declare-function zettel-workspace-wire--decode-roster-revision-success "zettel-workspace-wire-common" (message-name value))
(declare-function zettel-workspace-wire--encode-string "zettel-workspace-wire-common" (message-name field value))
(declare-function zettel-workspace-wire--check-keys "zettel-workspace-wire-common" (message-name object allowed))
(declare-function zettel-workspace-wire--decode-oneof "zettel-workspace-wire-common"
                  (message-name oneof object arms &optional unset-legal))
(declare-function zettel-workspace-wire--encode-empty "zettel-workspace-wire-common" (message-name value))
(declare-function zettel-workspace-wire--decode-bool "zettel-workspace-wire-common" (message-name field object))
(declare-function zettel-workspace-wire--decode-int64 "zettel-workspace-wire-common" (message-name field object))
(declare-function zettel-workspace-wire--decode-uint32 "zettel-workspace-wire-common" (message-name field object))
(declare-function zettel-workspace-wire--decode-repeated-string "zettel-workspace-wire-common" (message-name field object))
(declare-function zettel-workspace-wire--decode-optional-int64 "zettel-workspace-wire-common" (message-name field object))
(declare-function zettel-workspace-wire--decode-optional-uint64 "zettel-workspace-wire-common" (message-name field object))
(declare-function zettel-workspace-wire--decode-repeated "zettel-workspace-wire-common" (message-name field object decoder))
(declare-function zettel-workspace-wire--decode-optional-string "zettel-workspace-wire-common" (message-name field object))
(declare-function zettel-workspace-wire--decode-optional-message "zettel-workspace-wire-common" (message-name field object decoder))
(declare-function zettel-workspace-wire--decode-message "zettel-workspace-wire-common" (message-name field object decoder))
(declare-function zettel-workspace-wire-decode-lock-holder-failure "zettel-workspace-wire-common" (value))
(declare-function zettel-workspace-wire--decode-double "zettel-workspace-wire-common" (message-name field object))
(declare-function zettel-workspace-wire-encode-workspace-ref "zettel-workspace-wire-common" (ref))
(declare-function zettel-workspace-wire-encode-image-block "zettel-workspace-wire-common" (value))
(declare-function zettel-workspace-wire-decode-workspace-ref "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-workspace-has-open-children "zettel-workspace-wire-common" (value))
(declare-function zettel-workspace-wire-decode-workspace-parent-not-open "zettel-workspace-wire-common" (value))
(declare-function zettel-workspace-wire-encode-repository-ref "zettel-workspace-wire-common" (ref))
(declare-function zettel-workspace-wire-decode-repository-ref "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-encode-user-said "zettel-workspace-wire-common" (said))
(declare-function zettel-workspace-wire-decode-user-said "zettel-workspace-wire-common" (value))
(declare-function zettel-workspace-wire-encode-prompt-origin "zettel-workspace-wire-common" (origin))
(declare-function zettel-workspace-wire-encode-drain-reason "zettel-workspace-wire-common" (reason))
(declare-function zettel-workspace-wire-encode-workspace-priority "zettel-workspace-wire-common" (priority))
(declare-function zettel-workspace-wire-decode-turn-id "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-encode-turn-id "zettel-workspace-wire-common" (turn))
(declare-function zettel-workspace-wire-encode-feed-id "zettel-workspace-wire-common" (feedid))
(declare-function zettel-workspace-wire-decode-feed-id "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-shim-start-failed "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-shim-died "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-link-severed "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-resume-failed "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-bounce-died "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-bounce-unknown "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-classifier-failed "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-shim-reported "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-conversation-abandoned "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-session-absent "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-watch-open-refused "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-daemon-state-unreadable "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-adoption-window-expired "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-final-answer-unresolved "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-vendor-start-retrying "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-vendor-start-rejected "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-vendor-start-failed "zettel-workspace-wire-common" (json))
(declare-function zettel-workspace-wire-decode-session-fault-keepalive-undelivered "zettel-workspace-wire-common" (json))

;; core.el's canonical logging ladder.
(declare-function zettel-workspace-wire--decode-optional-double "wire-common" (message-name field object))


;;;; ---- Shared primitives ----------------------------------------------

(defconst zettel-workspace-wire-verbs--has-open-children-arm
  (list 'hasOpenChildren :has-open-children #'zettel-workspace-wire-decode-workspace-has-open-children)
  "The `has_open_children' family refusal, as a decode-oneof arm.
Every error that carries it spells it identically (zettel.v1
family.proto).")

(defconst zettel-workspace-wire-verbs--repository-lead-arm
  (list 'repositoryLead :repository-lead #'zettel-workspace-wire-decode-workspace-leads-repository)
  "The `repository_lead' family refusal, as a decode-oneof arm.
Every error that carries it spells it identically (zettel.v1
family.proto): the workspace is its repository's lead, which never
leaves the open workspaces.")

(defconst zettel-workspace-wire-verbs--parent-not-open-arm
  (list 'parentNotOpen :parent-not-open #'zettel-workspace-wire-decode-workspace-parent-not-open)
  "The `parent_not_open' family refusal, as a decode-oneof arm.
Every error that carries it spells it identically (zettel.v1
family.proto).")

(defun zettel-workspace-wire-verbs--fail (message field reason)
  "Log a contract breach at ERROR and signal `zettel-workspace-wire-error'.
MESSAGE names the protobuf message, FIELD the offending field or oneof,
REASON the breach.  Delegates to `zettel-workspace-wire--fail', which is the ONE
place in the codec that turns a breach into the typed signal; this file
keeps its own name only because every call site inside it reads better
that way."
  (zettel-workspace-wire--fail message field reason))

(defun zettel-workspace-wire-verbs--object (message json)
  "Return JSON when it is a decoded protojson object for MESSAGE, else fail.
`json-parse-string' with `:object-type alist' yields nil for `{}' and an
alist of (SYMBOL . VALUE) otherwise; anything else at a message position
is a contract breach."
  (if (or (null json)
          (and (consp json) (consp (car json)) (symbolp (caar json))))
      json
    (zettel-workspace-wire-verbs--fail message "-" "not a protojson object")))

(defun zettel-workspace-wire-verbs--check-keys (message json allowed)
  "Signal unless every key of JSON is in ALLOWED, for MESSAGE.
This is the unknown-field refusal: the same strictness a generated client
enforces, so a field the daemon adds without threading it here is loud
rather than silently dropped."
  (zettel-workspace-wire-verbs--object message json)
  (dolist (cell json)
    (unless (memq (car cell) allowed)
      (zettel-workspace-wire-verbs--fail message (symbol-name (car cell)) "unknown field")))
  json)

(defun zettel-workspace-wire-verbs--decode-empty (message json)
  "Decode an EMPTY protobuf MESSAGE from JSON, returning nil.
Any field at all is unknown, so this is the whole validation."
  (zettel-workspace-wire-verbs--check-keys message json nil)
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-decode-empty message={message}" :message message)
  nil)

(defun zettel-workspace-wire-decode-workspace-leads-repository (json)
  "Decode WorkspaceLeadsRepository from JSON.  Empty: the arm is the fact."
  (zettel-workspace-wire-verbs--decode-empty "WorkspaceLeadsRepository" json))

(defun zettel-workspace-wire-verbs--empty-arm (message)
  "Return a decoder for the empty refusal arm MESSAGE."
  (lambda (json) (zettel-workspace-wire-verbs--decode-empty message json)))

(defun zettel-workspace-wire-verbs--not-yet-adopted-arm (message)
  "Return a decoder for the `not_yet_adopted' refusal arm MESSAGE.
The arm names the daemon serving the workspace meanwhile
\(`zettel-workspace-wire-decode-not-yet-adopted')."
  (lambda (json) (zettel-workspace-wire-decode-not-yet-adopted message json)))

(defun zettel-workspace-wire-verbs--decode-oneof (message field json arms)
  "Decode the oneof FIELD of MESSAGE from JSON into (:arm KEYWORD :value V).
ARMS is a list of (WIRE-SYMBOL KEYWORD DECODER).  Exactly one arm must be
set: none is an unset oneof, more than one is a malformed message, and
both are contract breaches."
  (let (found)
    (dolist (arm arms)
      (let ((cell (assq (car arm) json)))
        (when cell (push (cons arm cell) found))))
    (cond
     ((null found)
      (zettel-workspace-wire-verbs--fail message field "oneof is unset"))
     ((cdr found)
      (zettel-workspace-wire-verbs--fail message field "two oneof arms are set"))
     (t
      (let* ((hit (car found))
             (arm (car hit))
             (cell (cdr hit)))
        (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-decode-oneof message={message} field={field} arm={arm}"
                          :message message :field field :arm (nth 1 arm))
        (list :arm (nth 1 arm)
              :value (funcall (nth 2 arm) (cdr cell))))))))

(defun zettel-workspace-wire-verbs--decode-result (message json success error)
  "Decode MESSAGE's standard `result' oneof from JSON.
SUCCESS and ERROR are the two arms' use-site decoders."
  (zettel-workspace-wire-verbs--check-keys message json '(success error))
  (zettel-workspace-wire-verbs--decode-oneof
   message "result" json
   (list (list 'success :success success)
         (list 'error :error error))))

(defun zettel-workspace-wire-verbs--decode-accepting-result (message json success error accepted)
  "Decode MESSAGE's `result' oneof from JSON, with its option-B `accepted' arm.
A verb whose request carries an op id is answered `accepted' in place of
`success' (CreateWorkspace, KillWorkspace): three arms, not
the standard two.  SUCCESS, ERROR and ACCEPTED are the arms' decoders."
  (zettel-workspace-wire-verbs--check-keys message json '(success error accepted))
  (zettel-workspace-wire-verbs--decode-oneof
   message "result" json
   (list (list 'success :success success)
         (list 'error :error error)
         (list 'accepted :accepted accepted))))

(defun zettel-workspace-wire-verbs--append-op-id (out request)
  "Return OUT, an encoded request alist, with REQUEST's optional op id last.
Every verb that carries a client-minted op id carries it the same way:
absent, the request is sent without it; present, it rides as `opId'."
  (if (plist-get request :op-id)
      (append out (list (cons 'opId (plist-get request :op-id))))
    out))

(defun zettel-workspace-wire-verbs--decode-string (message field json)
  "Decode the non-optional string FIELD of MESSAGE out of JSON.
protojson omits default-valued scalars, so an absent field is the proto3
default (the empty string); a present non-string is a breach."
  (let ((cell (assq field json)))
    (cond
     ((null cell) "")
     ((stringp (cdr cell)) (cdr cell))
     (t (zettel-workspace-wire-verbs--fail message (symbol-name field) "not a string")))))

(defun zettel-workspace-wire-verbs--decode-repeated (message field json decoder)
  "Decode the repeated message FIELD of MESSAGE out of JSON with DECODER.
An absent field is the empty list, protojson's spelling of `no elements'."
  (let ((cell (assq field json)))
    (cond
     ((null cell) nil)
     ((listp (cdr cell)) (mapcar decoder (cdr cell)))
     (t (zettel-workspace-wire-verbs--fail message (symbol-name field) "not an array")))))

(defun zettel-workspace-wire-verbs--decode-repeated-string (message field json)
  "Decode the repeated string FIELD of MESSAGE out of JSON as a list.
An absent field is the empty list, protojson's spelling of `no elements';
a non-string element is a contract breach."
  (let ((cell (assq field json)))
    (cond
     ((null cell) nil)
     ((listp (cdr cell))
      (dolist (element (cdr cell))
        (unless (stringp element)
          (zettel-workspace-wire-verbs--fail message (symbol-name field) "not a string")))
      (append (cdr cell) nil))
     (t (zettel-workspace-wire-verbs--fail message (symbol-name field) "not an array")))))

(defun zettel-workspace-wire-verbs--require (message field value)
  "Return VALUE, or fail because MESSAGE's non-optional FIELD is unset."
  (or value
      (zettel-workspace-wire-verbs--fail message field "required field is unset")))

(defun zettel-workspace-wire-verbs--decode-required-message (message field json decoder)
  "Decode MESSAGE's REQUIRED message FIELD (a symbol) out of JSON with DECODER.
An absent or null field is a contract breach."
  (let ((cell (assq field json)))
    (unless (and cell (not (eq (cdr cell) :null)))
      (zettel-workspace-wire-verbs--fail message (symbol-name field) "required field is unset"))
    (funcall decoder (cdr cell))))

(defun zettel-workspace-wire-verbs--decode-optional-message (message field json decoder)
  "Decode MESSAGE's OPTIONAL message FIELD (a symbol) out of JSON with DECODER.
Returns nil when the field is absent: presence is the fact.  MESSAGE names
the owner for the decoder's own diagnostics."
  (ignore message)
  (let ((cell (assq field json)))
    (when (and cell (not (eq (cdr cell) :null)))
      (funcall decoder (cdr cell)))))

(defun zettel-workspace-wire-verbs--require-string (message field value)
  "Return VALUE as MESSAGE's required non-blank string FIELD, or fail."
  (cond
   ((not (stringp value))
    (zettel-workspace-wire-verbs--fail message field "required field is unset"))
   ((string-empty-p value)
    (zettel-workspace-wire-verbs--fail message field "required string is empty"))
   (t value)))

(defun zettel-workspace-wire-verbs--decode-required-string (message field json)
  "Decode MESSAGE's REQUIRED string FIELD out of JSON; empty is a breach."
  (zettel-workspace-wire-verbs--require-string
   message (symbol-name field)
   (zettel-workspace-wire-verbs--decode-string message field json)))

(defun zettel-workspace-wire-verbs--encode-bool (value)
  "Encode elisp VALUE as a protojson bool, spelled explicitly."
  (if value t :false))

(defun zettel-workspace-wire-verbs--encode-int64 (message field value)
  "Encode VALUE as MESSAGE's int64 FIELD.
An integer rides the wire as a number, which Go's protojson accepts; a
decimal string is accepted from the caller (protojson's own int64
spelling) and normalized to that integer."
  (cond
   ((integerp value) value)
   ((and (stringp value) (string-match-p "\\`-?[0-9]+\\'" value))
    (string-to-number value))
   (t (zettel-workspace-wire-verbs--fail message field "not an int64"))))

(defun zettel-workspace-wire-verbs--encode-oneof (message field value arms)
  "Encode the oneof FIELD of MESSAGE from VALUE into a single protojson cell.
VALUE is (:arm KEYWORD :value V); ARMS is a list of (KEYWORD WIRE-SYMBOL
ENCODER).  An unset oneof and an unrecognized arm are contract breaches."
  (unless (and (consp value) (plist-member value :arm))
    (zettel-workspace-wire-verbs--fail message field "oneof is unset"))
  (let* ((keyword (plist-get value :arm))
         (arm (assq keyword arms)))
    (unless arm
      (zettel-workspace-wire-verbs--fail message field "unknown oneof arm"))
    (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-oneof message={message} field={field} arm={arm}"
                      :message message :field field :arm keyword)
    (cons (nth 1 arm) (funcall (nth 2 arm) (plist-get value :value)))))

;;;; ---- The agent API's choices (workspace_topology.proto) -------------
;;
;; NOTHING IS IMPLIED: every create names its requester, its context origin
;; and its relationship (child or peer), and every merge its requester and
;; its placement, so each is a REQUIRED oneof here and an unset one is
;; refused before it can be sent.  Where a workspace lands defaults by its
;; relationship, and the editor never names a landing target.

(defun zettel-workspace-wire-encode-workspace-requester-user (_value)
  "Encode WorkspaceRequesterUser.  Empty: the arm IS the fact."
  nil)

(defun zettel-workspace-wire-encode-workspace-requester-workspace (ref)
  "Encode WorkspaceRequesterWorkspace from the asking workspace\='s REF."
  (list (cons 'workspace
              (zettel-workspace-wire-encode-workspace-ref
               (zettel-workspace-wire-verbs--require "WorkspaceRequesterWorkspace" "workspace" ref)))))

(defun zettel-workspace-wire-encode-workspace-requester (value)
  "Encode WorkspaceRequester from oneof VALUE.
VALUE is (:arm :user) or (:arm :workspace :value REF)."
  (list (zettel-workspace-wire-verbs--encode-oneof
         "WorkspaceRequester" "asker" value
         (list (list :user 'user #'zettel-workspace-wire-encode-workspace-requester-user)
               (list :workspace 'workspace #'zettel-workspace-wire-encode-workspace-requester-workspace)))))

(defun zettel-workspace-wire-encode-workspace-context-origin-fresh (_value)
  "Encode WorkspaceContextOriginFresh.  Empty: the arm IS the fact."
  nil)

(defun zettel-workspace-wire-encode-workspace-context-origin-fork (ref)
  "Encode WorkspaceContextOriginFork from the forked workspace\='s REF."
  (list (cons 'workspace
              (zettel-workspace-wire-encode-workspace-ref
               (zettel-workspace-wire-verbs--require "WorkspaceContextOriginFork" "workspace" ref)))))

(defun zettel-workspace-wire-encode-workspace-context-origin (value)
  "Encode WorkspaceContextOrigin from oneof VALUE.
VALUE is (:arm :fresh) or (:arm :fork :value REF)."
  (list (zettel-workspace-wire-verbs--encode-oneof
         "WorkspaceContextOrigin" "origin" value
         (list (list :fresh 'fresh #'zettel-workspace-wire-encode-workspace-context-origin-fresh)
               (list :fork 'fork #'zettel-workspace-wire-encode-workspace-context-origin-fork)))))

(defun zettel-workspace-wire-encode-workspace-relationship-peer (_value)
  "Encode WorkspaceRelationshipPeer.  Empty: the arm IS the fact."
  nil)

(defun zettel-workspace-wire-encode-workspace-relationship-child (value)
  "Encode WorkspaceRelationshipChild from plist VALUE (:parent REF).
The parent is required: a child IS its parent's."
  (list (cons 'parent (zettel-workspace-wire-encode-workspace-ref
                       (zettel-workspace-wire-verbs--require "WorkspaceRelationshipChild" "parent"
                                                        (plist-get value :parent))))))

(defun zettel-workspace-wire-encode-workspace-relationship (value)
  "Encode WorkspaceRelationship from oneof VALUE.
VALUE is (:arm :peer) or (:arm :child :value (:parent REF))."
  (list (zettel-workspace-wire-verbs--encode-oneof
         "WorkspaceRelationship" "kind" value
         (list (list :peer 'peer #'zettel-workspace-wire-encode-workspace-relationship-peer)
               (list :child 'child #'zettel-workspace-wire-encode-workspace-relationship-child)))))

(defun zettel-workspace-wire-encode-merge-queue-placement-back (_value)
  "Encode MergeQueuePlacementBack.  Empty: the arm IS the fact."
  nil)

(defun zettel-workspace-wire-encode-merge-queue-placement-front (_value)
  "Encode MergeQueuePlacementFront.  Empty: the arm IS the fact."
  nil)

(defun zettel-workspace-wire-encode-merge-queue-placement (value)
  "Encode MergeQueuePlacement from oneof VALUE: (:arm :back) or (:arm :front)."
  (list (zettel-workspace-wire-verbs--encode-oneof
         "MergeQueuePlacement" "place" value
         (list (list :back 'back #'zettel-workspace-wire-encode-merge-queue-placement-back)
               (list :front 'front #'zettel-workspace-wire-encode-merge-queue-placement-front)))))

;;;; ---- CreateWorkspace: encode ----------------------------------------

(defun zettel-workspace-wire-encode-create-workspace-ungated-consent (_present)
  "Encode CreateWorkspaceUngatedConsent.  Empty: presence IS the consent."
  nil)

(defun zettel-workspace-wire-encode-create-workspace-one-shot-prompt (said)
  "Encode CreateWorkspaceOneShot's `prompt' use site from SAID."
  (zettel-workspace-wire-encode-user-said said))

(defun zettel-workspace-wire-encode-create-workspace-one-shot-context-workspace (ref)
  "Encode CreateWorkspaceOneShotContext's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-create-workspace-one-shot-context (ref)
  "Encode CreateWorkspaceOneShotContext from the context workspace\='s REF."
  (list (cons 'workspace
              (zettel-workspace-wire-encode-create-workspace-one-shot-context-workspace
               (zettel-workspace-wire-verbs--require "CreateWorkspaceOneShotContext" "workspace" ref)))))

(defun zettel-workspace-wire-encode-create-workspace-one-shot (value)
  "Encode CreateWorkspaceOneShot from plist VALUE.
VALUE is (:prompt SAID :relationship RELATIONSHIP :context WORKSPACE-REF).
The relationship is required.  A one-shot IS its prompt,
so the prompt is required: there is no finish choice, because what
happens on completion is the REPOSITORY\='s own directive, which the daemon
appends to the commission and the agent carries out.  CONTEXT, when
present, is the workspace the commission is about; the daemon opens the
commission with a note naming it."
  (let ((message "CreateWorkspaceOneShot"))
    (append
     (list (cons 'prompt
                 (zettel-workspace-wire-encode-create-workspace-one-shot-prompt
                  (zettel-workspace-wire-verbs--require message "prompt" (plist-get value :prompt))))
           (cons 'relationship
                 (zettel-workspace-wire-encode-workspace-relationship
                  (zettel-workspace-wire-verbs--require message "relationship" (plist-get value :relationship)))))
     (when (plist-get value :context)
       (list (cons 'context
                   (zettel-workspace-wire-encode-create-workspace-one-shot-context
                    (plist-get value :context))))))))

(defun zettel-workspace-wire-encode-create-workspace-standard-initial-prompt (said)
  "Encode CreateWorkspaceStandard's `initial_prompt' use site from SAID."
  (zettel-workspace-wire-encode-user-said said))

(defun zettel-workspace-wire-encode-create-workspace-standard (value)
  "Encode CreateWorkspaceStandard from plist VALUE.
The RELATIONSHIP is required: a child of a parent, or a peer.  Every
other field is optional: an absent initial prompt is an empty workspace,
and an absent name means the daemon mints one.  The editor names no landing
target, so the relationship\='s default
applies, and no deploy hooks: a workspace it creates deploys by its
repository\='s own config."
  (let ((out (list (cons 'relationship
                         (zettel-workspace-wire-encode-workspace-relationship
                          (zettel-workspace-wire-verbs--require "CreateWorkspaceStandard" "relationship"
                                                           (plist-get value :relationship)))))))
    (when (plist-get value :initial-prompt)
      (push (cons 'initialPrompt
                  (zettel-workspace-wire-encode-create-workspace-standard-initial-prompt
                   (plist-get value :initial-prompt)))
            out))
    (when (plist-get value :name)
      (push (cons 'name (plist-get value :name)) out))
    (nreverse out)))

(defun zettel-workspace-wire-encode-create-workspace-request-repository (ref)
  "Encode CreateWorkspaceRequest's `repository' use site from REF."
  (zettel-workspace-wire-encode-repository-ref ref))

(defun zettel-workspace-wire-encode-create-workspace-request-standard (value)
  "Encode CreateWorkspaceRequest's `standard' form arm from VALUE."
  (zettel-workspace-wire-encode-create-workspace-standard value))

(defun zettel-workspace-wire-encode-create-workspace-request-one-shot (value)
  "Encode CreateWorkspaceRequest's `one_shot' form arm from VALUE."
  (zettel-workspace-wire-encode-create-workspace-one-shot value))

(defun zettel-workspace-wire-encode-create-workspace-request-priority (priority)
  "Encode CreateWorkspaceRequest's `priority' use site from PRIORITY."
  (zettel-workspace-wire-encode-workspace-priority priority))

(defun zettel-workspace-wire-encode-create-workspace-request-allow-ungated (present)
  "Encode CreateWorkspaceRequest's `allow_ungated' use site from PRESENT."
  (zettel-workspace-wire-encode-create-workspace-ungated-consent present))

(defun zettel-workspace-wire-encode-workspace-originator-user-or-workspace ()
  "Encode WorkspaceOriginator as its `user_or_workspace\=' arm, which is empty:
the arm IS the fact."
  (list (list 'userOrWorkspace)))

(defun zettel-workspace-wire-encode-create-workspace-request (request)
  "Encode CreateWorkspaceRequest from plist REQUEST.
REQUEST is (:repository REPO-REF :form ONEOF :requester REQUESTER
:context-origin ORIGIN :model STRING :priority PRIORITY :allow-ungated
FLAG).  The repository, the form arm, the requester and the context
origin are required -- nothing is implied, so a request without one is
refused before it can be sent.  The originator is always the user\='s
(`user_or_workspace\='): the editor never speaks for the Slack emoji-ack
system.  Everything else is optional and absent
means what the proto says absence means: the daemon's default model, an
unprioritized workspace, no ungated consent."
  (let ((message "CreateWorkspaceRequest")
        out)
    (push (cons 'repository
                (zettel-workspace-wire-encode-create-workspace-request-repository
                 (zettel-workspace-wire-verbs--require message "repository"
                                                  (plist-get request :repository))))
          out)
    (push (zettel-workspace-wire-verbs--encode-oneof
           message "form" (plist-get request :form)
           (list (list :standard 'standard
                       #'zettel-workspace-wire-encode-create-workspace-request-standard)
                 (list :one-shot 'oneShot
                       #'zettel-workspace-wire-encode-create-workspace-request-one-shot)))
          out)
    (push (cons 'requester
                (zettel-workspace-wire-encode-workspace-requester
                 (zettel-workspace-wire-verbs--require message "requester" (plist-get request :requester))))
          out)
    (push (cons 'contextOrigin
                (zettel-workspace-wire-encode-workspace-context-origin
                 (zettel-workspace-wire-verbs--require message "context_origin" (plist-get request :context-origin))))
          out)
    ;; THE EDITOR IS THE USER, never the Slack emoji-ack system, so every
    ;; create it sends states the `user_or_workspace' originator the daemon
    ;; requires (zettel.v1.WorkspaceOriginator).
    (push (cons 'originator (zettel-workspace-wire-encode-workspace-originator-user-or-workspace)) out)
    (when (plist-get request :model)
      (push (cons 'model (plist-get request :model)) out))
    (when (plist-get request :priority)
      (push (cons 'priority (zettel-workspace-wire-encode-create-workspace-request-priority
                             (plist-get request :priority)))
            out))
    (when (plist-get request :allow-ungated)
      (push (cons 'allowUngated
                  (zettel-workspace-wire-encode-create-workspace-request-allow-ungated
                   (plist-get request :allow-ungated)))
            out))
    (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-create-workspace-request form={form}"
                      :form (plist-get (plist-get request :form) :arm))
    ;; THE OP ID OPTS INTO OPTION B. Present, the daemon acks at once and pushes
    ;; this create's progress on WatchDaemon keyed on it; absent, the create is
    ;; the legacy synchronous form.
    (zettel-workspace-wire-verbs--append-op-id (nreverse out) request)))


;;;; ---- CreateWorkspace: decode ----------------------------------------

(defun zettel-workspace-wire-decode-create-workspace-success-workspace (json)
  "Decode CreateWorkspaceSuccess's `workspace' use site from JSON."
  (zettel-workspace-wire-decode-workspace-ref json))

(defun zettel-workspace-wire-decode-create-workspace-success (json)
  "Decode CreateWorkspaceSuccess JSON as (:workspace REF :held-at-cold-gate H).
`workspace' is non-optional: a success without the minted identity is a
contract breach, not an empty success.  H is (:context-tokens N) when the
new session parked at its cold gate holds the initial prompt there, nil
otherwise."
  (let ((message "CreateWorkspaceSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace heldAtColdGate))
    (let ((held (cdr (assq 'heldAtColdGate json))))
      (list :workspace
            (zettel-workspace-wire-decode-create-workspace-success-workspace
             (zettel-workspace-wire-verbs--require message "workspace" (cdr (assq 'workspace json))))
            :held-at-cold-gate
            (and held (zettel-workspace-wire-decode-create-workspace-held-at-cold-gate held))))))

(defun zettel-workspace-wire-decode-create-workspace-held-at-cold-gate (json)
  "Decode CreateWorkspaceHeldAtColdGate from JSON into (:context-tokens N).
A uint64 arrives as a JSON string; an absent one is zero."
  (let ((message "CreateWorkspaceHeldAtColdGate"))
    (zettel-workspace-wire-verbs--check-keys message json '(contextTokens))
    (let ((tokens (cdr (assq 'contextTokens json))))
      (list :context-tokens (cond ((null tokens) 0)
                                  ((stringp tokens) (string-to-number tokens))
                                  (t tokens))))))

(defun zettel-workspace-wire-decode-create-workspace-ungated-without-consent (json)
  "Decode CreateWorkspaceUngatedWithoutConsent from JSON.  Empty: An ungated
permission mode was asked for without the explicit consent."
  (zettel-workspace-wire-verbs--decode-empty "CreateWorkspaceUngatedWithoutConsent" json))

(defun zettel-workspace-wire-decode-create-workspace-no-slug (json)
  "Decode CreateWorkspaceNoSlug from JSON.  Empty: No slug could be derived for
the workspace's branch and dir."
  (zettel-workspace-wire-verbs--decode-empty "CreateWorkspaceNoSlug" json))

(defun zettel-workspace-wire-decode-create-workspace-brief-missing (json)
  "Decode CreateWorkspaceBriefMissing from JSON into a plist (`:name').
The named brief file is absent."
  (let ((message "CreateWorkspaceBriefMissing"))
    (zettel-workspace-wire-verbs--check-keys message json '(name))
    (list :name (zettel-workspace-wire-verbs--decode-string
                       message 'name json))))

(defun zettel-workspace-wire-decode-create-workspace-unknown-repository (json)
  "Decode CreateWorkspaceUnknownRepository from JSON.  Empty: The repository
the form names is not one the daemon knows."
  (zettel-workspace-wire-verbs--decode-empty "CreateWorkspaceUnknownRepository" json))

(defun zettel-workspace-wire-decode-create-workspace-transferring-away (json)
  "Decode CreateWorkspaceTransferringAway from JSON into a plist (`:address').
The daemon is handing over and admitted no create; the successor at
`:address' creates it."
  (let ((message "CreateWorkspaceTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string
                    message 'address json))))

(defun zettel-workspace-wire-decode-create-workspace-standing-down (json)
  "Decode CreateWorkspaceStandingDown from JSON.  Empty: the daemon is
standing down with no successor listening and admitted no create."
  (zettel-workspace-wire-verbs--decode-empty "CreateWorkspaceStandingDown" json))

(defun zettel-workspace-wire-verbs--decode-ref-arm (message field json)
  "Decode MESSAGE, whose one FIELD names a `WorkspaceRef\', from JSON.
Returns (KEYWORD REF), KEYWORD being FIELD\'s keyword."
  (zettel-workspace-wire-verbs--check-keys message json (list field))
  (list (intern (concat ":" (symbol-name field)))
        (zettel-workspace-wire-verbs--decode-optional-message
         message field json #'zettel-workspace-wire-decode-workspace-ref)))

(defun zettel-workspace-wire-decode-create-workspace-unknown-fork-source (json)
  "Decode CreateWorkspaceUnknownForkSource from JSON into (:workspace REF).
The fork source workspace is not in the daemon's registry."
  (zettel-workspace-wire-verbs--decode-ref-arm "CreateWorkspaceUnknownForkSource" 'workspace json))

(defun zettel-workspace-wire-decode-create-workspace-unknown-context-workspace (json)
  "Decode CreateWorkspaceUnknownContextWorkspace from JSON into (:workspace REF).
The one-shot\='s context workspace is not in the daemon\='s registry."
  (zettel-workspace-wire-verbs--decode-ref-arm "CreateWorkspaceUnknownContextWorkspace" 'workspace json))

(defun zettel-workspace-wire-decode-create-workspace-error-unknown-context-workspace (json)
  "Decode CreateWorkspaceError's `unknown_context_workspace' cause arm."
  (zettel-workspace-wire-decode-create-workspace-unknown-context-workspace json))

(defun zettel-workspace-wire-decode-create-workspace-fork-source-has-no-conversation (json)
  "Decode CreateWorkspaceForkSourceHasNoConversation from JSON into
\(:workspace REF).  The fork source workspace has no conversation to copy."
  (zettel-workspace-wire-verbs--decode-ref-arm "CreateWorkspaceForkSourceHasNoConversation" 'workspace json))

(defun zettel-workspace-wire-decode-create-workspace-fork-source-has-no-finished-turn (json)
  "Decode CreateWorkspaceForkSourceHasNoFinishedTurn from JSON into
\(:workspace REF).  The fork source workspace is still in its
conversation\='s first turn, so a fork of it would carry nothing."
  (zettel-workspace-wire-verbs--decode-ref-arm "CreateWorkspaceForkSourceHasNoFinishedTurn" 'workspace json))

(defun zettel-workspace-wire-decode-create-workspace-name-reserved (json)
  "Decode CreateWorkspaceNameReserved from JSON into (:branch BRANCH).
The supplied name is reserved by a requested async merge whose merge
workspace has not been created yet; BRANCH is what the name resolves to."
  (let ((message "CreateWorkspaceNameReserved"))
    (zettel-workspace-wire-verbs--check-keys message json '(branch))
    (list :branch (zettel-workspace-wire-verbs--decode-string message 'branch json))))

(defun zettel-workspace-wire-decode-create-workspace-name-held (json)
  "Decode CreateWorkspaceNameHeld from JSON.
The answer is (:branch B :workspace REF :open O).  The supplied name is
already the name or branch of workspace REF, which has not landed; B is
the branch the name resolves to, and O is non-nil when REF is open."
  (let ((message "CreateWorkspaceNameHeld"))
    (zettel-workspace-wire-verbs--check-keys message json '(branch workspace open))
    (list :branch (zettel-workspace-wire-verbs--decode-string message 'branch json)
          :workspace (zettel-workspace-wire-verbs--decode-optional-message
                      message 'workspace json #'zettel-workspace-wire-decode-workspace-ref)
          :open (zettel-workspace-wire--decode-bool message 'open json))))

(defun zettel-workspace-wire-decode-create-workspace-error-name-held (json)
  "Decode CreateWorkspaceError's `name_held' cause arm."
  (zettel-workspace-wire-decode-create-workspace-name-held json))

(defun zettel-workspace-wire-decode-create-workspace-name-branch-exists (json)
  "Decode CreateWorkspaceNameBranchExists from JSON.
The answer is (:branch B :head H :landed-workspace REF).  The supplied
name resolves to branch B, which the repository already has at commit H
while no workspace that has not landed holds it.  REF is the landed
workspace that left the branch, which the landed-branch sweep kept; it
is nil for a branch no registered workspace ever held, cut by hand."
  (let ((message "CreateWorkspaceNameBranchExists"))
    (zettel-workspace-wire-verbs--check-keys message json '(branch head landedWorkspace))
    (list :branch (zettel-workspace-wire-verbs--decode-string message 'branch json)
          :head (zettel-workspace-wire-verbs--decode-string message 'head json)
          :landed-workspace (zettel-workspace-wire-verbs--decode-optional-message
                             message 'landedWorkspace json #'zettel-workspace-wire-decode-workspace-ref))))

(defun zettel-workspace-wire-decode-create-workspace-error-name-branch-exists (json)
  "Decode CreateWorkspaceError's `name_branch_exists' cause arm."
  (zettel-workspace-wire-decode-create-workspace-name-branch-exists json))

;; A SUPPLIED NAME THAT BREAKS THE NAMING RULE is refused before anything is
;; built (CreateWorkspaceError.invalid_name).  The arm says which component
;; broke which rule, so the sentence is worded from the arm alone.

(defconst zettel-workspace-wire-verbs--invalid-name-rule-arms
  (list (list 'slug :slug
              (zettel-workspace-wire-verbs--empty-arm "CreateWorkspaceInvalidNameSlug"))
        (list 'prefix :prefix
              (zettel-workspace-wire-verbs--empty-arm "CreateWorkspaceInvalidNamePrefix"))
        (list 'reserved :reserved
              (zettel-workspace-wire-verbs--empty-arm "CreateWorkspaceInvalidNameReserved")))
  "The `rule' oneof arms of CreateWorkspaceInvalidName, as decode-oneof arms.")

(defun zettel-workspace-wire-decode-create-workspace-invalid-name (json)
  "Decode CreateWorkspaceInvalidName from JSON into (:name N :component C :rule R).
N is the supplied name, trimmed; C is the `/'-separated component that
broke its rule, empty when that component is empty; R is `:slug' when
the last component is not a slug, `:prefix' when an earlier one is
not a prefix, and `:reserved' when the name ends in a standing
workspace's name (the merge queue lead's)."
  (let ((message "CreateWorkspaceInvalidName"))
    (zettel-workspace-wire-verbs--check-keys message json '(name component slug prefix reserved))
    (list :name (zettel-workspace-wire-verbs--decode-string message 'name json)
          :component (zettel-workspace-wire-verbs--decode-string message 'component json)
          :rule (plist-get (zettel-workspace-wire-verbs--decode-oneof
                            message "rule" json
                            zettel-workspace-wire-verbs--invalid-name-rule-arms)
                           :arm))))

(defun zettel-workspace-wire-decode-create-workspace-error-invalid-name (json)
  "Decode CreateWorkspaceError's `invalid_name' cause arm."
  (zettel-workspace-wire-decode-create-workspace-invalid-name json))

(defun zettel-workspace-wire-decode-create-workspace-error-name-reserved (json)
  "Decode CreateWorkspaceError's `name_reserved' cause arm."
  (zettel-workspace-wire-decode-create-workspace-name-reserved json))

(defun zettel-workspace-wire-decode-create-workspace-error-unknown-fork-source (json)
  "Decode CreateWorkspaceError's `unknown_fork_source' cause arm."
  (zettel-workspace-wire-decode-create-workspace-unknown-fork-source json))

(defun zettel-workspace-wire-decode-create-workspace-error-fork-source-has-no-conversation (json)
  "Decode CreateWorkspaceError's `fork_source_has_no_conversation' cause arm."
  (zettel-workspace-wire-decode-create-workspace-fork-source-has-no-conversation json))

(defun zettel-workspace-wire-decode-create-workspace-error-fork-source-has-no-finished-turn (json)
  "Decode CreateWorkspaceError's `fork_source_has_no_finished_turn' cause arm."
  (zettel-workspace-wire-decode-create-workspace-fork-source-has-no-finished-turn json))

(defun zettel-workspace-wire-decode-create-workspace-worktree-creation-failed (json)
  "Decode CreateWorkspaceWorktreeCreationFailed from JSON into a plist
(`:detail').
Creating the worktree failed."
  (zettel-workspace-wire-verbs--decode-detail "CreateWorkspaceWorktreeCreationFailed" json))

(defun zettel-workspace-wire-decode-create-workspace-spawn-failed (json)
  "Decode CreateWorkspaceSpawnFailed from JSON into a plist (`:detail\').
The created workspace's bring-up could not start a shim.  The SAME daemon
refusal `OpenWorkspaceSpawnFailed\' carries, and deliberately the same
shape: a create and an open raise it from one site."
  (zettel-workspace-wire-verbs--decode-detail "CreateWorkspaceSpawnFailed" json))

(defun zettel-workspace-wire-decode-create-workspace-one-shot-policy-missing (json)
  "Decode CreateWorkspaceOneShotPolicyMissing from JSON into a plist
(`:repository-root' `:policy-dir' `:missing-files').
A one-shot was asked for in a repository that states no one-shot policy
of its own.  A repository declares its policy in `.zettel/prompts\='
at its main checkout root; the daemon\='s own corpus is the policy of
exactly one repository and is never a fallback for another."
  (let ((message "CreateWorkspaceOneShotPolicyMissing"))
    (zettel-workspace-wire-verbs--check-keys message json '(repositoryRoot policyDir missingFiles))
    (list :repository-root (zettel-workspace-wire-verbs--decode-string
                       message 'repositoryRoot json)
          :policy-dir (zettel-workspace-wire-verbs--decode-string
                       message 'policyDir json)
          :missing-files (zettel-workspace-wire-verbs--decode-repeated-string
                       message 'missingFiles json))))

(defun zettel-workspace-wire-decode-create-workspace-naming-failed (json)
  "Decode CreateWorkspaceNamingFailed from JSON into a plist
(`:model\=' `:cause\=' `:attempts\=' `:answer\=').
EVERY DYNAMICALLY CREATED WORKSPACE IS NAMED BY THE MODEL, and this
create supplied no name and the naming call could not mint one.  There
is no word-truncation fallback, so the create is refused: `answer\=' is
the last thing the model said, when it said anything at all."
  (let ((message "CreateWorkspaceNamingFailed"))
    (zettel-workspace-wire-verbs--check-keys message json '(model cause attempts answer))
    (list :model (zettel-workspace-wire-verbs--decode-string
                       message 'model json)
          :cause (zettel-workspace-wire-verbs--decode-string
                       message 'cause json)
          :attempts (zettel-workspace-wire--decode-uint32 message 'attempts json)
          :answer (zettel-workspace-wire-verbs--decode-string
                       message 'answer json))))

(defun zettel-workspace-wire-decode-create-workspace-error-transferring-away (json)
  "Decode CreateWorkspaceError's `transferring_away' cause arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-transferring-away json))

(defun zettel-workspace-wire-decode-create-workspace-error-standing-down (json)
  "Decode CreateWorkspaceError's `standing_down' cause arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-standing-down json))

(defun zettel-workspace-wire-decode-create-workspace-error-ungated-without-consent (json)
  "Decode CreateWorkspaceError's `ungated_without_consent' cause arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-ungated-without-consent json))

(defun zettel-workspace-wire-decode-create-workspace-error-no-slug (json)
  "Decode CreateWorkspaceError's `no_slug' cause arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-no-slug json))

(defun zettel-workspace-wire-decode-create-workspace-error-brief-missing (json)
  "Decode CreateWorkspaceError's `brief_missing' cause arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-brief-missing json))

(defun zettel-workspace-wire-decode-create-workspace-error-unknown-repository (json)
  "Decode CreateWorkspaceError's `unknown_repository' cause arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-unknown-repository json))

(defun zettel-workspace-wire-decode-create-workspace-error-worktree-creation-failed (json)
  "Decode CreateWorkspaceError's `worktree_creation_failed' cause arm from
JSON."
  (zettel-workspace-wire-decode-create-workspace-worktree-creation-failed json))

(defun zettel-workspace-wire-decode-create-workspace-error-spawn-failed (json)
  "Decode CreateWorkspaceError's `spawn_failed' cause arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-spawn-failed json))

(defun zettel-workspace-wire-decode-create-workspace-error-one-shot-policy-missing (json)
  "Decode CreateWorkspaceError's `one_shot_policy_missing' cause arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-one-shot-policy-missing json))

(defun zettel-workspace-wire-decode-create-workspace-error-naming-failed (json)
  "Decode CreateWorkspaceError's `naming_failed' cause arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-naming-failed json))

(defun zettel-workspace-wire-decode-create-workspace-error-inside-temporary-directory (json)
  "Decode CreateWorkspaceError's `inside_temporary_directory' cause arm.
The repository, or the worktree the create would register, lies inside a
temporary directory; JSON carries the canonical `dir' and `temporary_root'."
  (zettel-workspace-wire-decode-inside-temporary-directory
   "CreateWorkspaceInsideTemporaryDirectory" json))

(defun zettel-workspace-wire-decode-create-workspace-error-unknown-owner (json)
  "Decode CreateWorkspaceError's `unknown_owner' arm into (:owner REF).
The child\='s owner is not in the registry, or is in another repository."
  (zettel-workspace-wire-verbs--decode-ref-arm
   "CreateWorkspaceUnknownOwner" 'owner json))

(defun zettel-workspace-wire-decode-create-workspace-error-unknown-requester (json)
  "Decode CreateWorkspaceError's `unknown_requester' arm into (:workspace REF).
The requesting workspace is not in the daemon\='s registry."
  (zettel-workspace-wire-verbs--decode-ref-arm
   "CreateWorkspaceUnknownRequester" 'workspace json))

;; A MODEL THE CREATING LOGIN DOES NOT KNOW is refused before anything is
;; built (CreateWorkspaceError.model_not_in_catalog / .model_catalog_unknown).
;; Both arms name the model and the login; the first carries the login's
;; catalog too, so the sentence can say what may be named instead.

(defun zettel-workspace-wire-decode-model-option (json)
  "Decode `conversation.v1.ModelOption\=' from JSON into a plist.
The plist is (:name NAME :display-name D :description DESC).  NAME is the
option\='s `model.name\=', the string a create names; `capabilities\=' is
accepted and not decoded, because no Emacs surface offers fast or auto
mode per model."
  (let ((message "ModelOption"))
    (zettel-workspace-wire-verbs--check-keys message json '(model displayName description capabilities))
    (list :name (plist-get (zettel-workspace-wire-decode-agent-model
                            (zettel-workspace-wire-verbs--require message "model" (alist-get 'model json)))
                           :name)
          :display-name (zettel-workspace-wire-verbs--decode-string message 'displayName json)
          :description (zettel-workspace-wire-verbs--decode-string message 'description json))))

(defun zettel-workspace-wire-decode-create-workspace-model-not-in-catalog (json)
  "Decode CreateWorkspaceModelNotInCatalog from JSON into a plist.
The plist is (:model M :config-dir D :options OPTIONS).  M is the model
as requested, D the login the workspace would spend as, and OPTIONS its
catalog as `zettel-workspace-wire-decode-model-option\=' plists."
  (let ((message "CreateWorkspaceModelNotInCatalog"))
    (zettel-workspace-wire-verbs--check-keys message json '(model configDir options))
    (list :model (zettel-workspace-wire-verbs--decode-string message 'model json)
          :config-dir (zettel-workspace-wire-verbs--decode-string message 'configDir json)
          :options (zettel-workspace-wire-verbs--decode-repeated
                    message 'options json #'zettel-workspace-wire-decode-model-option))))

(defun zettel-workspace-wire-decode-create-workspace-model-catalog-unknown (json)
  "Decode CreateWorkspaceModelCatalogUnknown from JSON.
The answer is (:model M :config-dir D): no session on login D has served
a catalog, so model M could not be named."
  (let ((message "CreateWorkspaceModelCatalogUnknown"))
    (zettel-workspace-wire-verbs--check-keys message json '(model configDir))
    (list :model (zettel-workspace-wire-verbs--decode-string message 'model json)
          :config-dir (zettel-workspace-wire-verbs--decode-string message 'configDir json))))

(defun zettel-workspace-wire-decode-create-workspace-error (json)
  "Decode CreateWorkspaceError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field.  The
source-branch, subagent and close-after arms, `origin_fetch_failed',
`origin_remote_missing' and `unknown_landing_target' are not decoded:
a create cut from a source branch, forking a subagent, closing another
workspace, cut from origin or naming a landing target is an agent\='s
request, never the editor\='s, so one answering an editor create is a
breach."
  (let ((message "CreateWorkspaceError"))
    (zettel-workspace-wire-verbs--check-keys message json '(ungatedWithoutConsent noSlug briefMissing unknownRepository worktreeCreationFailed spawnFailed oneShotPolicyMissing namingFailed insideTemporaryDirectory unknownForkSource forkSourceHasNoConversation forkSourceHasNoFinishedTurn nameReserved nameHeld nameBranchExists invalidName unknownContextWorkspace unknownOwner unknownRequester parentNotOpen transferringAway standingDown modelNotInCatalog modelCatalogUnknown lifecycleConfigInvalid creationHookFailed))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'ungatedWithoutConsent :ungated-without-consent #'zettel-workspace-wire-decode-create-workspace-error-ungated-without-consent)
         (list 'noSlug :no-slug #'zettel-workspace-wire-decode-create-workspace-error-no-slug)
         (list 'briefMissing :brief-missing #'zettel-workspace-wire-decode-create-workspace-error-brief-missing)
         (list 'unknownRepository :unknown-repository #'zettel-workspace-wire-decode-create-workspace-error-unknown-repository)
         (list 'worktreeCreationFailed :worktree-creation-failed #'zettel-workspace-wire-decode-create-workspace-error-worktree-creation-failed)
         (list 'spawnFailed :spawn-failed #'zettel-workspace-wire-decode-create-workspace-error-spawn-failed)
         (list 'oneShotPolicyMissing :one-shot-policy-missing #'zettel-workspace-wire-decode-create-workspace-error-one-shot-policy-missing)
         (list 'namingFailed :naming-failed #'zettel-workspace-wire-decode-create-workspace-error-naming-failed)
         (list 'insideTemporaryDirectory :inside-temporary-directory #'zettel-workspace-wire-decode-create-workspace-error-inside-temporary-directory)
         (list 'unknownForkSource :unknown-fork-source #'zettel-workspace-wire-decode-create-workspace-error-unknown-fork-source)
         (list 'forkSourceHasNoConversation :fork-source-has-no-conversation #'zettel-workspace-wire-decode-create-workspace-error-fork-source-has-no-conversation)
         (list 'forkSourceHasNoFinishedTurn :fork-source-has-no-finished-turn #'zettel-workspace-wire-decode-create-workspace-error-fork-source-has-no-finished-turn)
         (list 'nameReserved :name-reserved #'zettel-workspace-wire-decode-create-workspace-error-name-reserved)
         (list 'nameHeld :name-held #'zettel-workspace-wire-decode-create-workspace-error-name-held)
         (list 'nameBranchExists :name-branch-exists #'zettel-workspace-wire-decode-create-workspace-error-name-branch-exists)
         (list 'invalidName :invalid-name #'zettel-workspace-wire-decode-create-workspace-error-invalid-name)
         (list 'unknownContextWorkspace :unknown-context-workspace #'zettel-workspace-wire-decode-create-workspace-error-unknown-context-workspace)
         (list 'unknownOwner :unknown-owner #'zettel-workspace-wire-decode-create-workspace-error-unknown-owner)
         (list 'unknownRequester :unknown-requester #'zettel-workspace-wire-decode-create-workspace-error-unknown-requester)
         (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-create-workspace-error-transferring-away)
         (list 'standingDown :standing-down #'zettel-workspace-wire-decode-create-workspace-error-standing-down)
         (list 'modelNotInCatalog :model-not-in-catalog #'zettel-workspace-wire-decode-create-workspace-model-not-in-catalog)
         (list 'modelCatalogUnknown :model-catalog-unknown #'zettel-workspace-wire-decode-create-workspace-model-catalog-unknown)
         (list 'lifecycleConfigInvalid :lifecycle-config-invalid #'zettel-workspace-wire-decode-deploy-config-invalid)
         (list 'creationHookFailed :creation-hook-failed #'zettel-workspace-wire-decode-create-workspace-creation-hook-failed)
         zettel-workspace-wire-verbs--parent-not-open-arm)))))

(defun zettel-workspace-wire-decode-create-workspace-creation-hook-failed (json)
  "Decode CreateWorkspaceCreationHookFailed from JSON into
\(:path PATH :detail DETAIL :log-path LOG).  A creation-stage hook of the
repository failed, so the create was undone: PATH is the script (empty for
a prompt hook), DETAIL how it failed, LOG the file its output was kept in."
  (let ((message "CreateWorkspaceCreationHookFailed"))
    (zettel-workspace-wire-verbs--check-keys message json '(path detail logPath))
    (list :path (zettel-workspace-wire-verbs--decode-string message 'path json)
          :detail (zettel-workspace-wire-verbs--decode-string message 'detail json)
          :log-path (zettel-workspace-wire-verbs--decode-string message 'logPath json))))

(defun zettel-workspace-wire-decode-create-workspace-response-success (json)
  "Decode CreateWorkspaceResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-success json))

(defun zettel-workspace-wire-decode-create-workspace-response-error (json)
  "Decode CreateWorkspaceResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-error json))

(defun zettel-workspace-wire-decode-pending-create-ref (json)
  "Decode PendingCreateRef from JSON into (:id ID).
A pending create's identity, minted by the daemon and handed back as is."
  (let ((message "PendingCreateRef"))
    (zettel-workspace-wire-verbs--check-keys message json '(id))
    (list :id (zettel-workspace-wire-verbs--require-string
               message "id" (zettel-workspace-wire-verbs--decode-string message 'id json)))))

(defun zettel-workspace-wire-verbs--decode-pending-create-arm (message json)
  "Decode JSON as MESSAGE, a message whose one field names a pending create.
Answers (:create REF), REF the decoded `PendingCreateRef'.  Every create
arm that answers with a pending create, rather than a workspace, has this
shape, and a missing ref is a breach."
  (zettel-workspace-wire-verbs--check-keys message json '(create))
  (list :create (zettel-workspace-wire-decode-pending-create-ref
                 (zettel-workspace-wire-verbs--require message "create" (cdr (assq 'create json))))))

(defun zettel-workspace-wire-decode-create-workspace-waiting-for-network (json)
  "Decode CreateWorkspaceWaitingForNetwork from JSON into (:create REF).
The create is held until the network is restored: an answer, never a
failure.  REF is the pending create's `PendingCreateRef'."
  (zettel-workspace-wire-verbs--decode-pending-create-arm "CreateWorkspaceWaitingForNetwork" json))

(defun zettel-workspace-wire-decode-create-workspace-waiting-for-requester-turn (json)
  "Decode CreateWorkspaceWaitingForRequesterTurn from JSON into (:create REF).
A workspace forked itself in its first turn, so the create is held until
that turn ends: an answer, never a failure.  REF is the pending create's
`PendingCreateRef'."
  (zettel-workspace-wire-verbs--decode-pending-create-arm "CreateWorkspaceWaitingForRequesterTurn" json))

(defun zettel-workspace-wire-decode-create-workspace-joined (json)
  "Decode CreateWorkspaceJoined from JSON into (:create REF).
The request was identical to a pending create, which it joined."
  (zettel-workspace-wire-verbs--decode-pending-create-arm "CreateWorkspaceJoined" json))

(defun zettel-workspace-wire-decode-create-workspace-accepted (json)
  "Decode CreateWorkspaceAccepted from JSON into (:op-id ID :joined J).
The option-B ack: the create was accepted and detached to the background,
so the real outcome arrives on the WatchDaemon progress channel, not here.
J is nil for a create of its own, and the decoded `CreateWorkspaceJoined'
when the request joined an identical pending create."
  (let ((message "CreateWorkspaceAccepted"))
    (zettel-workspace-wire-verbs--check-keys message json '(opId joined))
    (list :op-id (zettel-workspace-wire-verbs--decode-string message 'opId json)
          :joined (when-let ((joined (assq 'joined json)))
                    (zettel-workspace-wire-decode-create-workspace-joined (cdr joined))))))

(defun zettel-workspace-wire-decode-create-workspace-response-accepted (json)
  "Decode CreateWorkspaceResponse's `accepted' arm from JSON."
  (zettel-workspace-wire-decode-create-workspace-accepted json))

(defun zettel-workspace-wire-decode-create-workspace-response (json)
  "Decode CreateWorkspaceResponse from JSON into (:arm ARM :value V).
Beside `success' and `error': `accepted' is the option-B ack answered when
the request carried an op_id, and `waiting-for-network' is the synchronous
form's answer for a create held until the network is restored."
  (let ((message "CreateWorkspaceResponse"))
    (zettel-workspace-wire-verbs--check-keys message json '(success error accepted waitingForNetwork))
    (zettel-workspace-wire-verbs--decode-oneof
     message "result" json
     (list (list 'success :success #'zettel-workspace-wire-decode-create-workspace-response-success)
           (list 'error :error #'zettel-workspace-wire-decode-create-workspace-response-error)
           (list 'accepted :accepted #'zettel-workspace-wire-decode-create-workspace-response-accepted)
           (list 'waitingForNetwork :waiting-for-network
                 #'zettel-workspace-wire-decode-create-workspace-waiting-for-network)))))


;;;; ---- OpenWorkspace --------------------------------------------------

(defun zettel-workspace-wire-encode-open-workspace-request-workspace (ref)
  "Encode OpenWorkspaceRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-open-workspace-request (request)
  "Encode OpenWorkspaceRequest from plist REQUEST (:workspace REF :op-id ID).
The OP ID IS OPTIONAL and changes nothing about how the rpc answers:
present, the daemon also pushes this open\='s stages on WatchDaemon keyed
on it; absent, the open reports only its terminal answer."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-open-workspace-request")
  (let ((out (list (cons 'workspace
                         (zettel-workspace-wire-encode-open-workspace-request-workspace
                          (zettel-workspace-wire-verbs--require "OpenWorkspaceRequest" "workspace"
                                                          (plist-get request :workspace)))))))
    (zettel-workspace-wire-verbs--append-op-id out request)))

(defun zettel-workspace-wire-decode-open-workspace-success (json)
  "Decode OpenWorkspaceSuccess from JSON.  Empty: the effects ride the streams."
  (zettel-workspace-wire-verbs--decode-empty "OpenWorkspaceSuccess" json))

(defun zettel-workspace-wire-decode-open-workspace-unknown-workspace (json)
  "Decode OpenWorkspaceUnknownWorkspace from JSON.  Empty: The workspace id is
not in the daemon's registry."
  (zettel-workspace-wire-verbs--decode-empty "OpenWorkspaceUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-open-workspace-workspace-ref-mismatch (json)
  "Decode OpenWorkspaceWorkspaceRefMismatch from JSON into a plist (`:registry-
dir').
The echoed dir disagrees with the registry's dir for this id."
  (let ((message "OpenWorkspaceWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string
                       message 'registryDir json))))

(defun zettel-workspace-wire-decode-open-workspace-transferring-away (json)
  "Decode OpenWorkspaceTransferringAway from JSON into a plist (`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((message "OpenWorkspaceTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string
                       message 'address json))))

(defun zettel-workspace-wire-decode-open-workspace-not-yet-adopted (json)
  "Decode OpenWorkspaceNotYetAdopted from JSON into (:address A).
A joining daemon has not adopted this workspace yet; A is the daemon
serving it meanwhile, nil when none does."
  (zettel-workspace-wire-decode-not-yet-adopted "OpenWorkspaceNotYetAdopted" json))

(defun zettel-workspace-wire-decode-open-workspace-session-deleted (json)
  "Decode OpenWorkspaceSessionDeleted from JSON.  Empty: The workspace's
session has been deleted and cannot be reopened."
  (zettel-workspace-wire-verbs--decode-empty "OpenWorkspaceSessionDeleted" json))

(defun zettel-workspace-wire-decode-open-workspace-transcript-missing (json)
  "Decode OpenWorkspaceTranscriptMissing from JSON into a plist (`:vendor-
session-id' `:searched-paths').
The vendor transcript to resume from is nowhere on disk."
  (let ((message "OpenWorkspaceTranscriptMissing"))
    (zettel-workspace-wire-verbs--check-keys message json '(vendorSessionId searchedPaths))
    (list :vendor-session-id (zettel-workspace-wire-verbs--decode-string
                       message 'vendorSessionId json)
          :searched-paths (zettel-workspace-wire-verbs--decode-repeated-string
                       message 'searchedPaths json))))

(defun zettel-workspace-wire-decode-open-workspace-spawn-failed (json)
  "Decode OpenWorkspaceSpawnFailed from JSON into a plist (`:detail').
Spawning the session's shim failed."
  (zettel-workspace-wire-verbs--decode-detail "OpenWorkspaceSpawnFailed" json))

(defun zettel-workspace-wire-decode-open-workspace-worktree-unrestorable (json)
  "Decode OpenWorkspaceWorktreeUnrestorable from JSON into a plist
\(`:dir', `:branch', `:detail').
The workspace's directory is gone and nothing is left to restore it from."
  (let ((message "OpenWorkspaceWorktreeUnrestorable"))
    (zettel-workspace-wire-verbs--check-keys message json '(dir branch detail))
    (list :dir (zettel-workspace-wire-verbs--decode-string message 'dir json)
          :branch (zettel-workspace-wire-verbs--decode-string message 'branch json)
          :detail (zettel-workspace-wire-verbs--decode-string message 'detail json))))

(defun zettel-workspace-wire-decode-open-workspace-not-merged (json)
  "Decode OpenWorkspaceNotMerged from JSON.  Empty: a revert of the merge
was asked of a workspace with no landed merge, and nothing was opened."
  (zettel-workspace-wire-verbs--decode-empty "OpenWorkspaceNotMerged" json))

(defun zettel-workspace-wire-decode-open-workspace-brief-missing (json)
  "Decode OpenWorkspaceBriefMissing from JSON into a plist (`:detail').
A revert of the merge was asked and its brief could not be composed;
nothing was opened."
  (zettel-workspace-wire-verbs--decode-detail "OpenWorkspaceBriefMissing" json))

(defun zettel-workspace-wire-decode-open-workspace-vendor-start-failed (json)
  "Decode OpenWorkspaceVendorStartFailed from JSON into a plist (`:detail\').
The shim came up but the VENDOR failed to start the session."
  (zettel-workspace-wire-verbs--decode-detail "OpenWorkspaceVendorStartFailed" json))

(defun zettel-workspace-wire-decode-open-workspace-lock-holder-unavailable-failure (json)
  "Decode OpenWorkspaceLockHolderUnavailable's `failure' field from JSON."
  (zettel-workspace-wire-decode-lock-holder-failure json))

(defun zettel-workspace-wire-decode-open-workspace-lock-holder-unavailable (json)
  "Decode OpenWorkspaceLockHolderUnavailable from JSON into a plist
\(`:failure'), a decoded `conversation.v1.LockHolderFailure'.
The session's shim's own kernel-lock holder failed: a broken lock helper,
never an ownership conflict."
  (let ((message "OpenWorkspaceLockHolderUnavailable"))
    (zettel-workspace-wire-verbs--check-keys message json '(failure))
    (list :failure (zettel-workspace-wire--decode-message
                    message 'failure json
                    #'zettel-workspace-wire-decode-open-workspace-lock-holder-unavailable-failure))))

(defun zettel-workspace-wire-decode-open-workspace-error-unknown-workspace (json)
  "Decode OpenWorkspaceError's `unknown_workspace' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-unknown-workspace json))

(defun zettel-workspace-wire-decode-open-workspace-error-workspace-ref-mismatch (json)
  "Decode OpenWorkspaceError's `workspace_ref_mismatch' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-workspace-ref-mismatch json))

(defun zettel-workspace-wire-decode-open-workspace-error-transferring-away (json)
  "Decode OpenWorkspaceError's `transferring_away' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-transferring-away json))

(defun zettel-workspace-wire-decode-open-workspace-error-not-yet-adopted (json)
  "Decode OpenWorkspaceError's `not_yet_adopted' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-not-yet-adopted json))

(defun zettel-workspace-wire-decode-open-workspace-error-session-deleted (json)
  "Decode OpenWorkspaceError's `session_deleted' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-session-deleted json))

(defun zettel-workspace-wire-decode-open-workspace-error-transcript-missing (json)
  "Decode OpenWorkspaceError's `transcript_missing' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-transcript-missing json))

(defun zettel-workspace-wire-decode-open-workspace-error-spawn-failed (json)
  "Decode OpenWorkspaceError's `spawn_failed' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-spawn-failed json))

(defun zettel-workspace-wire-decode-open-workspace-error-vendor-start-failed (json)
  "Decode OpenWorkspaceError's `vendor_start_failed\' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-vendor-start-failed json))

(defun zettel-workspace-wire-decode-open-workspace-error-lock-holder-unavailable (json)
  "Decode OpenWorkspaceError's `lock_holder_unavailable' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-lock-holder-unavailable json))

(defun zettel-workspace-wire-decode-open-workspace-error-worktree-unrestorable (json)
  "Decode OpenWorkspaceError's `worktree_unrestorable' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-worktree-unrestorable json))

(defun zettel-workspace-wire-decode-open-workspace-error-not-merged (json)
  "Decode OpenWorkspaceError's `not_merged' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-not-merged json))

(defun zettel-workspace-wire-decode-open-workspace-error-brief-missing (json)
  "Decode OpenWorkspaceError's `brief_missing' cause arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-brief-missing json))

(defun zettel-workspace-wire-decode-open-workspace-error-purging (json)
  "Decode OpenWorkspaceError's `purging' cause arm from JSON.  Empty: the
finished workspace is being purged, so it cannot be reopened."
  (zettel-workspace-wire-verbs--decode-empty "OpenWorkspacePurging" json))

(defun zettel-workspace-wire-decode-open-workspace-error (json)
  "Decode OpenWorkspaceError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "OpenWorkspaceError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted sessionDeleted transcriptMissing spawnFailed vendorStartFailed lockHolderUnavailable worktreeUnrestorable notMerged briefMissing parentNotOpen purging))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-open-workspace-error-unknown-workspace)
         (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-open-workspace-error-workspace-ref-mismatch)
         (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-open-workspace-error-transferring-away)
         (list 'notYetAdopted :not-yet-adopted #'zettel-workspace-wire-decode-open-workspace-error-not-yet-adopted)
         (list 'sessionDeleted :session-deleted #'zettel-workspace-wire-decode-open-workspace-error-session-deleted)
         (list 'transcriptMissing :transcript-missing #'zettel-workspace-wire-decode-open-workspace-error-transcript-missing)
         (list 'spawnFailed :spawn-failed #'zettel-workspace-wire-decode-open-workspace-error-spawn-failed)
         (list 'vendorStartFailed :vendor-start-failed #'zettel-workspace-wire-decode-open-workspace-error-vendor-start-failed)
         (list 'lockHolderUnavailable :lock-holder-unavailable #'zettel-workspace-wire-decode-open-workspace-error-lock-holder-unavailable)
         (list 'worktreeUnrestorable :worktree-unrestorable #'zettel-workspace-wire-decode-open-workspace-error-worktree-unrestorable)
         (list 'notMerged :not-merged #'zettel-workspace-wire-decode-open-workspace-error-not-merged)
         (list 'briefMissing :brief-missing #'zettel-workspace-wire-decode-open-workspace-error-brief-missing)
         zettel-workspace-wire-verbs--parent-not-open-arm
         (list 'purging :purging #'zettel-workspace-wire-decode-open-workspace-error-purging))))))

(defun zettel-workspace-wire-decode-open-workspace-response-success (json)
  "Decode OpenWorkspaceResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-success json))

(defun zettel-workspace-wire-decode-open-workspace-response-error (json)
  "Decode OpenWorkspaceResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-open-workspace-error json))

(defun zettel-workspace-wire-decode-open-workspace-response (json)
  "Decode OpenWorkspaceResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "OpenWorkspaceResponse" json
   #'zettel-workspace-wire-decode-open-workspace-response-success
   #'zettel-workspace-wire-decode-open-workspace-response-error))


;;;; ---- ListWorkspaceTranscripts --------------------------------------

(defun zettel-workspace-wire-encode-list-workspace-transcripts-request-workspace (ref)
  "Encode ListWorkspaceTranscriptsRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-list-workspace-transcripts-request (request)
  "Encode ListWorkspaceTranscriptsRequest from plist REQUEST (:workspace REF)."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-list-workspace-transcripts-request")
  (list (cons 'workspace
              (zettel-workspace-wire-encode-list-workspace-transcripts-request-workspace
               (zettel-workspace-wire-verbs--require "ListWorkspaceTranscriptsRequest" "workspace"
                                               (plist-get request :workspace))))))

(defun zettel-workspace-wire-decode-agent-model (json)
  "Decode `conversation.v1.AgentModel' from JSON into (:name NAME).
The model\='s identity carries the model id and nothing else; every use
site of the message decodes it here."
  (let ((message "AgentModel"))
    (zettel-workspace-wire-verbs--check-keys message json '(name))
    (list :name (zettel-workspace-wire-verbs--decode-string message 'name json))))

(defun zettel-workspace-wire-decode-workspace-transcript-last-model (json)
  "Decode WorkspaceTranscript's `last_model' use site from JSON."
  (zettel-workspace-wire-decode-agent-model json))

(defun zettel-workspace-wire-decode-workspace-transcript-current (json)
  "Decode WorkspaceTranscriptCurrent from JSON.  Empty: presence IS the fact —
this is the conversation the workspace runs NOW."
  (zettel-workspace-wire-verbs--decode-empty "WorkspaceTranscriptCurrent" json)
  t)

(defun zettel-workspace-wire-decode-workspace-transcript-cleared (json)
  "Decode WorkspaceTranscriptCleared from JSON into a plist (`:at-ms').
The conversation's most recent boundary is a context clear, so it resumes
empty rather than at `context_tokens'."
  (let ((message "WorkspaceTranscriptCleared"))
    (zettel-workspace-wire-verbs--check-keys message json '(atMs))
    (list :at-ms (zettel-workspace-wire--decode-int64 message 'atMs json))))

(defun zettel-workspace-wire-decode-workspace-transcript-active (json)
  "Decode WorkspaceTranscriptActive from JSON into a plist (`:at-ms').
Something is writing to the transcript right now; a bind is refused on it."
  (let ((message "WorkspaceTranscriptActive"))
    (zettel-workspace-wire-verbs--check-keys message json '(atMs))
    (list :at-ms (zettel-workspace-wire--decode-int64 message 'atMs json))))

(defun zettel-workspace-wire-decode-workspace-transcript-held (json)
  "Decode WorkspaceTranscriptHeld from JSON into a plist (`:workspace').
ANOTHER workspace in the daemon's registry is bound to this conversation,
and the arm NAMES it so a client can say which."
  (let ((message "WorkspaceTranscriptHeld"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace))
    (list :workspace (zettel-workspace-wire-decode-workspace-ref
                      (cdr (assq 'workspace json))))))

(defun zettel-workspace-wire-decode-workspace-transcript (json)
  "Decode one WorkspaceTranscript from JSON into a plist.
Keys: `:vendor-session-id' `:last-request-at-ms' `:context-tokens'
`:last-model' `:opening' `:prompts' `:current' `:cleared' `:active'
`:held'.

EVERY OPTIONAL FIELD DECODES TO nil WHEN THE TRANSCRIPT STATED NOTHING,
never to a zero: a chooser that cannot tell an absence from a zero ranks
the conversation nobody could read as the smallest one."
  (let ((message "WorkspaceTranscript"))
    (zettel-workspace-wire-verbs--check-keys
     message json
     '(vendorSessionId lastRequestAtMs contextTokens lastModel opening prompts
       current cleared active held))
    (list :vendor-session-id (zettel-workspace-wire-verbs--decode-string message 'vendorSessionId json)
          :last-request-at-ms (when (assq 'lastRequestAtMs json)
                                (zettel-workspace-wire--decode-int64 message 'lastRequestAtMs json))
          :context-tokens (when (assq 'contextTokens json)
                            (zettel-workspace-wire--decode-int64 message 'contextTokens json))
          :last-model (zettel-workspace-wire--decode-optional-message
                       message 'lastModel json
                       #'zettel-workspace-wire-decode-workspace-transcript-last-model)
          :opening (zettel-workspace-wire--decode-optional-string message 'opening json)
          :prompts (zettel-workspace-wire--decode-uint32 message 'prompts json)
          :current (zettel-workspace-wire--decode-optional-message
                    message 'current json
                    #'zettel-workspace-wire-decode-workspace-transcript-current)
          :cleared (zettel-workspace-wire--decode-optional-message
                    message 'cleared json
                    #'zettel-workspace-wire-decode-workspace-transcript-cleared)
          :active (zettel-workspace-wire--decode-optional-message
                   message 'active json
                   #'zettel-workspace-wire-decode-workspace-transcript-active)
          :held (zettel-workspace-wire--decode-optional-message
                 message 'held json
                 #'zettel-workspace-wire-decode-workspace-transcript-held))))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-success (json)
  "Decode ListWorkspaceTranscriptsSuccess from JSON into (:transcripts LIST).
An EMPTY list is a success: a directory with no conversations is an answer."
  (let ((message "ListWorkspaceTranscriptsSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(transcripts))
    (list :transcripts (zettel-workspace-wire-verbs--decode-repeated
                        message 'transcripts json
                        #'zettel-workspace-wire-decode-workspace-transcript))))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-unknown-workspace (json)
  "Decode ListWorkspaceTranscriptsUnknownWorkspace from JSON.  Empty."
  (zettel-workspace-wire-verbs--decode-empty "ListWorkspaceTranscriptsUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-workspace-ref-mismatch (json)
  "Decode ListWorkspaceTranscriptsWorkspaceRefMismatch from JSON (`:registry-dir')."
  (let ((message "ListWorkspaceTranscriptsWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string message 'registryDir json))))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-transferring-away (json)
  "Decode ListWorkspaceTranscriptsTransferringAway from JSON (`:address')."
  (let ((message "ListWorkspaceTranscriptsTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string message 'address json))))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-no-session (json)
  "Decode ListWorkspaceTranscriptsNoSession from JSON.  Empty: no live shim,
and the shim is what reads the transcripts."
  (zettel-workspace-wire-verbs--decode-empty "ListWorkspaceTranscriptsNoSession" json))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-unreadable (json)
  "Decode ListWorkspaceTranscriptsUnreadable from JSON.
Into a plist (`:searched-path\' `:detail\')."
  (let ((message "ListWorkspaceTranscriptsUnreadable"))
    (zettel-workspace-wire-verbs--check-keys message json '(searchedPath detail))
    (list :searched-path (zettel-workspace-wire-verbs--decode-string message 'searchedPath json)
          :detail (zettel-workspace-wire-verbs--decode-string message 'detail json))))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-error-unknown-workspace (json)
  "Decode ListWorkspaceTranscriptsError's `unknown_workspace' cause arm from JSON."
  (zettel-workspace-wire-decode-list-workspace-transcripts-unknown-workspace json))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-error-workspace-ref-mismatch (json)
  "Decode ListWorkspaceTranscriptsError's `workspace_ref_mismatch' arm from JSON."
  (zettel-workspace-wire-decode-list-workspace-transcripts-workspace-ref-mismatch json))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-error-transferring-away (json)
  "Decode ListWorkspaceTranscriptsError's `transferring_away' arm from JSON."
  (zettel-workspace-wire-decode-list-workspace-transcripts-transferring-away json))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-error-no-session (json)
  "Decode ListWorkspaceTranscriptsError's `no_session' arm from JSON."
  (zettel-workspace-wire-decode-list-workspace-transcripts-no-session json))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-error-unreadable (json)
  "Decode ListWorkspaceTranscriptsError's `unreadable' arm from JSON."
  (zettel-workspace-wire-decode-list-workspace-transcripts-unreadable json))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-error (json)
  "Decode ListWorkspaceTranscriptsError from JSON.
Into (:cause (:arm ARM :value V))."
  (let ((message "ListWorkspaceTranscriptsError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway noSession unreadable))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-list-workspace-transcripts-error-unknown-workspace)
                 (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-list-workspace-transcripts-error-workspace-ref-mismatch)
                 (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-list-workspace-transcripts-error-transferring-away)
                 (list 'noSession :no-session #'zettel-workspace-wire-decode-list-workspace-transcripts-error-no-session)
                 (list 'unreadable :unreadable #'zettel-workspace-wire-decode-list-workspace-transcripts-error-unreadable))))))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-response-success (json)
  "Decode ListWorkspaceTranscriptsResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-list-workspace-transcripts-success json))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-response-error (json)
  "Decode ListWorkspaceTranscriptsResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-list-workspace-transcripts-error json))

(defun zettel-workspace-wire-decode-list-workspace-transcripts-response (json)
  "Decode ListWorkspaceTranscriptsResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "ListWorkspaceTranscriptsResponse" json
   #'zettel-workspace-wire-decode-list-workspace-transcripts-response-success
   #'zettel-workspace-wire-decode-list-workspace-transcripts-response-error))


;;;; ---- BindWorkspaceSession -------------------------------------------

(defun zettel-workspace-wire-encode-bind-workspace-session-request-workspace (ref)
  "Encode BindWorkspaceSessionRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-bind-workspace-session-request (request)
  "Encode BindWorkspaceSessionRequest from plist REQUEST.
REQUEST is (:workspace REF :vendor-session-id ID :op-id OP).  The vendor
session id is an ECHO of a value ListWorkspaceTranscripts served: a client
may not invent one, so a blank id is refused here rather than sent.  The
OP ID IS OPTIONAL: present, the daemon also pushes the bind's stages on
WatchDaemon keyed on it; absent, the bind emits no stages at all."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-bind-workspace-session-request")
  (let ((out (list (cons 'workspace
                         (zettel-workspace-wire-encode-bind-workspace-session-request-workspace
                          (zettel-workspace-wire-verbs--require "BindWorkspaceSessionRequest" "workspace"
                                                          (plist-get request :workspace))))
                   (cons 'vendorSessionId
                         (zettel-workspace-wire-verbs--require-string
                          "BindWorkspaceSessionRequest" "vendor_session_id"
                          (plist-get request :vendor-session-id))))))
    (zettel-workspace-wire-verbs--append-op-id out request)))

(defun zettel-workspace-wire-decode-bind-workspace-session-success (json)
  "Decode BindWorkspaceSessionSuccess from JSON.  Empty: every visible effect
— the new feed, the topbar, the roster row — arrives on the streams."
  (zettel-workspace-wire-verbs--decode-empty "BindWorkspaceSessionSuccess" json))

(defun zettel-workspace-wire-decode-bind-workspace-session-unknown-workspace (json)
  "Decode BindWorkspaceSessionUnknownWorkspace from JSON.  Empty."
  (zettel-workspace-wire-verbs--decode-empty "BindWorkspaceSessionUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-bind-workspace-session-workspace-ref-mismatch (json)
  "Decode BindWorkspaceSessionWorkspaceRefMismatch from JSON (`:registry-dir')."
  (let ((message "BindWorkspaceSessionWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string message 'registryDir json))))

(defun zettel-workspace-wire-decode-bind-workspace-session-transferring-away (json)
  "Decode BindWorkspaceSessionTransferringAway from JSON (`:address')."
  (let ((message "BindWorkspaceSessionTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string message 'address json))))

(defun zettel-workspace-wire-decode-bind-workspace-session-unknown-transcript (json)
  "Decode BindWorkspaceSessionUnknownTranscript from JSON (`:vendor-session-id')."
  (let ((message "BindWorkspaceSessionUnknownTranscript"))
    (zettel-workspace-wire-verbs--check-keys message json '(vendorSessionId))
    (list :vendor-session-id (zettel-workspace-wire-verbs--decode-string message 'vendorSessionId json))))

(defun zettel-workspace-wire-decode-bind-workspace-session-already-bound (json)
  "Decode BindWorkspaceSessionAlreadyBound from JSON.  Empty: the workspace
already runs that conversation and nothing was changed."
  (zettel-workspace-wire-verbs--decode-empty "BindWorkspaceSessionAlreadyBound" json))

(defun zettel-workspace-wire-decode-bind-workspace-session-transcript-active (json)
  "Decode BindWorkspaceSessionTranscriptActive from JSON (`:at-ms')."
  (let ((message "BindWorkspaceSessionTranscriptActive"))
    (zettel-workspace-wire-verbs--check-keys message json '(atMs))
    (list :at-ms (zettel-workspace-wire--decode-int64 message 'atMs json))))

(defun zettel-workspace-wire-decode-bind-workspace-session-transcript-held (json)
  "Decode BindWorkspaceSessionTranscriptHeld from JSON (`:workspace')."
  (let ((message "BindWorkspaceSessionTranscriptHeld"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace))
    (list :workspace (zettel-workspace-wire-decode-workspace-ref
                      (cdr (assq 'workspace json))))))

(defun zettel-workspace-wire-decode-bind-workspace-session-turn-in-flight (json)
  "Decode BindWorkspaceSessionTurnInFlight from JSON.  Empty: a bind is not an
interrupt."
  (zettel-workspace-wire-verbs--decode-empty "BindWorkspaceSessionTurnInFlight" json))

(defun zettel-workspace-wire-decode-bind-workspace-session-stop-failed (json)
  "Decode BindWorkspaceSessionStopFailed from JSON (`:detail')."
  (zettel-workspace-wire-verbs--decode-detail "BindWorkspaceSessionStopFailed" json))

(defun zettel-workspace-wire-decode-bind-workspace-session-start-failed (json)
  "Decode BindWorkspaceSessionStartFailed from JSON (`:detail').
THE BINDING STANDS: the record names the conversation the user chose, and
the ordinary open path is what brings it up next."
  (zettel-workspace-wire-verbs--decode-detail "BindWorkspaceSessionStartFailed" json))

(defun zettel-workspace-wire-decode-bind-workspace-session-error-unknown-workspace (json)
  "Decode BindWorkspaceSessionError's `unknown_workspace' cause arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-unknown-workspace json))

(defun zettel-workspace-wire-decode-bind-workspace-session-error-workspace-ref-mismatch (json)
  "Decode BindWorkspaceSessionError's `workspace_ref_mismatch' arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-workspace-ref-mismatch json))

(defun zettel-workspace-wire-decode-bind-workspace-session-error-transferring-away (json)
  "Decode BindWorkspaceSessionError's `transferring_away' arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-transferring-away json))

(defun zettel-workspace-wire-decode-bind-workspace-session-error-unknown-transcript (json)
  "Decode BindWorkspaceSessionError's `unknown_transcript' arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-unknown-transcript json))

(defun zettel-workspace-wire-decode-bind-workspace-session-error-already-bound (json)
  "Decode BindWorkspaceSessionError's `already_bound' arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-already-bound json))

(defun zettel-workspace-wire-decode-bind-workspace-session-error-transcript-active (json)
  "Decode BindWorkspaceSessionError's `transcript_active' arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-transcript-active json))

(defun zettel-workspace-wire-decode-bind-workspace-session-error-transcript-held (json)
  "Decode BindWorkspaceSessionError's `transcript_held' arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-transcript-held json))

(defun zettel-workspace-wire-decode-bind-workspace-session-error-turn-in-flight (json)
  "Decode BindWorkspaceSessionError's `turn_in_flight' arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-turn-in-flight json))

(defun zettel-workspace-wire-decode-bind-workspace-session-error-stop-failed (json)
  "Decode BindWorkspaceSessionError's `stop_failed' arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-stop-failed json))

(defun zettel-workspace-wire-decode-bind-workspace-session-error-start-failed (json)
  "Decode BindWorkspaceSessionError's `start_failed' arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-start-failed json))

(defun zettel-workspace-wire-decode-bind-workspace-session-error (json)
  "Decode BindWorkspaceSessionError from JSON into (:cause (:arm ARM :value V))."
  (let ((message "BindWorkspaceSessionError"))
    (zettel-workspace-wire-verbs--check-keys
     message json
     '(unknownWorkspace workspaceRefMismatch transferringAway unknownTranscript
       alreadyBound transcriptActive transcriptHeld turnInFlight stopFailed startFailed))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-bind-workspace-session-error-unknown-workspace)
                 (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-bind-workspace-session-error-workspace-ref-mismatch)
                 (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-bind-workspace-session-error-transferring-away)
                 (list 'unknownTranscript :unknown-transcript #'zettel-workspace-wire-decode-bind-workspace-session-error-unknown-transcript)
                 (list 'alreadyBound :already-bound #'zettel-workspace-wire-decode-bind-workspace-session-error-already-bound)
                 (list 'transcriptActive :transcript-active #'zettel-workspace-wire-decode-bind-workspace-session-error-transcript-active)
                 (list 'transcriptHeld :transcript-held #'zettel-workspace-wire-decode-bind-workspace-session-error-transcript-held)
                 (list 'turnInFlight :turn-in-flight #'zettel-workspace-wire-decode-bind-workspace-session-error-turn-in-flight)
                 (list 'stopFailed :stop-failed #'zettel-workspace-wire-decode-bind-workspace-session-error-stop-failed)
                 (list 'startFailed :start-failed #'zettel-workspace-wire-decode-bind-workspace-session-error-start-failed))))))

(defun zettel-workspace-wire-decode-bind-workspace-session-response-success (json)
  "Decode BindWorkspaceSessionResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-success json))

(defun zettel-workspace-wire-decode-bind-workspace-session-response-error (json)
  "Decode BindWorkspaceSessionResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-bind-workspace-session-error json))

(defun zettel-workspace-wire-decode-bind-workspace-session-response (json)
  "Decode BindWorkspaceSessionResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "BindWorkspaceSessionResponse" json
   #'zettel-workspace-wire-decode-bind-workspace-session-response-success
   #'zettel-workspace-wire-decode-bind-workspace-session-response-error))


;;;; ---- KillWorkspace --------------------------------------------------

(defun zettel-workspace-wire-encode-kill-workspace-request-workspace (ref)
  "Encode KillWorkspaceRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-kill-workspace-request (request)
  "Encode KillWorkspaceRequest from plist REQUEST (:workspace REF :op-id ID).
THE OP ID OPTS INTO THE IMMEDIATE ACK: present, the daemon answers
`accepted' once it has refused nothing and pushes the session\='s end on
WatchDaemon keyed on it; absent, the rpc answers once the session is down.
A kill ends the SESSION only: the workspace stays open."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-kill-workspace-request")
  (zettel-workspace-wire-verbs--append-op-id
   (list (cons 'workspace
               (zettel-workspace-wire-encode-kill-workspace-request-workspace
                (zettel-workspace-wire-verbs--require "KillWorkspaceRequest" "workspace"
                                                 (plist-get request :workspace)))))
   request))

(defun zettel-workspace-wire-decode-kill-workspace-success (json)
  "Decode KillWorkspaceSuccess from JSON.  Empty: the effects ride the streams."
  (zettel-workspace-wire-verbs--decode-empty "KillWorkspaceSuccess" json))

(defun zettel-workspace-wire-decode-kill-workspace-unknown-workspace (json)
  "Decode KillWorkspaceUnknownWorkspace from JSON.  Empty: The workspace id is
not in the daemon's registry."
  (zettel-workspace-wire-verbs--decode-empty "KillWorkspaceUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-kill-workspace-workspace-ref-mismatch (json)
  "Decode KillWorkspaceWorkspaceRefMismatch from JSON into a plist (`:registry-
dir').
The echoed dir disagrees with the registry's dir for this id."
  (let ((message "KillWorkspaceWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string
                       message 'registryDir json))))

(defun zettel-workspace-wire-decode-kill-workspace-transferring-away (json)
  "Decode KillWorkspaceTransferringAway from JSON into a plist (`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((message "KillWorkspaceTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string
                       message 'address json))))

(defun zettel-workspace-wire-decode-kill-workspace-not-yet-adopted (json)
  "Decode KillWorkspaceNotYetAdopted from JSON into (:address A).
A joining daemon has not adopted this workspace yet; A is the daemon
serving it meanwhile, nil when none does."
  (zettel-workspace-wire-decode-not-yet-adopted "KillWorkspaceNotYetAdopted" json))

(defun zettel-workspace-wire-decode-kill-workspace-error-unknown-workspace (json)
  "Decode KillWorkspaceError's `unknown_workspace' cause arm from JSON."
  (zettel-workspace-wire-decode-kill-workspace-unknown-workspace json))

(defun zettel-workspace-wire-decode-kill-workspace-error-workspace-ref-mismatch (json)
  "Decode KillWorkspaceError's `workspace_ref_mismatch' cause arm from JSON."
  (zettel-workspace-wire-decode-kill-workspace-workspace-ref-mismatch json))

(defun zettel-workspace-wire-decode-kill-workspace-error-transferring-away (json)
  "Decode KillWorkspaceError's `transferring_away' cause arm from JSON."
  (zettel-workspace-wire-decode-kill-workspace-transferring-away json))

(defun zettel-workspace-wire-decode-kill-workspace-error-not-yet-adopted (json)
  "Decode KillWorkspaceError's `not_yet_adopted' cause arm from JSON."
  (zettel-workspace-wire-decode-kill-workspace-not-yet-adopted json))

(defun zettel-workspace-wire-decode-kill-workspace-error (json)
  "Decode KillWorkspaceError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "KillWorkspaceError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-kill-workspace-error-unknown-workspace)
         (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-kill-workspace-error-workspace-ref-mismatch)
         (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-kill-workspace-error-transferring-away)
         (list 'notYetAdopted :not-yet-adopted #'zettel-workspace-wire-decode-kill-workspace-error-not-yet-adopted))))))

(defun zettel-workspace-wire-decode-kill-workspace-response-success (json)
  "Decode KillWorkspaceResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-kill-workspace-success json))

(defun zettel-workspace-wire-decode-kill-workspace-response-error (json)
  "Decode KillWorkspaceResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-kill-workspace-error json))

(defun zettel-workspace-wire-decode-kill-workspace-accepted (json)
  "Decode KillWorkspaceAccepted from JSON into (:op-id ID).
The immediate ack: the kill is under way and detached; the session\='s end
arrives on the WatchDaemon progress channel.  The workspace stays open."
  (list :op-id
        (zettel-workspace-wire-verbs--decode-string "KillWorkspaceAccepted" 'opId json)))

(defun zettel-workspace-wire-decode-kill-workspace-response-accepted (json)
  "Decode KillWorkspaceResponse's `accepted' arm from JSON."
  (zettel-workspace-wire-decode-kill-workspace-accepted json))

(defun zettel-workspace-wire-decode-kill-workspace-response (json)
  "Decode KillWorkspaceResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-accepting-result
   "KillWorkspaceResponse" json
   #'zettel-workspace-wire-decode-kill-workspace-response-success
   #'zettel-workspace-wire-decode-kill-workspace-response-error
   #'zettel-workspace-wire-decode-kill-workspace-response-accepted))


;;;; ---- FinishWorkspace ------------------------------------------------

(defun zettel-workspace-wire-encode-finish-workspace-request-workspace (ref)
  "Encode FinishWorkspaceRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-finish-workspace-land (land)
  "Encode FinishWorkspaceLand from plist LAND (:placement PLACEMENT).
The editor\='s landing carries a placement and nothing else: the user\='s
own deploy needs no version increment, and it never profiles its gate."
  (list (cons 'placement
              (zettel-workspace-wire-encode-merge-queue-placement
               (zettel-workspace-wire-verbs--require "FinishWorkspaceLand" "placement"
                                                (plist-get land :placement))))))

(defun zettel-workspace-wire-encode-finish-workspace-stand (message value)
  "Encode MESSAGE, a delivered or abandoned finish, from plist VALUE.
VALUE is (:stand S :deparent-children D :force F).  Only a TRUE field is
written: false is each field\='s default, and the arm\='s presence is what
says how the work ended.  D finishes the workspace alone, its open children
de-parented in the same write.  F closes the workspace over its unfinished
work, once the user confirmed it."
  (ignore message)
  (append (when (plist-get value :stand)
            (list (cons 'stand t)))
          (when (plist-get value :deparent-children)
            (list (cons 'deparentChildren t)))
          (when (plist-get value :force)
            (list (cons 'force t)))))

(defun zettel-workspace-wire-encode-finish-workspace-delivered (value)
  "Encode FinishWorkspaceDelivered from plist VALUE.
The plist holds :stand S, :deparent-children D and :force F."
  (zettel-workspace-wire-encode-finish-workspace-stand "FinishWorkspaceDelivered" value))

(defun zettel-workspace-wire-encode-finish-workspace-abandoned (value)
  "Encode FinishWorkspaceAbandoned from plist VALUE.
The plist holds :stand S, :deparent-children D and :force F."
  (zettel-workspace-wire-encode-finish-workspace-stand "FinishWorkspaceAbandoned" value))

(defun zettel-workspace-wire-encode-finish-workspace-request (request)
  "Encode FinishWorkspaceRequest from plist REQUEST.
REQUEST is (:workspace REF :requester REQUESTER :outcome OUTCOME).
`workspace\' is the workspace that ends.  OUTCOME is how its work ended:
\(:arm :land :value (:placement P)) lands it through its repository\='s
`.zettel/lifecycle.yaml\', (:arm :delivered :value (:stand S)) and
\(:arm :abandoned :value (:stand S)) finish it with nothing to land.  All
three are required -- nothing is implied."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-finish-workspace-request")
  (let ((message "FinishWorkspaceRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-finish-workspace-request-workspace
                 (zettel-workspace-wire-verbs--require message "workspace" (plist-get request :workspace))))
          (cons 'requester
                (zettel-workspace-wire-encode-workspace-requester
                 (zettel-workspace-wire-verbs--require message "requester" (plist-get request :requester))))
          (zettel-workspace-wire-verbs--encode-oneof
           message "outcome" (plist-get request :outcome)
           (list (list :land 'land #'zettel-workspace-wire-encode-finish-workspace-land)
                 (list :delivered 'delivered #'zettel-workspace-wire-encode-finish-workspace-delivered)
                 (list :abandoned 'abandoned #'zettel-workspace-wire-encode-finish-workspace-abandoned))))))

(defun zettel-workspace-wire-decode-finish-workspace-success (json)
  "Decode FinishWorkspaceSuccess from JSON into (:outcome (:arm ARM :value nil)).
ARM is `:queued' (a landing joined its queue), `:landing-directly' (a
deploy remediation workspace, whose landing goes without the queue) or
`:finished' (a delivered or abandoned finish, carried out now).
`finishes_when_turn_ends\' and `stands\' are not decoded: the first answers
only a workspace finishing itself mid-turn, the second only a finish that
asked to stand, and every finish the editor sends is the user\='s and never
asks to stand, so either answering the editor is a breach."
  (let ((message "FinishWorkspaceSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(queued landingDirectly finished))
    (list :outcome
          (zettel-workspace-wire-verbs--decode-oneof
           message "outcome" json
           (list (list 'queued :queued
                       (zettel-workspace-wire-verbs--empty-arm "FinishWorkspaceSuccessQueued"))
                 (list 'landingDirectly :landing-directly
                       (zettel-workspace-wire-verbs--empty-arm "FinishWorkspaceSuccessLandingDirectly"))
                 (list 'finished :finished
                       (zettel-workspace-wire-verbs--empty-arm "FinishWorkspaceSuccessFinished")))))))

(defun zettel-workspace-wire-decode-workspace-finish-blocked (json)
  "Decode WorkspaceFinishBlocked from JSON into a plist.
The plist is (`:turn-in-flight' `:live-work'
`:merge-queued' `:summary') -- the daemon's own finish-blocked evidence,
with `summary' its composed sentence over the other three.  A caller with
no footer in front of it can say WHY the finish was refused; the footer
itself stays the place the reasons are read."
  (let ((message "WorkspaceFinishBlocked"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(turnInFlight liveWork heldPrompts mergeQueued summary))
    (list :turn-in-flight (zettel-workspace-wire--decode-bool message 'turnInFlight json)
          :live-work (zettel-workspace-wire--decode-uint32 message 'liveWork json)
          :merge-queued (zettel-workspace-wire--decode-bool message 'mergeQueued json)
          :summary (zettel-workspace-wire-verbs--decode-string message 'summary json))))

(defun zettel-workspace-wire-decode-finish-workspace-error-blocked (json)
  "Decode FinishWorkspaceError's `blocked' cause arm from JSON."
  (zettel-workspace-wire-decode-workspace-finish-blocked json))

(defun zettel-workspace-wire-decode-finish-workspace-dir-detail (message json)
  "Decode MESSAGE, a (dir, detail) refusal, from JSON into (:dir D :detail T)."
  (zettel-workspace-wire-verbs--check-keys message json '(dir detail))
  (list :dir (zettel-workspace-wire-verbs--decode-string message 'dir json)
        :detail (zettel-workspace-wire-verbs--decode-string message 'detail json)))

(defun zettel-workspace-wire-decode-finish-workspace-uncommitted-changes (json)
  "Decode FinishWorkspaceUncommittedChanges from JSON into (:dir D :detail T).
A delivered finish found uncommitted changes in the worktree it would
remove; nothing was recorded."
  (zettel-workspace-wire-decode-finish-workspace-dir-detail "FinishWorkspaceUncommittedChanges" json))

(defun zettel-workspace-wire-decode-finish-workspace-unknown-workspace (json)
  "Decode FinishWorkspaceUnknownWorkspace from JSON.  Empty: The workspace id
is not in the daemon's registry."
  (zettel-workspace-wire-verbs--decode-empty "FinishWorkspaceUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-finish-workspace-workspace-ref-mismatch (json)
  "Decode FinishWorkspaceWorkspaceRefMismatch from JSON into a plist
(`:registry-dir').
The echoed dir disagrees with the registry's dir for this id."
  (let ((message "FinishWorkspaceWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string
                       message 'registryDir json))))

(defun zettel-workspace-wire-decode-finish-workspace-transferring-away (json)
  "Decode FinishWorkspaceTransferringAway from JSON into a plist (`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((message "FinishWorkspaceTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string
                       message 'address json))))

(defun zettel-workspace-wire-decode-finish-workspace-not-yet-adopted (json)
  "Decode FinishWorkspaceNotYetAdopted from JSON into (:address A).
A joining daemon has not adopted this workspace yet; A is the daemon
serving it meanwhile, nil when none does."
  (zettel-workspace-wire-decode-not-yet-adopted "FinishWorkspaceNotYetAdopted" json))

(defun zettel-workspace-wire-decode-finish-workspace-no-layout-facts (json)
  "Decode FinishWorkspaceNoLayoutFacts from JSON.  Empty: The daemon holds no
layout facts for this workspace to deploy with."
  (zettel-workspace-wire-verbs--decode-empty "FinishWorkspaceNoLayoutFacts" json))

(defun zettel-workspace-wire-decode-finish-workspace-session-deleted (json)
  "Decode FinishWorkspaceSessionDeleted from JSON.  Empty: The workspace's
session has been deleted."
  (zettel-workspace-wire-verbs--decode-empty "FinishWorkspaceSessionDeleted" json))

(defun zettel-workspace-wire-decode-finish-workspace-already-queued (json)
  "Decode FinishWorkspaceAlreadyQueued from JSON.  Empty: This workspace's
deploy is already in the queue."
  (zettel-workspace-wire-verbs--decode-empty "FinishWorkspaceAlreadyQueued" json))

(defun zettel-workspace-wire-decode-finish-workspace-already-deploying (json)
  "Decode FinishWorkspaceAlreadyDeploying from JSON.  Empty: This workspace's
deploy is already in flight."
  (zettel-workspace-wire-verbs--decode-empty "FinishWorkspaceAlreadyDeploying" json))

(defun zettel-workspace-wire-decode-finish-workspace-version-increment-required (json)
  "Decode MergeWorkspaceVersionIncrementRequired from JSON.  Empty: a deploy
onto a versioned repository\='s main branch carries no version increment."
  (zettel-workspace-wire-verbs--decode-empty "MergeWorkspaceVersionIncrementRequired" json))

(defun zettel-workspace-wire-decode-finish-workspace-version-increment-unexpected-unversioned-repository (json)
  "Decode MergeWorkspaceVersionIncrementUnexpectedUnversionedRepository from
JSON.  Empty: the target repository\='s deploy config versions nothing."
  (zettel-workspace-wire-verbs--decode-empty "MergeWorkspaceVersionIncrementUnexpectedUnversionedRepository" json))

(defun zettel-workspace-wire-decode-finish-workspace-version-increment-unexpected-not-default-branch (json)
  "Decode MergeWorkspaceVersionIncrementUnexpectedNotDefaultBranch from JSON.
Empty: the deploy\='s target is a parent workspace\='s checkout."
  (zettel-workspace-wire-verbs--decode-empty "MergeWorkspaceVersionIncrementUnexpectedNotDefaultBranch" json))

(defun zettel-workspace-wire-decode-finish-workspace-version-increment-unexpected (json)
  "Decode MergeWorkspaceVersionIncrementUnexpected from JSON into (:reason R).
R is (:arm ARM :value V): why a supplied version increment does not belong
on the deploy."
  (let ((message "MergeWorkspaceVersionIncrementUnexpected"))
    (zettel-workspace-wire-verbs--check-keys message json '(unversionedRepository notDefaultBranch))
    (list :reason
          (zettel-workspace-wire-verbs--decode-oneof
           message "reason" json
           (list (list 'unversionedRepository :unversioned-repository #'zettel-workspace-wire-decode-finish-workspace-version-increment-unexpected-unversioned-repository)
                 (list 'notDefaultBranch :not-default-branch #'zettel-workspace-wire-decode-finish-workspace-version-increment-unexpected-not-default-branch))))))

(defun zettel-workspace-wire-decode-finish-workspace-error-requester-may-not-land (json)
  "Decode FinishWorkspaceError's `requester_may_not_land' arm.  Empty: the
requester is neither the workspace, its owner, nor the user."
  (zettel-workspace-wire-verbs--decode-empty "FinishWorkspaceRequesterMayNotLand" json))

(defun zettel-workspace-wire-decode-finish-workspace-error-no-branch-checked-out (json)
  "Decode FinishWorkspaceError's `no_branch_checked_out' arm into (:dir DIR).
The workspace\='s worktree has no branch checked out, so it has no branch
of its own to deploy."
  (let ((message "FinishWorkspaceNoBranchCheckedOut"))
    (zettel-workspace-wire-verbs--check-keys message json '(dir))
    (list :dir (zettel-workspace-wire-verbs--decode-string message 'dir json))))

(defun zettel-workspace-wire-decode-deploy-config-missing (json)
  "Decode LifecycleConfigMissing from JSON into (:path PATH).
The repository has no `.zettel/lifecycle.yaml\' at PATH."
  (let ((message "LifecycleConfigMissing"))
    (zettel-workspace-wire-verbs--check-keys message json '(path))
    (list :path (zettel-workspace-wire-verbs--decode-string message 'path json))))

(defun zettel-workspace-wire-decode-deploy-config-invalid (json)
  "Decode LifecycleConfigInvalid from JSON into (:path PATH :detail DETAIL).
The repository\='s lifecycle config at PATH could not be used, for DETAIL."
  (let ((message "LifecycleConfigInvalid"))
    (zettel-workspace-wire-verbs--check-keys message json '(path detail))
    (list :path (zettel-workspace-wire-verbs--decode-string message 'path json)
          :detail (zettel-workspace-wire-verbs--decode-string message 'detail json))))

(defun zettel-workspace-wire-decode-merge-queue-placement-behind-not-in-line (json)
  "Decode MergeQueuePlacementBehindNotInLine from JSON into (:behind NAME).
The merge a placement asked to stand behind is in no queue."
  (let ((message "MergeQueuePlacementBehindNotInLine"))
    (zettel-workspace-wire-verbs--check-keys message json '(behind))
    (list :behind (zettel-workspace-wire-verbs--decode-string message 'behind json))))

(defconst zettel-workspace-wire-verbs--off-queue-cause-arms
  '((evicted . :evicted) (dequeued . :dequeued) (failed . :failed)
    (restartFailed . :restart-failed) (daemonShutdown . :daemon-shutdown)
    (finishFailed . :finish-failed)
    (aheadDidNotLand . :ahead-did-not-land)
    (backloggedAtColdGate . :backlogged-at-cold-gate)
    (gaveUp . :gave-up))
  "Every arm of MergeQueueStatusOffQueueCause, as (WIRE-SYMBOL . KEYWORD).
Each arm is an empty message: the arm is the cause.")

(defun zettel-workspace-wire-decode-finish-workspace-merge-off-queue (json)
  "Decode FinishWorkspaceMergeOffQueue from JSON into (:cause CAUSE).
The workspace's merge left its queue without landing and its request
stands, so it is requeued or discarded rather than asked for again.
CAUSE is the arm of MergeQueueStatusOffQueueCause as a keyword (such as
`:failed'), or nil when the daemon set none."
  (let ((message "FinishWorkspaceMergeOffQueue"))
    (zettel-workspace-wire-verbs--check-keys message json '(cause))
    (list :cause
          (let ((cause (alist-get 'cause json)))
            (when cause
              (plist-get
               (zettel-workspace-wire-verbs--decode-oneof
                "MergeQueueStatusOffQueueCause" "cause" cause
                (mapcar (lambda (arm)
                          (list (car arm) (cdr arm)
                                (zettel-workspace-wire-verbs--empty-arm "MergeQueueStatusOffQueueCause")))
                        zettel-workspace-wire-verbs--off-queue-cause-arms))
               :arm))))))

(defun zettel-workspace-wire-decode-finish-workspace-placement-conflicts-with-stored (json)
  "Decode FinishWorkspacePlacementConflictsWithStored from JSON.
Answers (:stored STORED :requested REQUESTED), each the MergeQueuePlacement
as the wire carried it: the placement stored when the one-shot was made,
and the other one the finish named.  Nothing was recorded."
  (let ((message "FinishWorkspacePlacementConflictsWithStored"))
    (zettel-workspace-wire-verbs--check-keys message json '(stored requested))
    (list :stored (alist-get 'stored json)
          :requested (alist-get 'requested json))))

(defun zettel-workspace-wire-decode-finish-workspace-error (json)
  "Decode FinishWorkspaceError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "FinishWorkspaceError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted noLayoutFacts sessionDeleted alreadyQueued alreadyDeploying versionIncrementRequired versionIncrementUnexpected requesterMayNotLand noBranchCheckedOut hasOpenChildren noDeployConfig deployConfigInvalid placementBehindNotInLine mergeOffQueue placementConflictsWithStored blocked repositoryLead uncommittedChanges parentNotOpen))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-finish-workspace-unknown-workspace)
                 (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-finish-workspace-workspace-ref-mismatch)
                 (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-finish-workspace-transferring-away)
                 (list 'notYetAdopted :not-yet-adopted #'zettel-workspace-wire-decode-finish-workspace-not-yet-adopted)
                 (list 'noLayoutFacts :no-layout-facts #'zettel-workspace-wire-decode-finish-workspace-no-layout-facts)
                 (list 'sessionDeleted :session-deleted #'zettel-workspace-wire-decode-finish-workspace-session-deleted)
                 (list 'alreadyQueued :already-queued #'zettel-workspace-wire-decode-finish-workspace-already-queued)
                 (list 'alreadyDeploying :already-deploying #'zettel-workspace-wire-decode-finish-workspace-already-deploying)
                 (list 'versionIncrementRequired :version-increment-required #'zettel-workspace-wire-decode-finish-workspace-version-increment-required)
                 (list 'versionIncrementUnexpected :version-increment-unexpected #'zettel-workspace-wire-decode-finish-workspace-version-increment-unexpected)
                 (list 'requesterMayNotLand :requester-may-not-land #'zettel-workspace-wire-decode-finish-workspace-error-requester-may-not-land)
                 (list 'noBranchCheckedOut :no-branch-checked-out #'zettel-workspace-wire-decode-finish-workspace-error-no-branch-checked-out)
                 zettel-workspace-wire-verbs--has-open-children-arm
                 (list 'noDeployConfig :no-deploy-config #'zettel-workspace-wire-decode-deploy-config-missing)
                 (list 'deployConfigInvalid :deploy-config-invalid #'zettel-workspace-wire-decode-deploy-config-invalid)
                 (list 'placementBehindNotInLine :placement-behind-not-in-line
                       #'zettel-workspace-wire-decode-merge-queue-placement-behind-not-in-line)
                 (list 'mergeOffQueue :merge-off-queue
                       #'zettel-workspace-wire-decode-finish-workspace-merge-off-queue)
                 (list 'placementConflictsWithStored :placement-conflicts-with-stored
                       #'zettel-workspace-wire-decode-finish-workspace-placement-conflicts-with-stored)
                 (list 'blocked :blocked #'zettel-workspace-wire-decode-finish-workspace-error-blocked)
                 zettel-workspace-wire-verbs--repository-lead-arm
                 (list 'uncommittedChanges :uncommitted-changes
                       #'zettel-workspace-wire-decode-finish-workspace-uncommitted-changes)
                 zettel-workspace-wire-verbs--parent-not-open-arm)))))

(defun zettel-workspace-wire-decode-finish-workspace-response-success (json)
  "Decode FinishWorkspaceResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-finish-workspace-success json))

(defun zettel-workspace-wire-decode-finish-workspace-response-error (json)
  "Decode FinishWorkspaceResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-finish-workspace-error json))

(defun zettel-workspace-wire-decode-finish-workspace-response (json)
  "Decode FinishWorkspaceResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "FinishWorkspaceResponse" json
   #'zettel-workspace-wire-decode-finish-workspace-response-success
   #'zettel-workspace-wire-decode-finish-workspace-response-error))


;;;; ---- RestartWorkspace -----------------------------------------------

(defun zettel-workspace-wire-encode-restart-workspace-request-workspace (ref)
  "Encode RestartWorkspaceRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-restart-workspace-request (request)
  "Encode RestartWorkspaceRequest from plist REQUEST (:workspace REF).
Every restart is immediate: the request carries no mode."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-restart-workspace-request")
  (list (cons 'workspace
              (zettel-workspace-wire-encode-restart-workspace-request-workspace
               (zettel-workspace-wire-verbs--require "RestartWorkspaceRequest" "workspace"
                                                (plist-get request :workspace))))))

(defun zettel-workspace-wire-decode-restart-workspace-success (json)
  "Decode RestartWorkspaceSuccess from JSON.  Empty: the restart happened."
  (zettel-workspace-wire-verbs--decode-empty "RestartWorkspaceSuccess" json))

(defun zettel-workspace-wire-decode-restart-workspace-unknown-workspace (json)
  "Decode RestartWorkspaceUnknownWorkspace from JSON.  Empty: The workspace id
is not in the daemon's registry."
  (zettel-workspace-wire-verbs--decode-empty "RestartWorkspaceUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-restart-workspace-workspace-ref-mismatch (json)
  "Decode RestartWorkspaceWorkspaceRefMismatch from JSON into a plist
(`:registry-dir').
The echoed dir disagrees with the registry's dir for this id."
  (let ((message "RestartWorkspaceWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string
                       message 'registryDir json))))

(defun zettel-workspace-wire-decode-restart-workspace-transferring-away (json)
  "Decode RestartWorkspaceTransferringAway from JSON into a plist (`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((message "RestartWorkspaceTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string
                       message 'address json))))

(defun zettel-workspace-wire-decode-restart-workspace-not-yet-adopted (json)
  "Decode RestartWorkspaceNotYetAdopted from JSON into (:address A).
A joining daemon has not adopted this workspace yet; A is the daemon
serving it meanwhile, nil when none does."
  (zettel-workspace-wire-decode-not-yet-adopted "RestartWorkspaceNotYetAdopted" json))

(defun zettel-workspace-wire-decode-restart-workspace-relaunch-failed (json)
  "Decode RestartWorkspaceRelaunchFailed from JSON into a plist (`:detail').
The relaunch was attempted and failed: the workspace was not restarted."
  (zettel-workspace-wire-verbs--decode-detail "RestartWorkspaceRelaunchFailed" json))

(defun zettel-workspace-wire-decode-restart-workspace-error-relaunch-failed (json)
  "Decode RestartWorkspaceError's `relaunch_failed' cause arm from JSON."
  (zettel-workspace-wire-decode-restart-workspace-relaunch-failed json))

(defun zettel-workspace-wire-decode-restart-workspace-error-unknown-workspace (json)
  "Decode RestartWorkspaceError's `unknown_workspace' cause arm from JSON."
  (zettel-workspace-wire-decode-restart-workspace-unknown-workspace json))

(defun zettel-workspace-wire-decode-restart-workspace-error-workspace-ref-mismatch (json)
  "Decode RestartWorkspaceError's `workspace_ref_mismatch' cause arm from JSON."
  (zettel-workspace-wire-decode-restart-workspace-workspace-ref-mismatch json))

(defun zettel-workspace-wire-decode-restart-workspace-error-transferring-away (json)
  "Decode RestartWorkspaceError's `transferring_away' cause arm from JSON."
  (zettel-workspace-wire-decode-restart-workspace-transferring-away json))

(defun zettel-workspace-wire-decode-restart-workspace-error-not-yet-adopted (json)
  "Decode RestartWorkspaceError's `not_yet_adopted' cause arm from JSON."
  (zettel-workspace-wire-decode-restart-workspace-not-yet-adopted json))

(defun zettel-workspace-wire-decode-restart-workspace-error (json)
  "Decode RestartWorkspaceError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "RestartWorkspaceError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted noSession relaunchFailed))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-restart-workspace-error-unknown-workspace)
         (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-restart-workspace-error-workspace-ref-mismatch)
         (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-restart-workspace-error-transferring-away)
         (list 'notYetAdopted :not-yet-adopted #'zettel-workspace-wire-decode-restart-workspace-error-not-yet-adopted)
         (list 'relaunchFailed :relaunch-failed #'zettel-workspace-wire-decode-restart-workspace-error-relaunch-failed))))))

(defun zettel-workspace-wire-decode-restart-workspace-response-success (json)
  "Decode RestartWorkspaceResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-restart-workspace-success json))

(defun zettel-workspace-wire-decode-restart-workspace-response-error (json)
  "Decode RestartWorkspaceResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-restart-workspace-error json))

(defun zettel-workspace-wire-decode-restart-workspace-response (json)
  "Decode RestartWorkspaceResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "RestartWorkspaceResponse" json
   #'zettel-workspace-wire-decode-restart-workspace-response-success
   #'zettel-workspace-wire-decode-restart-workspace-response-error))


;;;; ---- SetWorkspacePriority -------------------------------------------

(defun zettel-workspace-wire-encode-set-workspace-priority-request-workspace (ref)
  "Encode SetWorkspacePriorityRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-set-workspace-priority-request-priority (priority)
  "Encode SetWorkspacePriorityRequest's `priority' use site from PRIORITY."
  (zettel-workspace-wire-encode-workspace-priority priority))

(defun zettel-workspace-wire-encode-set-workspace-priority-request (request)
  "Encode SetWorkspacePriorityRequest from plist REQUEST.
REQUEST is (:workspace REF :priority PRIORITY-OR-NIL).  An ABSENT priority
IS the clear — presence, never a sentinel level — so a nil priority omits
the field entirely."
  (let ((out (list (cons 'workspace
                         (zettel-workspace-wire-encode-set-workspace-priority-request-workspace
                          (zettel-workspace-wire-verbs--require
                           "SetWorkspacePriorityRequest" "workspace"
                           (plist-get request :workspace)))))))
    (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-set-workspace-priority-request cleared={cleared}"
                      :cleared (prin1-to-string (null (plist-get request :priority))))
    (if (plist-get request :priority)
        (append out (list (cons 'priority
                                (zettel-workspace-wire-encode-set-workspace-priority-request-priority
                                 (plist-get request :priority)))))
      out)))

(defun zettel-workspace-wire-decode-set-workspace-priority-success (json)
  "Decode SetWorkspacePrioritySuccess from JSON.
Empty: the roster push carries the new state."
  (zettel-workspace-wire-verbs--decode-empty "SetWorkspacePrioritySuccess" json))

(defun zettel-workspace-wire-decode-set-workspace-priority-unknown-workspace (json)
  "Decode SetWorkspacePriorityUnknownWorkspace from JSON.  Empty: The workspace
id is not in the daemon's registry."
  (zettel-workspace-wire-verbs--decode-empty "SetWorkspacePriorityUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-set-workspace-priority-workspace-ref-mismatch (json)
  "Decode SetWorkspacePriorityWorkspaceRefMismatch from JSON into a plist
(`:registry-dir').
The echoed dir disagrees with the registry's dir for this id."
  (let ((message "SetWorkspacePriorityWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string
                       message 'registryDir json))))

(defun zettel-workspace-wire-decode-set-workspace-priority-transferring-away (json)
  "Decode SetWorkspacePriorityTransferringAway from JSON into a plist
(`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((message "SetWorkspacePriorityTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string
                       message 'address json))))

(defun zettel-workspace-wire-decode-set-workspace-priority-not-yet-adopted (json)
  "Decode SetWorkspacePriorityNotYetAdopted from JSON into (:address A).
A joining daemon has not adopted this workspace yet; A is the daemon
serving it meanwhile, nil when none does."
  (zettel-workspace-wire-decode-not-yet-adopted "SetWorkspacePriorityNotYetAdopted" json))

(defun zettel-workspace-wire-decode-set-workspace-priority-error-unknown-workspace (json)
  "Decode SetWorkspacePriorityError's `unknown_workspace' cause arm from JSON."
  (zettel-workspace-wire-decode-set-workspace-priority-unknown-workspace json))

(defun zettel-workspace-wire-decode-set-workspace-priority-error-workspace-ref-mismatch (json)
  "Decode SetWorkspacePriorityError's `workspace_ref_mismatch' cause arm from
JSON."
  (zettel-workspace-wire-decode-set-workspace-priority-workspace-ref-mismatch json))

(defun zettel-workspace-wire-decode-set-workspace-priority-error-transferring-away (json)
  "Decode SetWorkspacePriorityError's `transferring_away' cause arm from JSON."
  (zettel-workspace-wire-decode-set-workspace-priority-transferring-away json))

(defun zettel-workspace-wire-decode-set-workspace-priority-error-not-yet-adopted (json)
  "Decode SetWorkspacePriorityError's `not_yet_adopted' cause arm from JSON."
  (zettel-workspace-wire-decode-set-workspace-priority-not-yet-adopted json))

(defun zettel-workspace-wire-decode-set-workspace-priority-error (json)
  "Decode SetWorkspacePriorityError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "SetWorkspacePriorityError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-set-workspace-priority-error-unknown-workspace)
         (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-set-workspace-priority-error-workspace-ref-mismatch)
         (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-set-workspace-priority-error-transferring-away)
         (list 'notYetAdopted :not-yet-adopted #'zettel-workspace-wire-decode-set-workspace-priority-error-not-yet-adopted))))))

(defun zettel-workspace-wire-decode-set-workspace-priority-response-success (json)
  "Decode SetWorkspacePriorityResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-set-workspace-priority-success json))

(defun zettel-workspace-wire-decode-set-workspace-priority-response-error (json)
  "Decode SetWorkspacePriorityResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-set-workspace-priority-error json))

(defun zettel-workspace-wire-decode-set-workspace-priority-response (json)
  "Decode SetWorkspacePriorityResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "SetWorkspacePriorityResponse" json
   #'zettel-workspace-wire-decode-set-workspace-priority-response-success
   #'zettel-workspace-wire-decode-set-workspace-priority-response-error))


;;;; ---- SwapWorkspaces --------------------------------------------

(defun zettel-workspace-wire-encode-swap-workspaces-request-workspace (ref)
  "Encode SwapWorkspacesRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-swap-workspaces-request-target (ref)
  "Encode SwapWorkspacesRequest's `target' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-swap-workspaces-request (request)
  "Encode SwapWorkspacesRequest from plist REQUEST.
REQUEST is (:workspace REF :target REF): the two workspaces whose places in
the registry order are exchanged.  Both are required."
  (let ((message "SwapWorkspacesRequest"))
    (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-swap-workspaces-request")
    (list (cons 'workspace
                (zettel-workspace-wire-encode-swap-workspaces-request-workspace
                 (zettel-workspace-wire-verbs--require
                  message "workspace" (plist-get request :workspace))))
          (cons 'target
                (zettel-workspace-wire-encode-swap-workspaces-request-target
                 (zettel-workspace-wire-verbs--require
                  message "target" (plist-get request :target)))))))

(defun zettel-workspace-wire-decode-swap-workspaces-success (json)
  "Decode SwapWorkspacesSuccess from JSON.
Empty: the roster push carries the new order."
  (zettel-workspace-wire-verbs--decode-empty "SwapWorkspacesSuccess" json))

(defun zettel-workspace-wire-decode-swap-workspaces-unknown-workspace-workspace (json)
  "Decode SwapWorkspacesUnknownWorkspace's `workspace' use site from JSON."
  (zettel-workspace-wire-decode-workspace-ref json))

(defun zettel-workspace-wire-decode-swap-workspaces-unknown-workspace (json)
  "Decode SwapWorkspacesUnknownWorkspace from JSON into (:workspace REF).
The ref the registry does not hold."
  (let ((message "SwapWorkspacesUnknownWorkspace"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace))
    (list :workspace (zettel-workspace-wire-verbs--decode-required-message
                      message 'workspace json
                      #'zettel-workspace-wire-decode-swap-workspaces-unknown-workspace-workspace))))

(defun zettel-workspace-wire-decode-swap-workspaces-workspace-ref-mismatch-workspace (json)
  "Decode SwapWorkspacesWorkspaceRefMismatch's `workspace' use site from
JSON."
  (zettel-workspace-wire-decode-workspace-ref json))

(defun zettel-workspace-wire-decode-swap-workspaces-workspace-ref-mismatch (json)
  "Decode SwapWorkspacesWorkspaceRefMismatch from JSON into a plist
\(`:workspace' `:registry-dir').
The mismatched ref and the dir the registry holds for its id."
  (let ((message "SwapWorkspacesWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace registryDir))
    (list :workspace (zettel-workspace-wire-verbs--decode-required-message
                      message 'workspace json
                      #'zettel-workspace-wire-decode-swap-workspaces-workspace-ref-mismatch-workspace)
          :registry-dir (zettel-workspace-wire-verbs--decode-string
                         message 'registryDir json))))

(defun zettel-workspace-wire-decode-swap-workspaces-transferring-away (json)
  "Decode SwapWorkspacesTransferringAway from JSON into (:address).
This daemon released a workspace to a successor; dial `address'."
  (let ((message "SwapWorkspacesTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string
                    message 'address json))))

(defun zettel-workspace-wire-decode-swap-workspaces-not-yet-adopted (json)
  "Decode SwapWorkspacesNotYetAdopted from JSON into (:address A).
A joining daemon has not adopted this workspace yet; A is the daemon
serving it meanwhile, nil when none does."
  (zettel-workspace-wire-decode-not-yet-adopted "SwapWorkspacesNotYetAdopted" json))

(defun zettel-workspace-wire-decode-swap-workspaces-error-unknown-workspace (json)
  "Decode SwapWorkspacesError's `unknown_workspace' cause arm from JSON."
  (zettel-workspace-wire-decode-swap-workspaces-unknown-workspace json))

(defun zettel-workspace-wire-decode-swap-workspaces-error-workspace-ref-mismatch (json)
  "Decode SwapWorkspacesError's `workspace_ref_mismatch' cause arm from
JSON."
  (zettel-workspace-wire-decode-swap-workspaces-workspace-ref-mismatch json))

(defun zettel-workspace-wire-decode-swap-workspaces-error-transferring-away (json)
  "Decode SwapWorkspacesError's `transferring_away' cause arm from JSON."
  (zettel-workspace-wire-decode-swap-workspaces-transferring-away json))

(defun zettel-workspace-wire-decode-swap-workspaces-error-not-yet-adopted (json)
  "Decode SwapWorkspacesError's `not_yet_adopted' cause arm from JSON."
  (zettel-workspace-wire-decode-swap-workspaces-not-yet-adopted json))

(defun zettel-workspace-wire-decode-swap-workspaces-other-repository (json)
  "Decode SwapWorkspacesOtherRepository from JSON.  Empty: the two
workspaces belong to different repositories, whose tabs never interleave."
  (zettel-workspace-wire-verbs--decode-empty "SwapWorkspacesOtherRepository" json))

(defun zettel-workspace-wire-decode-swap-workspaces-error-other-repository (json)
  "Decode SwapWorkspacesError's `other_repository' cause arm from JSON."
  (zettel-workspace-wire-decode-swap-workspaces-other-repository json))

(defun zettel-workspace-wire-decode-swap-workspaces-not-siblings (json)
  "Decode SwapWorkspacesNotSiblings from JSON.  Empty: the two workspaces
are neither both top-level nor children of one parent, and a child's tab
always follows its parent's."
  (zettel-workspace-wire-verbs--decode-empty "SwapWorkspacesNotSiblings" json))

(defun zettel-workspace-wire-decode-swap-workspaces-error (json)
  "Decode SwapWorkspacesError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "SwapWorkspacesError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted otherRepository notSiblings))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-swap-workspaces-error-unknown-workspace)
                 (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-swap-workspaces-error-workspace-ref-mismatch)
                 (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-swap-workspaces-error-transferring-away)
                 (list 'notYetAdopted :not-yet-adopted #'zettel-workspace-wire-decode-swap-workspaces-error-not-yet-adopted)
                 (list 'otherRepository :other-repository #'zettel-workspace-wire-decode-swap-workspaces-error-other-repository)
                 (list 'notSiblings :not-siblings #'zettel-workspace-wire-decode-swap-workspaces-not-siblings))))))

(defun zettel-workspace-wire-decode-swap-workspaces-response-success (json)
  "Decode SwapWorkspacesResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-swap-workspaces-success json))

(defun zettel-workspace-wire-decode-swap-workspaces-response-error (json)
  "Decode SwapWorkspacesResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-swap-workspaces-error json))

(defun zettel-workspace-wire-decode-swap-workspaces-response (json)
  "Decode SwapWorkspacesResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "SwapWorkspacesResponse" json
   #'zettel-workspace-wire-decode-swap-workspaces-response-success
   #'zettel-workspace-wire-decode-swap-workspaces-response-error))


;;;; ---- MoveWorkspace ---------------------------------------------

(defun zettel-workspace-wire-encode-move-workspace-request-workspace (ref)
  "Encode MoveWorkspaceRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-move-workspace-request-target (ref)
  "Encode MoveWorkspaceRequest's `target' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-move-workspace-request (request)
  "Encode MoveWorkspaceRequest from plist REQUEST.
REQUEST is (:workspace REF :target REF): WORKSPACE moves onto TARGET's tab
in the sidebar's arrangement, the tabs between shifting over.  Both are
required."
  (let ((message "MoveWorkspaceRequest"))
    (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-move-workspace-request")
    (list (cons 'workspace
                (zettel-workspace-wire-encode-move-workspace-request-workspace
                 (zettel-workspace-wire-verbs--require
                  message "workspace" (plist-get request :workspace))))
          (cons 'target
                (zettel-workspace-wire-encode-move-workspace-request-target
                 (zettel-workspace-wire-verbs--require
                  message "target" (plist-get request :target)))))))

(defun zettel-workspace-wire-decode-move-workspace-success (json)
  "Decode MoveWorkspaceSuccess from JSON.
Empty: the roster push carries the new order."
  (zettel-workspace-wire-verbs--decode-empty "MoveWorkspaceSuccess" json))

(defun zettel-workspace-wire-decode-move-workspace-unknown-workspace-workspace (json)
  "Decode MoveWorkspaceUnknownWorkspace's `workspace' use site from JSON."
  (zettel-workspace-wire-decode-workspace-ref json))

(defun zettel-workspace-wire-decode-move-workspace-unknown-workspace (json)
  "Decode MoveWorkspaceUnknownWorkspace from JSON into (:workspace REF).
The ref the registry does not hold."
  (let ((message "MoveWorkspaceUnknownWorkspace"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace))
    (list :workspace (zettel-workspace-wire-verbs--decode-required-message
                      message 'workspace json
                      #'zettel-workspace-wire-decode-move-workspace-unknown-workspace-workspace))))

(defun zettel-workspace-wire-decode-move-workspace-workspace-ref-mismatch-workspace (json)
  "Decode MoveWorkspaceWorkspaceRefMismatch's `workspace' use site from
JSON."
  (zettel-workspace-wire-decode-workspace-ref json))

(defun zettel-workspace-wire-decode-move-workspace-workspace-ref-mismatch (json)
  "Decode MoveWorkspaceWorkspaceRefMismatch from JSON into a plist
\(`:workspace' `:registry-dir').
The mismatched ref and the dir the registry holds for its id."
  (let ((message "MoveWorkspaceWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace registryDir))
    (list :workspace (zettel-workspace-wire-verbs--decode-required-message
                      message 'workspace json
                      #'zettel-workspace-wire-decode-move-workspace-workspace-ref-mismatch-workspace)
          :registry-dir (zettel-workspace-wire-verbs--decode-string
                         message 'registryDir json))))

(defun zettel-workspace-wire-decode-move-workspace-transferring-away (json)
  "Decode MoveWorkspaceTransferringAway from JSON into (:address).
This daemon released a workspace to a successor; dial `address'."
  (let ((message "MoveWorkspaceTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string
                    message 'address json))))

(defun zettel-workspace-wire-decode-move-workspace-not-yet-adopted (json)
  "Decode MoveWorkspaceNotYetAdopted from JSON into (:address A).
A joining daemon has not adopted this workspace yet; A is the daemon
serving it meanwhile, nil when none does."
  (zettel-workspace-wire-decode-not-yet-adopted "MoveWorkspaceNotYetAdopted" json))

(defun zettel-workspace-wire-decode-move-workspace-other-repository (json)
  "Decode MoveWorkspaceOtherRepository from JSON.  Empty: the two
workspaces belong to different repositories, whose tabs never interleave."
  (zettel-workspace-wire-verbs--decode-empty "MoveWorkspaceOtherRepository" json))

(defun zettel-workspace-wire-decode-move-workspace-not-siblings (json)
  "Decode MoveWorkspaceNotSiblings from JSON.  Empty: the two workspaces
are neither both top-level nor children of one parent."
  (zettel-workspace-wire-verbs--decode-empty "MoveWorkspaceNotSiblings" json))

(defun zettel-workspace-wire-decode-move-workspace-error-unknown-workspace (json)
  "Decode MoveWorkspaceError's `unknown_workspace' cause arm from JSON."
  (zettel-workspace-wire-decode-move-workspace-unknown-workspace json))

(defun zettel-workspace-wire-decode-move-workspace-error-workspace-ref-mismatch (json)
  "Decode MoveWorkspaceError's `workspace_ref_mismatch' cause arm from
JSON."
  (zettel-workspace-wire-decode-move-workspace-workspace-ref-mismatch json))

(defun zettel-workspace-wire-decode-move-workspace-error-transferring-away (json)
  "Decode MoveWorkspaceError's `transferring_away' cause arm from JSON."
  (zettel-workspace-wire-decode-move-workspace-transferring-away json))

(defun zettel-workspace-wire-decode-move-workspace-error-not-yet-adopted (json)
  "Decode MoveWorkspaceError's `not_yet_adopted' cause arm from JSON."
  (zettel-workspace-wire-decode-move-workspace-not-yet-adopted json))

(defun zettel-workspace-wire-decode-move-workspace-error-other-repository (json)
  "Decode MoveWorkspaceError's `other_repository' cause arm from JSON."
  (zettel-workspace-wire-decode-move-workspace-other-repository json))

(defun zettel-workspace-wire-decode-move-workspace-error-not-siblings (json)
  "Decode MoveWorkspaceError's `not_siblings' cause arm from JSON."
  (zettel-workspace-wire-decode-move-workspace-not-siblings json))

(defun zettel-workspace-wire-decode-move-workspace-error (json)
  "Decode MoveWorkspaceError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "MoveWorkspaceError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted otherRepository notSiblings))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-move-workspace-error-unknown-workspace)
                 (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-move-workspace-error-workspace-ref-mismatch)
                 (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-move-workspace-error-transferring-away)
                 (list 'notYetAdopted :not-yet-adopted #'zettel-workspace-wire-decode-move-workspace-error-not-yet-adopted)
                 (list 'otherRepository :other-repository #'zettel-workspace-wire-decode-move-workspace-error-other-repository)
                 (list 'notSiblings :not-siblings #'zettel-workspace-wire-decode-move-workspace-error-not-siblings))))))

(defun zettel-workspace-wire-decode-move-workspace-response-success (json)
  "Decode MoveWorkspaceResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-move-workspace-success json))

(defun zettel-workspace-wire-decode-move-workspace-response-error (json)
  "Decode MoveWorkspaceResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-move-workspace-error json))

(defun zettel-workspace-wire-decode-move-workspace-response (json)
  "Decode MoveWorkspaceResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "MoveWorkspaceResponse" json
   #'zettel-workspace-wire-decode-move-workspace-response-success
   #'zettel-workspace-wire-decode-move-workspace-response-error))


;;;; ---- RegisterRepository ---------------------------------------------
;;
;; A REPOSITORY WITH NO WORKSPACE.  The request carries ANY path inside the
;; repository -- a file as readily as a directory, because "pick a file" is
;; the gesture the command is built on -- and the daemon resolves and mints
;; the identity from it.  `already_known' is an ANSWER rather than a
;; refusal: re-registering succeeds, and the caller says which of the two it
;; was.

(defun zettel-workspace-wire-encode-register-repository-request (request)
  "Encode RegisterRepositoryRequest from plist REQUEST (:path PATH).
A PATH, not an identity: the daemon resolves the repository from it and
mints the identity, which the response returns."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-register-repository-request")
  (list (cons 'path
              (zettel-workspace-wire-verbs--require-string
               "RegisterRepositoryRequest" "path" (plist-get request :path)))))

(defun zettel-workspace-wire-decode-register-repository-success-repository (json)
  "Decode RegisterRepositorySuccess's `repository' use site from JSON."
  (zettel-workspace-wire-decode-repository-ref json))

(defun zettel-workspace-wire-decode-register-repository-success-workspace (json)
  "Decode RegisterRepositorySuccess\='s `workspace\=' use site from JSON."
  (zettel-workspace-wire-decode-workspace-ref json))

(defun zettel-workspace-wire-decode-register-repository-success (json)
  "Decode RegisterRepositorySuccess from JSON.
The plist is (:repository REF :already-known BOOL :workspace REF
:workspace-already-known BOOL).  BOTH refs are REQUIRED on a success: the
endpoint registers the repository\='s main worktree as a workspace through
the same registration `RegisterWorkspace\=' runs (owner ruling,
2026-09-14), and never answers without one.  The two already-known bools
are INDEPENDENT -- a repository minted by an earlier RegisterWorkspace is
already known while its workspace is too, and a repository registered
before that ruling landed is already known while its workspace is fresh."
  (let ((message "RegisterRepositorySuccess"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(repository alreadyKnown workspace workspaceAlreadyKnown))
    (list :repository (zettel-workspace-wire-decode-register-repository-success-repository
                       (zettel-workspace-wire-verbs--require
                        message "repository" (cdr (assq 'repository json))))
          :already-known (zettel-workspace-wire--decode-bool message 'alreadyKnown json)
          :workspace (zettel-workspace-wire-decode-register-repository-success-workspace
                      (zettel-workspace-wire-verbs--require
                       message "workspace" (cdr (assq 'workspace json))))
          :workspace-already-known
          (zettel-workspace-wire--decode-bool message 'workspaceAlreadyKnown json))))

(defun zettel-workspace-wire-decode-register-repository-not-in-a-repository (json)
  "Decode RegisterRepositoryNotInARepository from JSON.  Empty: the path is
readable but lies inside no git work tree."
  (zettel-workspace-wire-verbs--decode-empty "RegisterRepositoryNotInARepository" json))

(defun zettel-workspace-wire-decode-register-repository-unreadable-path (json)
  "Decode RegisterRepositoryUnreadablePath from JSON.  Empty: the path cannot
be read at all."
  (zettel-workspace-wire-verbs--decode-empty "RegisterRepositoryUnreadablePath" json))

(defun zettel-workspace-wire-decode-register-repository-error-not-in-a-repository (json)
  "Decode RegisterRepositoryError's `not_in_a_repository' cause arm from JSON."
  (zettel-workspace-wire-decode-register-repository-not-in-a-repository json))

(defun zettel-workspace-wire-decode-register-repository-error-unreadable-path (json)
  "Decode RegisterRepositoryError's `unreadable_path' cause arm from JSON."
  (zettel-workspace-wire-decode-register-repository-unreadable-path json))

(defun zettel-workspace-wire-decode-register-repository-error-inside-temporary-directory (json)
  "Decode RegisterRepositoryError's `inside_temporary_directory' cause arm.
The repository's main worktree lies inside a temporary directory; JSON
carries the canonical `dir' and `temporary_root'."
  (zettel-workspace-wire-decode-inside-temporary-directory
   "RegisterRepositoryInsideTemporaryDirectory" json))

(defun zettel-workspace-wire-decode-register-repository-error (json)
  "Decode RegisterRepositoryError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "RegisterRepositoryError"))
    (zettel-workspace-wire-verbs--check-keys message json '(notInARepository unreadablePath insideTemporaryDirectory))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'notInARepository :not-in-a-repository
                       #'zettel-workspace-wire-decode-register-repository-error-not-in-a-repository)
                 (list 'unreadablePath :unreadable-path
                       #'zettel-workspace-wire-decode-register-repository-error-unreadable-path)
                 (list 'insideTemporaryDirectory :inside-temporary-directory
                       #'zettel-workspace-wire-decode-register-repository-error-inside-temporary-directory))))))

(defun zettel-workspace-wire-decode-register-repository-response-success (json)
  "Decode RegisterRepositoryResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-register-repository-success json))

(defun zettel-workspace-wire-decode-register-repository-response-error (json)
  "Decode RegisterRepositoryResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-register-repository-error json))

(defun zettel-workspace-wire-decode-register-repository-response (json)
  "Decode RegisterRepositoryResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "RegisterRepositoryResponse" json
   #'zettel-workspace-wire-decode-register-repository-response-success
   #'zettel-workspace-wire-decode-register-repository-response-error))


;;;; ---- ForgetRepository -----------------------------------------------
;;
;; THE REGISTRY STOPS KNOWING A REPOSITORY, and no file is touched.  The
;; editor names the repository by a path inside it (the `containing' arm);
;; the `under' arm is the CLI's.  Every open workspace of the repository is
;; stood down by the daemon, so the request needs no such workspace gone
;; first.

(defun zettel-workspace-wire-encode-forget-repository-request (request)
  "Encode ForgetRepositoryRequest from plist REQUEST (:path PATH).
PATH is any absolute path inside the repository, sent as the `containing'
arm of the request's `target' oneof."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-forget-repository-request")
  (list (cons 'containing
              (list (cons 'path
                          (zettel-workspace-wire-verbs--require-string
                           "ForgetRepositoryContaining" "path" (plist-get request :path)))))))

(defun zettel-workspace-wire-decode-forgotten-repository (json)
  "Decode ForgottenRepository from JSON into (:repository REF :workspaces REFS)."
  (let ((message "ForgottenRepository"))
    (zettel-workspace-wire-verbs--check-keys message json '(repository workspaces))
    (list :repository (zettel-workspace-wire-verbs--decode-required-message
                       message 'repository json #'zettel-workspace-wire-decode-repository-ref)
          :workspaces (zettel-workspace-wire-verbs--decode-repeated
                       message 'workspaces json #'zettel-workspace-wire-decode-workspace-ref))))

(defun zettel-workspace-wire-decode-forget-repository-success (json)
  "Decode ForgetRepositorySuccess from JSON into (:forgotten LIST).
The list is empty only for an `under' request, so a caller that sent
`containing' reads at least one element."
  (let ((message "ForgetRepositorySuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(forgotten))
    (list :forgotten (zettel-workspace-wire-verbs--decode-repeated
                      message 'forgotten json #'zettel-workspace-wire-decode-forgotten-repository))))

(defun zettel-workspace-wire-decode-forget-repository-error-unknown-repository (json)
  "Decode ForgetRepositoryUnknownRepository from JSON into (:dir DIR)."
  (let ((message "ForgetRepositoryUnknownRepository"))
    (zettel-workspace-wire-verbs--check-keys message json '(dir))
    (list :dir (zettel-workspace-wire-verbs--decode-string message 'dir json))))

(defun zettel-workspace-wire-decode-forget-repository-error-merge-pending (json)
  "Decode ForgetRepositoryMergePending from JSON.
The result is (:workspace REF :merge-state S)."
  (let ((message "ForgetRepositoryMergePending"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace mergeState))
    (list :workspace (zettel-workspace-wire-verbs--decode-required-message
                      message 'workspace json #'zettel-workspace-wire-decode-workspace-ref)
          :merge-state (zettel-workspace-wire-verbs--decode-string message 'mergeState json))))

(defun zettel-workspace-wire-decode-forget-repository-error-transferring-away (json)
  "Decode ForgetRepositoryTransferringAway from JSON into (:address ADDRESS)."
  (let ((message "ForgetRepositoryTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string message 'address json))))

(defun zettel-workspace-wire-decode-forget-repository-error (json)
  "Decode ForgetRepositoryError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "ForgetRepositoryError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(notInARepository unreadablePath unknownRepository mergePending transferringAway notYetAdopted))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'notInARepository :not-in-a-repository
                       (zettel-workspace-wire-verbs--empty-arm "ForgetRepositoryNotInARepository"))
                 (list 'unreadablePath :unreadable-path
                       (zettel-workspace-wire-verbs--empty-arm "ForgetRepositoryUnreadablePath"))
                 (list 'unknownRepository :unknown-repository
                       #'zettel-workspace-wire-decode-forget-repository-error-unknown-repository)
                 (list 'mergePending :merge-pending
                       #'zettel-workspace-wire-decode-forget-repository-error-merge-pending)
                 (list 'transferringAway :transferring-away
                       #'zettel-workspace-wire-decode-forget-repository-error-transferring-away)
                 (list 'notYetAdopted :not-yet-adopted
                       (zettel-workspace-wire-verbs--not-yet-adopted-arm "ForgetRepositoryNotYetAdopted")))))))

(defun zettel-workspace-wire-decode-forget-repository-response (json)
  "Decode ForgetRepositoryResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "ForgetRepositoryResponse" json
   #'zettel-workspace-wire-decode-forget-repository-success
   #'zettel-workspace-wire-decode-forget-repository-error))


;;;; ---- SubmitPrompt: encode -------------------------------------------

(defun zettel-workspace-wire-encode-submit-prompt-request-said (said)
  "Encode SubmitPromptRequest's `said' use site from SAID."
  (zettel-workspace-wire-encode-user-said said))

(defun zettel-workspace-wire-encode-submit-prompt-request-origin (origin)
  "Encode SubmitPromptRequest's `origin' use site from ORIGIN."
  (zettel-workspace-wire-encode-prompt-origin origin))

(defun zettel-workspace-wire-encode-submit-prompt-request-workspace (ref)
  "Encode SubmitPromptRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defconst zettel-workspace-wire-submit-prompt-deliveries
  '((:deferred . "SUBMIT_PROMPT_DELIVERY_DEFERRED")
    (:now . "SUBMIT_PROMPT_DELIVERY_NOW")
    (:update-response . "SUBMIT_PROMPT_DELIVERY_UPDATE_RESPONSE"))
  "The SubmitPromptDelivery vocabulary Emacs sends, keyword to wire name.
UNSPECIFIED is deliberately ABSENT: the ordinary delivery is the field's
ABSENCE, and a request carrying the zero value is refused as
InvalidArgument, so it has no elisp spelling to reach for by accident.")

(defun zettel-workspace-wire-encode-submit-prompt-delivery (value)
  "Encode the SubmitPromptDelivery keyword VALUE as its protojson enum name.
The one spelling of a delivery Emacs writes: the request encoder and the
held-prompt ingress's entry (`held-ingress.el') both read it, so the two
can never name a deferral differently.  The vocabulary is closed; an
unknown keyword is refused before anything is built."
  (let ((name (cdr (assq value zettel-workspace-wire-submit-prompt-deliveries))))
    (unless name
      (zettel-workspace-wire-verbs--fail "SubmitPromptRequest" "delivery" "unknown delivery"))
    name))

(defun zettel-workspace-wire-encode-submit-prompt-request (request)
  "Encode SubmitPromptRequest from plist REQUEST.
REQUEST is (:workspace REF :said SAID :idempotency-key STRING :origin
KEYWORD) plus the OPTIONAL :delivery KEYWORD
\(`zettel-workspace-wire-submit-prompt-deliveries'; absent is the ordinary
delivery, so it is appended only when set) and the OPTIONAL
:submitted-at-unix-ms INTEGER, the instant the person submitted, which the
page times the prompt's echo from (absent on a retry).  The first
four are required: the workspace names WHICH workspace the submission
belongs to and is echoed verbatim like every other per-workspace request
(it is required even though `feed' is not, because the root feed has no id
of its own); an empty idempotency key defeats the duplicate refusal that
makes a retry safe; and the origin is REQUIRED and never UNSPECIFIED
because a stored turn must trace back to the exact send site.  `feed' is
never set — Emacs composes into the workspace's root feed only, so the
absent field IS that fact.

No reply target rides the request: the daemon holds the feed's selection
(SelectFeedRow) and applies its own when the prompt is sent."
  (let ((message "SubmitPromptRequest")
        (delivery (plist-get request :delivery))
        (submitted-at (plist-get request :submitted-at-unix-ms)))
    (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-submit-prompt-request origin={origin} delivery={delivery}"
                      :origin (plist-get request :origin) :delivery (prin1-to-string delivery))
    (append
     (list (cons 'workspace
                 (zettel-workspace-wire-encode-submit-prompt-request-workspace
                  (zettel-workspace-wire-verbs--require message "workspace"
                                                   (plist-get request :workspace))))
           (cons 'said (zettel-workspace-wire-encode-submit-prompt-request-said
                        (zettel-workspace-wire-verbs--require message "said"
                                                         (plist-get request :said))))
           (cons 'idempotencyKey
                 (zettel-workspace-wire-verbs--require-string message "idempotency_key"
                                                         (plist-get request :idempotency-key)))
           (cons 'origin (zettel-workspace-wire-encode-submit-prompt-request-origin
                          (zettel-workspace-wire-verbs--require message "origin"
                                                           (plist-get request :origin)))))
     ;; OPTIONAL field: its absence is the ordinary delivery.
     (when delivery
       (list (cons 'delivery (zettel-workspace-wire-encode-submit-prompt-delivery delivery))))
     ;; OPTIONAL field: absent on a retry, whose wait is not the echo.
     (when submitted-at
       (list (cons 'submittedAtUnixMs
                   (zettel-workspace-wire-verbs--encode-int64 message "submitted_at_unix_ms" submitted-at)))))))


;;;; ---- SubmitPrompt: decode -------------------------------------------

(defun zettel-workspace-wire-decode-submit-prompt-turn-turn (json)
  "Decode SubmitPromptTurn's `turn' use site from JSON."
  (zettel-workspace-wire-decode-turn-id json))

(defun zettel-workspace-wire-decode-submit-prompt-turn (json)
  "Decode SubmitPromptTurn from JSON into (:turn TURN-ID).
The minted turn is what the client matches against FeedRow.turn, so it is
non-optional: a turn arm without it is a contract breach."
  (let ((message "SubmitPromptTurn"))
    (zettel-workspace-wire-verbs--check-keys message json '(turn))
    (list :turn (zettel-workspace-wire-decode-submit-prompt-turn-turn
                 (zettel-workspace-wire-verbs--require message "turn" (cdr (assq 'turn json)))))))

(defun zettel-workspace-wire-verbs--decode-panel-payload (json)
  "Return the panel arm's payload JSON verbatim.
The panels are frontend.v1 views the WEBAPP draws; Emacs learns only WHICH
command was recognized, so the payload is kept as the raw decoded alist
rather than modeled here."
  json)

(defun zettel-workspace-wire-decode-submit-prompt-command-panel (json)
  "Decode SubmitPromptCommandPanel from JSON into (:arm ARM :value RAW).
ARM is the recognized command; RAW is the panel payload verbatim.  Tags 2
and 3 are RETIRED in the proto, so `cost' and `usage' are not arms and
arrive here as unknown fields."
  (let ((message "SubmitPromptCommandPanel")
        (panels '(status todos agents mcp context help)))
    (zettel-workspace-wire-verbs--check-keys message json panels)
    (zettel-workspace-wire-verbs--decode-oneof
     message "panel" json
     (mapcar (lambda (name)
               (list name (intern (concat ":" (symbol-name name)))
                     #'zettel-workspace-wire-verbs--decode-panel-payload))
             panels))))

(defun zettel-workspace-wire-decode-submit-prompt-command-refused (json)
  "Decode SubmitPromptCommandRefused from JSON into (:command STRING)."
  (let ((message "SubmitPromptCommandRefused"))
    (zettel-workspace-wire-verbs--check-keys message json '(command))
    (list :command (zettel-workspace-wire-verbs--decode-string message 'command json))))

(defun zettel-workspace-wire-decode-submit-prompt-command-acted (json)
  "Decode SubmitPromptCommandActed from JSON.  Empty: a session-acting command
was recognized and queued as an act that mints no turn; the visible effect
arrives on the component streams."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptCommandActed" json))

(defun zettel-workspace-wire-decode-submit-prompt-ask-answered (json)
  "Decode SubmitPromptAskAnswered from JSON.  Empty: a plain send made
while an ask stood was delivered as that ask's typed answer and minted no
turn; the visible effect is the card's re-push."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptAskAnswered" json))

(defun zettel-workspace-wire-decode-submit-prompt-response-revising (json)
  "Decode SubmitPromptResponseRevising from JSON into a plist (`:row').
Words of a final response were highlighted as the prompt was sent, so it
revises that response instead of minting a turn.  ROW is the response's
decoded FeedId; the revision itself arrives on the feed."
  (let ((message "SubmitPromptResponseRevising"))
    (zettel-workspace-wire-verbs--check-keys message json '(row))
    (list :row (zettel-workspace-wire-verbs--decode-required-message
                message 'row json #'zettel-workspace-wire-decode-feed-id))))

(defun zettel-workspace-wire-decode-submit-prompt-question-sent (json)
  "Decode SubmitPromptQuestionSent from JSON into a plist (`:row' `:recipient').
A question about a card stood as the prompt was sent, so the daemon sent
it to the home repository's main workspace.  ROW is the card's decoded
FeedId; RECIPIENT is that workspace's name."
  (let ((message "SubmitPromptQuestionSent"))
    (zettel-workspace-wire-verbs--check-keys message json '(row recipient))
    (list :row (zettel-workspace-wire-verbs--decode-required-message
                message 'row json #'zettel-workspace-wire-decode-feed-id)
          :recipient (zettel-workspace-wire-verbs--decode-required-string message 'recipient json))))

(defun zettel-workspace-wire-decode-submit-prompt-success-question-sent (json)
  "Decode SubmitPromptSuccess's `question_sent' outcome arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-question-sent json))

(defun zettel-workspace-wire-decode-submit-prompt-success-response-revising (json)
  "Decode SubmitPromptSuccess's `response_revising' outcome arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-response-revising json))

(defun zettel-workspace-wire-decode-submit-prompt-success-ask-answered (json)
  "Decode SubmitPromptSuccess's `ask_answered' outcome arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-ask-answered json))

(defun zettel-workspace-wire-decode-submit-prompt-success-turn (json)
  "Decode SubmitPromptSuccess's `turn' outcome arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-turn json))

(defun zettel-workspace-wire-decode-submit-prompt-success-command-panel (json)
  "Decode SubmitPromptSuccess's `command_panel' outcome arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-command-panel json))

(defun zettel-workspace-wire-decode-submit-prompt-success-command-refused (json)
  "Decode SubmitPromptSuccess's `command_refused' outcome arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-command-refused json))

(defun zettel-workspace-wire-decode-submit-prompt-success-command-acted (json)
  "Decode SubmitPromptSuccess's `command_acted' outcome arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-command-acted json))

(defun zettel-workspace-wire-decode-submit-prompt-success (json)
  "Decode SubmitPromptSuccess from JSON into (:arm ARM :value V).
All seven arms are ANSWERS: a minted turn, a resolved panel, a
recognized-but-unsupported command, a session-acting command the daemon
acted on, a typed answer to a standing ask, a revision of the final
response whose words were highlighted, or a question about a card sent
to the home repository's main workspace.  Only the turn arm means there is
anything to await."
  (let ((message "SubmitPromptSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(turn commandPanel commandRefused commandActed askAnswered responseRevising questionSent))
    (zettel-workspace-wire-verbs--decode-oneof
     message "outcome" json
     (list (list 'turn :turn #'zettel-workspace-wire-decode-submit-prompt-success-turn)
           (list 'commandPanel :command-panel
                 #'zettel-workspace-wire-decode-submit-prompt-success-command-panel)
           (list 'commandRefused :command-refused
                 #'zettel-workspace-wire-decode-submit-prompt-success-command-refused)
           (list 'commandActed :command-acted
                 #'zettel-workspace-wire-decode-submit-prompt-success-command-acted)
           (list 'askAnswered :ask-answered
                 #'zettel-workspace-wire-decode-submit-prompt-success-ask-answered)
           (list 'responseRevising :response-revising
                 #'zettel-workspace-wire-decode-submit-prompt-success-response-revising)
           (list 'questionSent :question-sent
                 #'zettel-workspace-wire-decode-submit-prompt-success-question-sent)))))

(defun zettel-workspace-wire-decode-submit-prompt-refused-merging (json)
  "Decode SubmitPromptRefusedMerging from JSON.  Empty: a merge is in flight
and the prompt arrived after it began."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptRefusedMerging" json))

(defun zettel-workspace-wire-decode-submit-prompt-unknown-workspace (json)
  "Decode SubmitPromptUnknownWorkspace from JSON.  Empty: The workspace id is
not in the daemon's registry."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-submit-prompt-workspace-ref-mismatch (json)
  "Decode SubmitPromptWorkspaceRefMismatch from JSON into a plist (`:registry-
dir').
The echoed dir disagrees with the registry's dir for this id."
  (let ((message "SubmitPromptWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string
                       message 'registryDir json))))

(defun zettel-workspace-wire-decode-submit-prompt-transferring-away (json)
  "Decode SubmitPromptTransferringAway from JSON into a plist (`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((message "SubmitPromptTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string
                       message 'address json))))

(defun zettel-workspace-wire-decode-submit-prompt-not-yet-adopted (json)
  "Decode SubmitPromptNotYetAdopted from JSON into (:address A).
A joining daemon has not adopted this workspace yet; A is the daemon
serving it meanwhile, nil when none does."
  (zettel-workspace-wire-decode-not-yet-adopted "SubmitPromptNotYetAdopted" json))

(defun zettel-workspace-wire-decode-submit-prompt-feed-not-in-workspace (json)
  "Decode SubmitPromptFeedNotInWorkspace from JSON.  Empty: The FeedId decodes
to another workspace."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptFeedNotInWorkspace" json))

(defun zettel-workspace-wire-decode-submit-prompt-feed-undecodable (json)
  "Decode SubmitPromptFeedUndecodable from JSON.  Empty: The FeedId does not
decode."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptFeedUndecodable" json))

(defun zettel-workspace-wire-decode-submit-prompt-no-session (json)
  "Decode SubmitPromptNoSession from JSON into (`:detail').
The workspace has no session the daemon could submit to, and `detail' is
the daemon's own account of why (no revival wired, the revival failed, the
watcher missing), echoed verbatim and never switched on."
  (zettel-workspace-wire-verbs--decode-detail "SubmitPromptNoSession" json))

(defun zettel-workspace-wire-decode-submit-prompt-duplicate-submission (json)
  "Decode SubmitPromptDuplicateSubmission from JSON.  Empty: the client-minted
`idempotency_key' was already accepted for this workspace, so the earlier
submission stands and nothing is submitted twice."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptDuplicateSubmission" json))

(defun zettel-workspace-wire-decode-submit-prompt-error-merging (json)
  "Decode SubmitPromptError's `merging' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-refused-merging json))

(defun zettel-workspace-wire-decode-submit-prompt-error-unknown-workspace (json)
  "Decode SubmitPromptError's `unknown_workspace' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-unknown-workspace json))

(defun zettel-workspace-wire-decode-submit-prompt-error-workspace-ref-mismatch (json)
  "Decode SubmitPromptError's `workspace_ref_mismatch' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-workspace-ref-mismatch json))

(defun zettel-workspace-wire-decode-submit-prompt-error-transferring-away (json)
  "Decode SubmitPromptError's `transferring_away' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-transferring-away json))

(defun zettel-workspace-wire-decode-submit-prompt-error-not-yet-adopted (json)
  "Decode SubmitPromptError's `not_yet_adopted' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-not-yet-adopted json))

(defun zettel-workspace-wire-decode-submit-prompt-error-feed-not-in-workspace (json)
  "Decode SubmitPromptError's `feed_not_in_workspace' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-feed-not-in-workspace json))

(defun zettel-workspace-wire-decode-submit-prompt-error-feed-undecodable (json)
  "Decode SubmitPromptError's `feed_undecodable' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-feed-undecodable json))

(defun zettel-workspace-wire-decode-submit-prompt-error-no-session (json)
  "Decode SubmitPromptError's `no_session' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-no-session json))

(defun zettel-workspace-wire-decode-submit-prompt-cold-gate (json)
  "Decode SubmitPromptColdGate from JSON into (`:detail').
The workspace's session is PARKED AT ITS COLD GATE: a session exists and
is serving, and it takes no prompt until the gate is answered in the
panel.  `detail' is the gate's own account of what was refused cold --
the same sentence the gate card and the footer carry -- and is never
switched on."
  (zettel-workspace-wire-verbs--decode-detail "SubmitPromptColdGate" json))

(defun zettel-workspace-wire-decode-submit-prompt-error-cold-gate (json)
  "Decode SubmitPromptError's `cold_gate' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-cold-gate json))

(defun zettel-workspace-wire-decode-submit-prompt-model-not-in-catalog (json)
  "Decode SubmitPromptModelNotInCatalog from JSON into (`:detail').
A `/model' act named a model the session's catalog does not hold; the act
was not applied.  `detail' is the shim's own sentence naming the model,
and is never switched on."
  (zettel-workspace-wire-verbs--decode-detail "SubmitPromptModelNotInCatalog" json))

(defun zettel-workspace-wire-decode-submit-prompt-error-model-not-in-catalog (json)
  "Decode SubmitPromptError's `model_not_in_catalog' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-model-not-in-catalog json))

(defun zettel-workspace-wire-decode-submit-prompt-model-refused (json)
  "Decode SubmitPromptModelRefused from JSON into (`:detail').
The vendor refused the model change a `/model' act asked for.  `detail'
is the vendor's own sentence, never switched on."
  (zettel-workspace-wire-verbs--decode-detail "SubmitPromptModelRefused" json))

(defun zettel-workspace-wire-decode-submit-prompt-error-model-refused (json)
  "Decode SubmitPromptError's `model_refused' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-model-refused json))

(defun zettel-workspace-wire-decode-submit-prompt-update-response-refused (json)
  "Decode SubmitPromptUpdateResponseRefused from JSON into (`:detail').
The update of a response from the prompt's entries was refused; `detail'
is the daemon's own sentence, never switched on."
  (zettel-workspace-wire-verbs--decode-detail "SubmitPromptUpdateResponseRefused" json))

(defun zettel-workspace-wire-decode-submit-prompt-error-update-response-refused (json)
  "Decode SubmitPromptError's `update_response_refused' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-update-response-refused json))

(defun zettel-workspace-wire-decode-submit-prompt-ask-not-standing (json)
  "Decode SubmitPromptAskNotStanding from JSON.  Empty: the send was a
typed answer to a standing ask that settled before the answer reached it,
so nothing was submitted."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptAskNotStanding" json))

(defun zettel-workspace-wire-decode-submit-prompt-error-ask-not-standing (json)
  "Decode SubmitPromptError's `ask_not_standing' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-ask-not-standing json))

(defun zettel-workspace-wire-decode-submit-prompt-ask-session-ended (json)
  "Decode SubmitPromptAskSessionEnded from JSON.  Empty: the send was a
typed answer to a standing ask whose session no longer holds it, so the
ask was settled abandoned and nothing was submitted."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptAskSessionEnded" json))

(defun zettel-workspace-wire-decode-submit-prompt-error-ask-session-ended (json)
  "Decode SubmitPromptError's `ask_session_ended' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-ask-session-ended json))

(defun zettel-workspace-wire-decode-submit-prompt-thread-awaiting-first-answer (json)
  "Decode SubmitPromptThreadAwaitingFirstAnswer from JSON.  Empty: a chat
thread's first question is still being answered, so there is no node yet
for another question to be asked of; nothing was submitted."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptThreadAwaitingFirstAnswer" json))

(defun zettel-workspace-wire-decode-submit-prompt-error-thread-awaiting-first-answer (json)
  "Decode SubmitPromptError's `thread_awaiting_first_answer' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-thread-awaiting-first-answer json))

(defun zettel-workspace-wire-decode-submit-prompt-error-duplicate-submission (json)
  "Decode SubmitPromptError's `duplicate_submission' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-duplicate-submission json))

(defun zettel-workspace-wire-decode-submit-prompt-bubble-not-deliverable (json)
  "Decode SubmitPromptBubbleNotDeliverable from JSON.  Empty: the vendor
offers no route to this agent kind."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptBubbleNotDeliverable" json))

(defun zettel-workspace-wire-decode-submit-prompt-bubble-agent-busy (json)
  "Decode SubmitPromptBubbleAgentBusy from JSON.  Empty: the addressed
subagent's own turn is already running."
  (zettel-workspace-wire-verbs--decode-empty "SubmitPromptBubbleAgentBusy" json))

(defun zettel-workspace-wire-decode-submit-prompt-bubble-refused-not-deliverable (json)
  "Decode SubmitPromptBubbleRefused's `not_deliverable' kind arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-bubble-not-deliverable json))

(defun zettel-workspace-wire-decode-submit-prompt-bubble-refused-agent-busy (json)
  "Decode SubmitPromptBubbleRefused's `agent_busy' kind arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-bubble-agent-busy json))

(defun zettel-workspace-wire-decode-submit-prompt-bubble-refused (json)
  "Decode SubmitPromptBubbleRefused from JSON into (`:detail' `:kind').
The SHIM refused a bubble-addressed prompt and the daemon relays that
refusal BY KIND -- the daemon never judges a subagent's turn itself.  The
kind oneof is REQUIRED: the arm is the refusal, so an unset one is a
contract breach.  `detail' is the shim's own account, for a human and for
logs, and is never switched on."
  (let ((message "SubmitPromptBubbleRefused"))
    (zettel-workspace-wire-verbs--check-keys message json '(detail notDeliverable agentBusy))
    (list :detail (zettel-workspace-wire-verbs--decode-string message 'detail json)
          :kind
          (zettel-workspace-wire-verbs--decode-oneof
           message "kind" json
           (list (list 'notDeliverable :not-deliverable
                       #'zettel-workspace-wire-decode-submit-prompt-bubble-refused-not-deliverable)
                 (list 'agentBusy :agent-busy
                       #'zettel-workspace-wire-decode-submit-prompt-bubble-refused-agent-busy))))))

(defun zettel-workspace-wire-decode-submit-prompt-error-bubble-refused (json)
  "Decode SubmitPromptError's `bubble_refused' reason arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-bubble-refused json))

(defun zettel-workspace-wire-decode-submit-prompt-error (json)
  "Decode SubmitPromptError from JSON into (:reason (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset reason is a contract breach and an
arm this codec does not know is refused as an unknown field.
`slash_command_from_agent\', `unknown_sender\' and `fan_out_refused\' are
not decoded: they refuse only an agent\='s prompt, and every prompt the
editor sends is the user\='s."
  (let ((message "SubmitPromptError"))
    (zettel-workspace-wire-verbs--check-keys message json '(merging unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted feedNotInWorkspace feedUndecodable noSession duplicateSubmission bubbleRefused coldGate modelNotInCatalog modelRefused askNotStanding askSessionEnded threadAwaitingFirstAnswer updateResponseRefused))
    (list :reason
          (zettel-workspace-wire-verbs--decode-oneof
           message "reason" json
           (list (list 'merging :merging #'zettel-workspace-wire-decode-submit-prompt-error-merging)
         (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-submit-prompt-error-unknown-workspace)
         (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-submit-prompt-error-workspace-ref-mismatch)
         (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-submit-prompt-error-transferring-away)
         (list 'notYetAdopted :not-yet-adopted #'zettel-workspace-wire-decode-submit-prompt-error-not-yet-adopted)
         (list 'feedNotInWorkspace :feed-not-in-workspace #'zettel-workspace-wire-decode-submit-prompt-error-feed-not-in-workspace)
         (list 'feedUndecodable :feed-undecodable #'zettel-workspace-wire-decode-submit-prompt-error-feed-undecodable)
         (list 'noSession :no-session #'zettel-workspace-wire-decode-submit-prompt-error-no-session)
         (list 'duplicateSubmission :duplicate-submission #'zettel-workspace-wire-decode-submit-prompt-error-duplicate-submission)
         (list 'bubbleRefused :bubble-refused #'zettel-workspace-wire-decode-submit-prompt-error-bubble-refused)
         (list 'coldGate :cold-gate #'zettel-workspace-wire-decode-submit-prompt-error-cold-gate)
         (list 'modelNotInCatalog :model-not-in-catalog #'zettel-workspace-wire-decode-submit-prompt-error-model-not-in-catalog)
         (list 'modelRefused :model-refused #'zettel-workspace-wire-decode-submit-prompt-error-model-refused)
         (list 'askNotStanding :ask-not-standing #'zettel-workspace-wire-decode-submit-prompt-error-ask-not-standing)
         (list 'askSessionEnded :ask-session-ended #'zettel-workspace-wire-decode-submit-prompt-error-ask-session-ended)
         (list 'threadAwaitingFirstAnswer :thread-awaiting-first-answer
               #'zettel-workspace-wire-decode-submit-prompt-error-thread-awaiting-first-answer)
         (list 'updateResponseRefused :update-response-refused
               #'zettel-workspace-wire-decode-submit-prompt-error-update-response-refused))))))

(defun zettel-workspace-wire-decode-submit-prompt-response-success (json)
  "Decode SubmitPromptResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-success json))

(defun zettel-workspace-wire-decode-submit-prompt-response-error (json)
  "Decode SubmitPromptResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-submit-prompt-error json))

(defun zettel-workspace-wire-decode-submit-prompt-response (json)
  "Decode SubmitPromptResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "SubmitPromptResponse" json
   #'zettel-workspace-wire-decode-submit-prompt-response-success
   #'zettel-workspace-wire-decode-submit-prompt-response-error))


;;;; ---- UpdateShutdownSchedule -----------------------------------------

(defun zettel-workspace-wire-encode-update-shutdown-schedule-schedule-reason (reason)
  "Encode UpdateShutdownScheduleSchedule's `reason' use site from REASON."
  (zettel-workspace-wire-encode-drain-reason reason))

(defun zettel-workspace-wire-encode-update-shutdown-schedule-schedule (value)
  "Encode UpdateShutdownScheduleSchedule from plist VALUE (:at-ms N :reason R).
The reason is REQUIRED: every client's restart line names it, and the
drain_scheduled push carries it verbatim."
  (let ((message "UpdateShutdownScheduleSchedule"))
    (list (cons 'atMs (zettel-workspace-wire-verbs--encode-int64
                       message "at_ms"
                       (zettel-workspace-wire-verbs--require message "at_ms"
                                                        (plist-get value :at-ms))))
          (cons 'reason (zettel-workspace-wire-encode-update-shutdown-schedule-schedule-reason
                         (zettel-workspace-wire-verbs--require message "reason"
                                                          (plist-get value :reason)))))))

(defun zettel-workspace-wire-encode-update-shutdown-schedule-cancel (_value)
  "Encode UpdateShutdownScheduleCancel.  Empty: the arm is the whole action."
  nil)

(defun zettel-workspace-wire-encode-update-shutdown-schedule-now-reason (reason)
  "Encode UpdateShutdownScheduleNow's `reason' use site from REASON."
  (zettel-workspace-wire-encode-drain-reason reason))

(defun zettel-workspace-wire-encode-update-shutdown-schedule-now (value)
  "Encode UpdateShutdownScheduleNow from plist VALUE (:reason R).
The reason is REQUIRED: it rides the shutdown announcement's immediate
cause."
  (let ((message "UpdateShutdownScheduleNow"))
    (list (cons 'reason (zettel-workspace-wire-encode-update-shutdown-schedule-now-reason
                         (zettel-workspace-wire-verbs--require message "reason"
                                                          (plist-get value :reason)))))))

(defun zettel-workspace-wire-encode-update-shutdown-schedule-request-schedule (value)
  "Encode UpdateShutdownScheduleRequest's `schedule' action arm from VALUE."
  (zettel-workspace-wire-encode-update-shutdown-schedule-schedule value))

(defun zettel-workspace-wire-encode-update-shutdown-schedule-request-cancel (value)
  "Encode UpdateShutdownScheduleRequest's `cancel' action arm from VALUE."
  (zettel-workspace-wire-encode-update-shutdown-schedule-cancel value))

(defun zettel-workspace-wire-encode-update-shutdown-schedule-request-now (value)
  "Encode UpdateShutdownScheduleRequest's `now' action arm from VALUE."
  (zettel-workspace-wire-encode-update-shutdown-schedule-now value))

(defun zettel-workspace-wire-encode-update-shutdown-schedule-request (request)
  "Encode UpdateShutdownScheduleRequest from plist REQUEST (:action ONEOF)."
  (list (zettel-workspace-wire-verbs--encode-oneof
         "UpdateShutdownScheduleRequest" "action" (plist-get request :action)
         (list (list :schedule 'schedule
                     #'zettel-workspace-wire-encode-update-shutdown-schedule-request-schedule)
               (list :cancel 'cancel
                     #'zettel-workspace-wire-encode-update-shutdown-schedule-request-cancel)
               (list :now 'now
                     #'zettel-workspace-wire-encode-update-shutdown-schedule-request-now)))))

(defun zettel-workspace-wire-decode-update-shutdown-schedule-success (json)
  "Decode UpdateShutdownScheduleSuccess from JSON.  Empty: the action is armed."
  (zettel-workspace-wire-verbs--decode-empty "UpdateShutdownScheduleSuccess" json))

(defun zettel-workspace-wire-decode-update-shutdown-schedule-nothing-scheduled (json)
  "Decode UpdateShutdownScheduleNothingScheduled from JSON.  Empty: Nothing is
scheduled to cancel."
  (zettel-workspace-wire-verbs--decode-empty "UpdateShutdownScheduleNothingScheduled" json))

(defun zettel-workspace-wire-decode-update-shutdown-schedule-error-nothing-scheduled (json)
  "Decode UpdateShutdownScheduleError's `nothing_scheduled' cause arm from
JSON."
  (zettel-workspace-wire-decode-update-shutdown-schedule-nothing-scheduled json))

(defun zettel-workspace-wire-decode-update-shutdown-schedule-error (json)
  "Decode UpdateShutdownScheduleError from JSON into (:cause (:arm ARM :value
V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "UpdateShutdownScheduleError"))
    (zettel-workspace-wire-verbs--check-keys message json '(nothingScheduled))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'nothingScheduled :nothing-scheduled #'zettel-workspace-wire-decode-update-shutdown-schedule-error-nothing-scheduled))))))

(defun zettel-workspace-wire-decode-update-shutdown-schedule-response-success (json)
  "Decode UpdateShutdownScheduleResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-update-shutdown-schedule-success json))

(defun zettel-workspace-wire-decode-update-shutdown-schedule-response-error (json)
  "Decode UpdateShutdownScheduleResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-update-shutdown-schedule-error json))

(defun zettel-workspace-wire-decode-update-shutdown-schedule-response (json)
  "Decode UpdateShutdownScheduleResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "UpdateShutdownScheduleResponse" json
   #'zettel-workspace-wire-decode-update-shutdown-schedule-response-success
   #'zettel-workspace-wire-decode-update-shutdown-schedule-response-error))


;;;; ---- UpdatePersistentWifiMode ---------------------------------------

(defun zettel-workspace-wire-verbs--decode-scalar-fields (message json fields)
  "Decode MESSAGE out of JSON as a message whose every field is a scalar.
FIELDS is a list of (WIRE-SYMBOL KEYWORD [TYPE]), TYPE being :double for a
double, :bool for a bool (t or nil, protojson omitting a false one) and
absent for a string.  Returns a plist of KEYWORD to the decoded value,
after refusing any key not among FIELDS."
  (zettel-workspace-wire-verbs--check-keys message json (mapcar #'car fields))
  (let (out)
    (dolist (field fields)
      (setq out (plist-put out (nth 1 field)
                           (pcase (nth 2 field)
                             ('nil (zettel-workspace-wire-verbs--decode-string message (nth 0 field) json))
                             (:double (zettel-workspace-wire--decode-double message (nth 0 field) json))
                             (:bool (zettel-workspace-wire--decode-bool message (nth 0 field) json))
                             (type (error "zettel-workspace-wire-verbs: field type %S is not decoded" type))))))
    out))

(defun zettel-workspace-wire-decode-persistent-wifi-joined (json)
  "Decode PersistentWifiJoined from JSON into (:network-name NAME).
NAME is nil when macOS withholds the network's name."
  (let ((object (zettel-workspace-wire--object "PersistentWifiJoined" json)))
    (zettel-workspace-wire--check-keys "PersistentWifiJoined" object '(networkName))
    (list :network-name (zettel-workspace-wire--decode-optional-string
                         "PersistentWifiJoined" 'networkName object))))

(defun zettel-workspace-wire-decode-persistent-wifi-not-joined (json)
  "Decode the empty PersistentWifiNotJoined from JSON."
  (zettel-workspace-wire-verbs--decode-empty "PersistentWifiNotJoined" json))

(defun zettel-workspace-wire-decode-persistent-wifi-mode-on (json)
  "Decode the empty PersistentWifiModeOn from JSON."
  (zettel-workspace-wire-verbs--decode-empty "PersistentWifiModeOn" json))

(defun zettel-workspace-wire-decode-persistent-wifi-mode-off (json)
  "Decode the empty PersistentWifiModeOff from JSON."
  (zettel-workspace-wire-verbs--decode-empty "PersistentWifiModeOff" json))

(defun zettel-workspace-wire-decode-persistent-wifi-lid-unwatched (json)
  "Decode PersistentWifiLidUnwatched from JSON into (:detail TEXT)."
  (zettel-workspace-wire-verbs--decode-scalar-fields "PersistentWifiLidUnwatched" json '((detail :detail))))

(defun zettel-workspace-wire-decode-persistent-wifi-frozen-app (json)
  "Decode PersistentWifiFrozenApp from JSON into (:name NAME :processes N)."
  (let* ((message "PersistentWifiFrozenApp")
         (object (zettel-workspace-wire--object message json)))
    (zettel-workspace-wire--check-keys "PersistentWifiFrozenApp" object '(name processes))
    (list :name (zettel-workspace-wire-verbs--decode-string message 'name object)
          :processes (zettel-workspace-wire--decode-uint32 message 'processes object))))

(defun zettel-workspace-wire-decode-persistent-wifi-quiet (json)
  "Decode PersistentWifiQuiet from JSON.
Returns (:frozen-apps APPS :display ONEOF): APPS is a list of
\(:name NAME :processes N), and ONEOF is (:arm :display-asleep :value nil)
or (:arm :display-awake :value (:detail TEXT))."
  (let* ((message "PersistentWifiQuiet")
         (object (zettel-workspace-wire--object message json)))
    (zettel-workspace-wire--check-keys "PersistentWifiQuiet" object '(frozenApps displayAsleep displayAwake))
    (list :frozen-apps (zettel-workspace-wire--decode-repeated
                        message 'frozenApps object #'zettel-workspace-wire-decode-persistent-wifi-frozen-app)
          :display (zettel-workspace-wire--decode-oneof
                    message 'display object
                    `((displayAsleep :display-asleep
                                     ,(zettel-workspace-wire-verbs--empty-arm
                                       "PersistentWifiQuietDisplayAsleep"))
                      (displayAwake :display-awake
                                    (lambda (v) (zettel-workspace-wire-verbs--decode-scalar-fields
                                                 "PersistentWifiQuietDisplayAwake" v '((detail :detail))))))))))

(defconst zettel-workspace-wire-persistent-wifi-lid-arms
  '((lidOpen :lid-open nil)
    (lidClosed :lid-closed nil)
    (noLid :no-lid nil)
    (lidUnwatched :lid-unwatched ((detail :detail))))
  "PersistentWifiState's lid arms: (WIRE KEYWORD FIELDS).")

(defconst zettel-workspace-wire-persistent-wifi-state-fields
  (append '(joined notJoined on off quiet serviceUnreachable acHold onHotspot)
          (mapcar #'car zettel-workspace-wire-persistent-wifi-lid-arms))
  "Every top-level protojson field of PersistentWifiState, oneof arms included.
The decoder refuses any other key, and a test pins this list against the
generated Go binding, so a field the proto gains fails the gate until the
decoder knows it.  `onHotspot' is known and unread: the editor shows nothing
of it, because the daemon's background work follows it, never the chip.")

(defun zettel-workspace-wire-decode-persistent-wifi-state (json)
  "Decode PersistentWifiState from JSON.
Returns (:wifi ONEOF :mode ONEOF :lid ONEOF :quiet QUIET
:service-unreachable UNREACHABLE :ac-hold HOLD).  Each ONEOF is
\(:arm ARM :value V), or nil when the daemon could not read that fact (for
the lid: has not heard it yet) -- the facts are independent, and an
unassigned one is the daemon saying it does not know, never a contract
breach.  QUIET is `zettel-workspace-wire-decode-persistent-wifi-quiet''s plist
while the lid-closed quiet state stands, else nil.  UNREACHABLE is
\(:detail TEXT) while the daemon cannot reach the persistent-wifi service
\(from its start until the service first answers, and whenever the watch
ends), and every other fact is then unset; else nil.  HOLD is
\(:stored-on BOOL) while AC power holds the mode on, and then :mode is :on
because of it, BOOL being the user's stored choice, which applies again on
battery; else nil.  Shared by the WatchDaemon push and
UpdatePersistentWifiMode's success."
  (let ((message "PersistentWifiState")
        (object (zettel-workspace-wire--object "PersistentWifiState" json)))
    (zettel-workspace-wire--check-keys message object zettel-workspace-wire-persistent-wifi-state-fields)
    (zettel-workspace-wire--decoded
     message
     (list :wifi (zettel-workspace-wire--decode-oneof
                  message 'wifi object
                  '((joined :joined zettel-workspace-wire-decode-persistent-wifi-joined)
                    (notJoined :not-joined zettel-workspace-wire-decode-persistent-wifi-not-joined))
                  t)
           :mode (zettel-workspace-wire--decode-oneof
                  message 'mode object
                  '((on :on zettel-workspace-wire-decode-persistent-wifi-mode-on)
                    (off :off zettel-workspace-wire-decode-persistent-wifi-mode-off))
                  t)
           :lid (zettel-workspace-wire--decode-oneof
                 message 'lid object
                 (mapcar (lambda (arm)
                           (list (nth 0 arm) (nth 1 arm)
                                 (lambda (value)
                                   (zettel-workspace-wire-verbs--decode-scalar-fields
                                    (format "%s.%s" message (nth 0 arm)) value (nth 2 arm)))))
                         zettel-workspace-wire-persistent-wifi-lid-arms)
                 t)
           :quiet (zettel-workspace-wire--decode-optional-message
                   message 'quiet object #'zettel-workspace-wire-decode-persistent-wifi-quiet)
           :service-unreachable
           (zettel-workspace-wire--decode-optional-message
            message 'serviceUnreachable object
            (lambda (value)
              (zettel-workspace-wire-verbs--decode-scalar-fields
               (format "%s.serviceUnreachable" message) value '((detail :detail)))))
           :ac-hold
           (zettel-workspace-wire--decode-optional-message
            message 'acHold object
            (lambda (value)
              (zettel-workspace-wire-verbs--decode-scalar-fields
               (format "%s.acHold" message) value '((storedOn :stored-on :bool)))))))))

(defun zettel-workspace-wire-encode-update-persistent-wifi-mode-request (request)
  "Encode UpdatePersistentWifiModeRequest from plist REQUEST (:action ONEOF).
ONEOF is `(:arm :on)', `(:arm :off)' or `(:arm :toggle)'; every arm is
empty, so the arm is the whole action."
  (list (zettel-workspace-wire-verbs--encode-oneof
         "UpdatePersistentWifiModeRequest" "action" (plist-get request :action)
         (list (list :on 'on #'ignore)
               (list :off 'off #'ignore)
               (list :toggle 'toggle #'ignore)))))

(defconst zettel-workspace-wire-persistent-wifi-display-arms
  '((slept :slept nil)
    (woke :woke nil)
    (failed :failed ((detail :detail)))
    (unchanged :unchanged nil))
  "UpdatePersistentWifiModeDisplay's outcome arms: (WIRE KEYWORD FIELDS).")

(defconst zettel-workspace-wire-persistent-wifi-energy-mode-arms
  '((lowPower :low-power nil)
    (highPowerHeld :high-power-held nil)
    (restored :restored ((powerMode :power-mode)))
    (unchanged :unchanged nil)
    (failed :failed ((detail :detail))))
  "UpdatePersistentWifiModeEnergyMode's outcome arms: (WIRE KEYWORD FIELDS).")

(defconst zettel-workspace-wire-persistent-wifi-error-arms
  '((powerSettingsRefused :power-settings-refused ((detail :detail)))
    (modeUnreadable :mode-unreadable ((detail :detail)))
    (choiceUnkept :choice-unkept ((detail :detail))))
  "UpdatePersistentWifiModeError's cause arms: (WIRE KEYWORD FIELDS).")

(defun zettel-workspace-wire-verbs--decode-scalar-arms (message field json arms)
  "Decode MESSAGE's required oneof FIELD from JSON over scalar-only ARMS.
ARMS is a list of (WIRE KEYWORD FIELDS) as in
`zettel-workspace-wire-persistent-wifi-display-arms'; each arm decodes with
`zettel-workspace-wire-verbs--decode-scalar-fields' named WIRE."
  (zettel-workspace-wire-verbs--check-keys message json (mapcar #'car arms))
  (zettel-workspace-wire-verbs--decode-oneof
   message field json
   (mapcar (lambda (arm)
             (let ((fields (nth 2 arm))
                   (arm-name (format "%s.%s" message (nth 0 arm))))
               (list (nth 0 arm) (nth 1 arm)
                     (lambda (value)
                       (zettel-workspace-wire-verbs--decode-scalar-fields arm-name value fields)))))
           arms)))

(defun zettel-workspace-wire-verbs--decode-step-outcome (message field json step arms)
  "Decode MESSAGE's required step FIELD from JSON.
The step is a STEP message whose required `outcome' oneof is over the
scalar-only ARMS, as in `zettel-workspace-wire-persistent-wifi-display-arms'."
  (zettel-workspace-wire--decode-message
   message field json
   (lambda (value)
     (zettel-workspace-wire-verbs--decode-scalar-arms step "outcome" value arms))))

(defun zettel-workspace-wire-decode-update-persistent-wifi-mode-success (json)
  "Decode UpdatePersistentWifiModeSuccess from JSON.
Returns (:state STATE :energy-mode ONEOF :display ONEOF): the standing
re-read after the change, and how the energy mode and display steps went.
The change touches no network, so it carries no hotspot step."
  (let ((message "UpdatePersistentWifiModeSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(state energyMode display))
    ;; Presence, not value: protojson spells a message with nothing set as
    ;; `{}', which parses to nil, and a standing with both facts unread is
    ;; exactly that.
    (list :state (zettel-workspace-wire--decode-message
                  message 'state json #'zettel-workspace-wire-decode-persistent-wifi-state)
          :energy-mode (zettel-workspace-wire-verbs--decode-step-outcome
                        message 'energyMode json "UpdatePersistentWifiModeEnergyMode"
                        zettel-workspace-wire-persistent-wifi-energy-mode-arms)
          :display (zettel-workspace-wire-verbs--decode-step-outcome
                    message 'display json "UpdatePersistentWifiModeDisplay"
                    zettel-workspace-wire-persistent-wifi-display-arms))))

(defun zettel-workspace-wire-decode-update-persistent-wifi-mode-error (json)
  "Decode UpdatePersistentWifiModeError from JSON into (:cause ONEOF)."
  (list :cause (zettel-workspace-wire-verbs--decode-scalar-arms
                "UpdatePersistentWifiModeError" "cause" json
                zettel-workspace-wire-persistent-wifi-error-arms)))

(defun zettel-workspace-wire-decode-update-persistent-wifi-mode-response (json)
  "Decode UpdatePersistentWifiModeResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "UpdatePersistentWifiModeResponse" json
   #'zettel-workspace-wire-decode-update-persistent-wifi-mode-success
   #'zettel-workspace-wire-decode-update-persistent-wifi-mode-error))

;;;; ---- UpdateRemoteControlMode ----------------------------------------
;;
;; Turn a workspace's remote control (its session reachable from claude.ai
;; through the vendor's Remote Control bridge) on, off or over.  See
;; endpoint_update_remote_control_mode.proto.

(defun zettel-workspace-wire-encode-update-remote-control-mode-request (request)
  "Encode UpdateRemoteControlModeRequest from plist REQUEST.
REQUEST is (:workspace REF :action ONEOF), ONEOF `(:arm :on)', `(:arm
:off)' or `(:arm :toggle)'; every arm is empty, so the arm is the whole
action.  Both are required: an unset one is refused before anything is
sent."
  (let ((message "UpdateRemoteControlModeRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-workspace-ref
                 (zettel-workspace-wire-verbs--require message "workspace"
                                                  (plist-get request :workspace))))
          (zettel-workspace-wire-verbs--encode-oneof
           message "action" (plist-get request :action)
           (list (list :on 'on #'ignore)
                 (list :off 'off #'ignore)
                 (list :toggle 'toggle #'ignore))))))

(defun zettel-workspace-wire-decode-update-remote-control-mode-success (json)
  "Decode UpdateRemoteControlModeSuccess from JSON into (:on BOOL).
BOOL is the mode the request left, t for on and nil for off: protojson
omits a false bool, so `{}' is a success that left the mode off."
  (let ((message "UpdateRemoteControlModeSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(on))
    (list :on (zettel-workspace-wire--decode-bool message 'on json))))

(defun zettel-workspace-wire-decode-update-remote-control-mode-error (json)
  "Decode UpdateRemoteControlModeError from JSON into (:cause ONEOF).
THE ARM IS THE REFUSAL: the four cross-cutting ownership arms, and
`vendor_refused' carrying the vendor's `:detail' -- the mode is recorded
as asked even then."
  (let ((message "UpdateRemoteControlModeError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted vendorRefused))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (append (zettel-workspace-wire-verbs--handover-arms "UpdateRemoteControlMode")
                   (list (list 'vendorRefused :vendor-refused
                               (lambda (value)
                                 (zettel-workspace-wire-verbs--decode-detail
                                  "UpdateRemoteControlModeVendorRefused" value)))))))))

(defun zettel-workspace-wire-decode-update-remote-control-mode-response (json)
  "Decode UpdateRemoteControlModeResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "UpdateRemoteControlModeResponse" json
   #'zettel-workspace-wire-decode-update-remote-control-mode-success
   #'zettel-workspace-wire-decode-update-remote-control-mode-error))


;;;; ---- Deploy -------------------------------------------------------

(defun zettel-workspace-wire-encode-deploy-request (request)
  "Encode DeployRequest from plist REQUEST (:force BOOL).
FORCED is spelled explicitly either way: an unforced deploy ends no turn,
and a forced one does not wait for in-flight work."
  (list (cons 'force (zettel-workspace-wire-verbs--encode-bool (plist-get request :force)))))

(defconst zettel-workspace-wire-deploy-components
  '(("DEPLOY_COMPONENT_DAEMON" . :daemon)
    ("DEPLOY_COMPONENT_SHIM" . :shim)
    ("DEPLOY_COMPONENT_WEBAPP" . :webapp)
    ("DEPLOY_COMPONENT_STORE" . :store)
    ("DEPLOY_COMPONENT_SIDECAR" . :sidecar)
    ("DEPLOY_COMPONENT_ELISP" . :elisp)
    ("DEPLOY_COMPONENT_LEARN" . :learn)
    ("DEPLOY_COMPONENT_TESTS" . :tests)
    ("DEPLOY_COMPONENT_LAUNCHER" . :launcher)
    ("DEPLOY_COMPONENT_PERSISTENT_WIFI" . :persistent-wifi)
    ("DEPLOY_COMPONENT_WATCHER" . :watcher)
    ("DEPLOY_COMPONENT_LOGIN" . :login)
    ("DEPLOY_COMPONENT_CHESSBOARD" . :chessboard)
    ("DEPLOY_COMPONENT_NEWS_DIGEST" . :news-digest)
    ("DEPLOY_COMPONENT_RESOURCES" . :resources))
  "The DeployComponent vocabulary, wire name to keyword.
UNSPECIFIED is deliberately ABSENT: it is never sent, and an outcome
carrying it is malformed.")

(defun zettel-workspace-wire-decode-deploy-component (message field json)
  "Decode MESSAGE's REQUIRED DeployComponent FIELD out of JSON as a keyword.
Absent (protojson's spelling of UNSPECIFIED), UNSPECIFIED itself and an
unknown name are all contract breaches."
  (let* ((raw (zettel-workspace-wire-verbs--decode-string message field json))
         (keyword (cdr (assoc raw zettel-workspace-wire-deploy-components))))
    (cond
     ((member raw '("" "DEPLOY_COMPONENT_UNSPECIFIED"))
      (zettel-workspace-wire-verbs--fail message (symbol-name field) "required field is unset"))
     ((null keyword)
      (zettel-workspace-wire-verbs--fail message (symbol-name field)
                                   (format "unknown enum value %S" raw)))
     (t keyword))))

(defun zettel-workspace-wire-decode-deploy-up-to-date (json)
  "Decode DeployUpToDate from JSON.  Empty: presence is the fact."
  (zettel-workspace-wire-verbs--decode-empty "DeployUpToDate" json))

(defun zettel-workspace-wire-decode-deploy-service-restarted (json)
  "Decode DeployServiceRestarted from JSON.  Empty: presence is the fact."
  (zettel-workspace-wire-verbs--decode-empty "DeployServiceRestarted" json))

(defun zettel-workspace-wire-decode-deploy-handing-over (json)
  "Decode DeployHandingOver from JSON into (:workspaces N :busy N :forced B)."
  (let ((message "DeployHandingOver"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspaces busy forced))
    (list :workspaces (zettel-workspace-wire--decode-uint32 message 'workspaces json)
          :busy (zettel-workspace-wire--decode-uint32 message 'busy json)
          :forced (zettel-workspace-wire--decode-bool message 'forced json))))

(defun zettel-workspace-wire-decode-deploy-restarting (json)
  "Decode DeployRestarting from JSON.
Returns (:running-state-layout N :fresh-state-layout N :workspaces N
:busy N :forced B): a stop-then-start restart because the fresh build
writes a different state layout than the running one."
  (let ((message "DeployRestarting"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(runningStateLayout freshStateLayout workspaces busy forced))
    (list :running-state-layout (zettel-workspace-wire--decode-uint32 message 'runningStateLayout json)
          :fresh-state-layout (zettel-workspace-wire--decode-uint32 message 'freshStateLayout json)
          :workspaces (zettel-workspace-wire--decode-uint32 message 'workspaces json)
          :busy (zettel-workspace-wire--decode-uint32 message 'busy json)
          :forced (zettel-workspace-wire--decode-bool message 'forced json))))

(defun zettel-workspace-wire-decode-deploy-bounced-now (json)
  "Decode DeployBouncedNow from JSON into (:forced B)."
  (let ((message "DeployBouncedNow"))
    (zettel-workspace-wire-verbs--check-keys message json '(forced))
    (list :forced (zettel-workspace-wire--decode-bool message 'forced json))))

(defun zettel-workspace-wire-decode-deploy-bounce-registered (json)
  "Decode DeployBounceRegistered from JSON.
Returns (:turn-in-flight B :detached-work N)."
  (let ((message "DeployBounceRegistered"))
    (zettel-workspace-wire-verbs--check-keys message json '(turnInFlight detachedWork))
    (list :turn-in-flight (zettel-workspace-wire--decode-bool message 'turnInFlight json)
          :detached-work (zettel-workspace-wire--decode-uint32 message 'detachedWork json))))

(defun zettel-workspace-wire-decode-deploy-shim-bounce-bounced-now (json)
  "Decode DeployShimBounce's `bounced_now' when arm from JSON."
  (zettel-workspace-wire-decode-deploy-bounced-now json))

(defun zettel-workspace-wire-decode-deploy-shim-bounce-registered (json)
  "Decode DeployShimBounce's `registered' when arm from JSON."
  (zettel-workspace-wire-decode-deploy-bounce-registered json))

(defun zettel-workspace-wire-decode-deploy-shim-bounce (json)
  "Decode DeployShimBounce from JSON.
Returns (:workspace ID :when (:arm ARM :value V)).  The workspace is
REQUIRED, and THE ARM IS WHEN, so an unset one is a breach."
  (let ((message "DeployShimBounce"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace bouncedNow registered))
    (list :workspace (zettel-workspace-wire-verbs--decode-required-string message 'workspace json)
          :when (zettel-workspace-wire-verbs--decode-oneof
                 message "when" json
                 (list (list 'bouncedNow :bounced-now
                             #'zettel-workspace-wire-decode-deploy-shim-bounce-bounced-now)
                       (list 'registered :registered
                             #'zettel-workspace-wire-decode-deploy-shim-bounce-registered))))))

(defun zettel-workspace-wire-decode-deploy-shim-bounces-bounces (json)
  "Decode DeployShimBounces' `bounces' element from JSON."
  (zettel-workspace-wire-decode-deploy-shim-bounce json))

(defun zettel-workspace-wire-decode-deploy-shim-bounces (json)
  "Decode DeployShimBounces from JSON into (:bounces LIST)."
  (let ((message "DeployShimBounces"))
    (zettel-workspace-wire-verbs--check-keys message json '(bounces))
    (list :bounces (zettel-workspace-wire-verbs--decode-repeated
                    message 'bounces json
                    #'zettel-workspace-wire-decode-deploy-shim-bounces-bounces))))

(defun zettel-workspace-wire-decode-deploy-reload-pushed (json)
  "Decode DeployReloadPushed from JSON into (:recipients N)."
  (let ((message "DeployReloadPushed"))
    (zettel-workspace-wire-verbs--check-keys message json '(recipients))
    (list :recipients (zettel-workspace-wire--decode-uint32 message 'recipients json))))

(defun zettel-workspace-wire-decode-deploy-deferred-to-successor (json)
  "Decode DeployDeferredToSuccessor from JSON.  Empty: presence is the fact."
  (zettel-workspace-wire-verbs--decode-empty "DeployDeferredToSuccessor" json))

(defun zettel-workspace-wire-decode-deploy-component-outcome-up-to-date (json)
  "Decode DeployComponentOutcome's `up_to_date' arm from JSON."
  (zettel-workspace-wire-decode-deploy-up-to-date json))

(defun zettel-workspace-wire-decode-deploy-component-outcome-restarted (json)
  "Decode DeployComponentOutcome's `restarted' arm from JSON."
  (zettel-workspace-wire-decode-deploy-service-restarted json))

(defun zettel-workspace-wire-decode-deploy-component-outcome-handing-over (json)
  "Decode DeployComponentOutcome's `handing_over' arm from JSON."
  (zettel-workspace-wire-decode-deploy-handing-over json))

(defun zettel-workspace-wire-decode-deploy-component-outcome-restarting (json)
  "Decode DeployComponentOutcome's `restarting' arm from JSON."
  (zettel-workspace-wire-decode-deploy-restarting json))

(defun zettel-workspace-wire-decode-deploy-component-outcome-shims (json)
  "Decode DeployComponentOutcome's `shims' arm from JSON."
  (zettel-workspace-wire-decode-deploy-shim-bounces json))

(defun zettel-workspace-wire-decode-deploy-component-outcome-reload-pushed (json)
  "Decode DeployComponentOutcome's `reload_pushed' arm from JSON."
  (zettel-workspace-wire-decode-deploy-reload-pushed json))

(defun zettel-workspace-wire-decode-deploy-component-outcome-deferred-to-successor (json)
  "Decode DeployComponentOutcome's `deferred_to_successor' arm from JSON."
  (zettel-workspace-wire-decode-deploy-deferred-to-successor json))

(defun zettel-workspace-wire-decode-deploy-component-outcome (json)
  "Decode DeployComponentOutcome from JSON.
Returns (:component KEYWORD :build HASH :outcome (:arm ARM :value V)).  The
component and the build are REQUIRED, and THE ARM IS THE DECISION, so an
unset one is a contract breach."
  (let ((message "DeployComponentOutcome"))
    (zettel-workspace-wire-verbs--check-keys
     message json
     '(component build upToDate restarted handingOver shims reloadPushed deferredToSuccessor
       restarting))
    (list :component (zettel-workspace-wire-decode-deploy-component message 'component json)
          :build (zettel-workspace-wire-verbs--decode-required-string message 'build json)
          :outcome
          (zettel-workspace-wire-verbs--decode-oneof
           message "outcome" json
           (list (list 'upToDate :up-to-date
                       #'zettel-workspace-wire-decode-deploy-component-outcome-up-to-date)
                 (list 'restarted :restarted
                       #'zettel-workspace-wire-decode-deploy-component-outcome-restarted)
                 (list 'handingOver :handing-over
                       #'zettel-workspace-wire-decode-deploy-component-outcome-handing-over)
                 (list 'shims :shims
                       #'zettel-workspace-wire-decode-deploy-component-outcome-shims)
                 (list 'reloadPushed :reload-pushed
                       #'zettel-workspace-wire-decode-deploy-component-outcome-reload-pushed)
                 (list 'deferredToSuccessor :deferred-to-successor
                       #'zettel-workspace-wire-decode-deploy-component-outcome-deferred-to-successor)
                 (list 'restarting :restarting
                       #'zettel-workspace-wire-decode-deploy-component-outcome-restarting))))))

(defun zettel-workspace-wire-decode-deploy-success-components (json)
  "Decode DeploySuccess' `components' element from JSON."
  (zettel-workspace-wire-decode-deploy-component-outcome json))

(defun zettel-workspace-wire-decode-deploy-success (json)
  "Decode DeploySuccess from JSON into (:components LIST), in build order."
  (let ((message "DeploySuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(components))
    (list :components (zettel-workspace-wire-verbs--decode-repeated
                       message 'components json
                       #'zettel-workspace-wire-decode-deploy-success-components))))

(defun zettel-workspace-wire-decode-deploy-build-failed (json)
  "Decode DeployBuildFailed from JSON into (:step S :detail D :log L).
The step and the detail are REQUIRED; the log path may be empty."
  (let ((message "DeployBuildFailed"))
    (zettel-workspace-wire-verbs--check-keys message json '(step detail log))
    (list :step (zettel-workspace-wire-verbs--decode-required-string message 'step json)
          :detail (zettel-workspace-wire-verbs--decode-required-string message 'detail json)
          :log (zettel-workspace-wire-verbs--decode-string message 'log json))))

(defun zettel-workspace-wire-decode-deploy-already-deploying (json)
  "Decode DeployAlreadyDeploying from JSON.  Empty: a deploy is running."
  (zettel-workspace-wire-verbs--decode-empty "DeployAlreadyDeploying" json))

(defun zettel-workspace-wire-decode-deploy-already-rolling-out (json)
  "Decode DeployAlreadyRollingOut from JSON into (:waiting-on IDS)."
  (let ((message "DeployAlreadyRollingOut"))
    (zettel-workspace-wire-verbs--check-keys message json '(waitingOn))
    (list :waiting-on
          (zettel-workspace-wire-verbs--decode-repeated-string message 'waitingOn json))))

(defun zettel-workspace-wire-decode-deploy-joining (json)
  "Decode DeployJoining from JSON.  Empty: the daemon is a joining successor."
  (zettel-workspace-wire-verbs--decode-empty "DeployJoining" json))

(defun zettel-workspace-wire-decode-deploy-service-restart-failed (json)
  "Decode DeployServiceRestartFailed from JSON into (:component K :detail D).
Both are REQUIRED."
  (let ((message "DeployServiceRestartFailed"))
    (zettel-workspace-wire-verbs--check-keys message json '(component detail))
    (list :component (zettel-workspace-wire-decode-deploy-component message 'component json)
          :detail (zettel-workspace-wire-verbs--decode-required-string message 'detail json))))

(defun zettel-workspace-wire-decode-deploy-install-failed (json)
  "Decode DeployInstallFailed from JSON into (:component K :detail D).
Both are REQUIRED."
  (let ((message "DeployInstallFailed"))
    (zettel-workspace-wire-verbs--check-keys message json '(component detail))
    (list :component (zettel-workspace-wire-decode-deploy-component message 'component json)
          :detail (zettel-workspace-wire-verbs--decode-required-string message 'detail json))))

(defun zettel-workspace-wire-decode-deploy-error-build-failed (json)
  "Decode DeployError's `build_failed' cause arm from JSON."
  (zettel-workspace-wire-decode-deploy-build-failed json))

(defun zettel-workspace-wire-decode-deploy-error-already-deploying (json)
  "Decode DeployError's `already_deploying' cause arm from JSON."
  (zettel-workspace-wire-decode-deploy-already-deploying json))

(defun zettel-workspace-wire-decode-deploy-error-already-rolling-out (json)
  "Decode DeployError's `already_rolling_out' cause arm from JSON."
  (zettel-workspace-wire-decode-deploy-already-rolling-out json))

(defun zettel-workspace-wire-decode-deploy-error-joining (json)
  "Decode DeployError's `joining' cause arm from JSON."
  (zettel-workspace-wire-decode-deploy-joining json))

(defun zettel-workspace-wire-decode-deploy-error-service-restart-failed (json)
  "Decode DeployError's `service_restart_failed' cause arm from JSON."
  (zettel-workspace-wire-decode-deploy-service-restart-failed json))

(defun zettel-workspace-wire-decode-deploy-error-install-failed (json)
  "Decode DeployError's `install_failed' cause arm from JSON."
  (zettel-workspace-wire-decode-deploy-install-failed json))

(defun zettel-workspace-wire-decode-deploy-error (json)
  "Decode DeployError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "DeployError"))
    (zettel-workspace-wire-verbs--check-keys
     message json
     '(buildFailed alreadyDeploying alreadyRollingOut joining serviceRestartFailed installFailed))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'buildFailed :build-failed
                       #'zettel-workspace-wire-decode-deploy-error-build-failed)
                 (list 'alreadyDeploying :already-deploying
                       #'zettel-workspace-wire-decode-deploy-error-already-deploying)
                 (list 'alreadyRollingOut :already-rolling-out
                       #'zettel-workspace-wire-decode-deploy-error-already-rolling-out)
                 (list 'joining :joining
                       #'zettel-workspace-wire-decode-deploy-error-joining)
                 (list 'serviceRestartFailed :service-restart-failed
                       #'zettel-workspace-wire-decode-deploy-error-service-restart-failed)
                 (list 'installFailed :install-failed
                       #'zettel-workspace-wire-decode-deploy-error-install-failed))))))

(defun zettel-workspace-wire-decode-deploy-response-success (json)
  "Decode DeployResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-deploy-success json))

(defun zettel-workspace-wire-decode-deploy-response-error (json)
  "Decode DeployResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-deploy-error json))

(defun zettel-workspace-wire-decode-deploy-response (json)
  "Decode DeployResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "DeployResponse" json
   #'zettel-workspace-wire-decode-deploy-response-success
   #'zettel-workspace-wire-decode-deploy-response-error))


;;;; ---- UpdateMergeQueue -----------------------------------------------

(defun zettel-workspace-wire-encode-update-merge-queue-pause-repository (ref)
  "Encode UpdateMergeQueuePause's `repository' use site from REF."
  (zettel-workspace-wire-encode-repository-ref ref))

(defun zettel-workspace-wire-encode-update-merge-queue-pause (value)
  "Encode UpdateMergeQueuePause from plist VALUE (:repository REF).
`repository' is OPTIONAL and its ABSENCE IS THE DAEMON-WIDE SWITCH: unset
means every repository that has a queue, so an absent ref is omitted from
the encoding rather than sent as an empty one."
  (let ((ref (plist-get value :repository)))
    (when ref
      (list (cons 'repository
                  (zettel-workspace-wire-encode-update-merge-queue-pause-repository ref))))))

(defun zettel-workspace-wire-encode-update-merge-queue-resume-repository (ref)
  "Encode UpdateMergeQueueResume's `repository' use site from REF."
  (zettel-workspace-wire-encode-repository-ref ref))

(defun zettel-workspace-wire-encode-update-merge-queue-resume (value)
  "Encode UpdateMergeQueueResume from plist VALUE (:repository REF).
`repository' is OPTIONAL and its absence is the daemon-wide switch, the
same as on the pause arm."
  (let ((ref (plist-get value :repository)))
    (when ref
      (list (cons 'repository
                  (zettel-workspace-wire-encode-update-merge-queue-resume-repository ref))))))

(defun zettel-workspace-wire-encode-update-merge-queue-evict-workspace (ref)
  "Encode UpdateMergeQueueEvict's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-verbs--encode-merge-queue-workspace-arm (message value encode-ref)
  "Encode MESSAGE, an UpdateMergeQueue arm naming one workspace, from plist
VALUE (:workspace REF), with ENCODE-REF its use site.  The workspace is
required: an arm without one is incomplete and errors before send."
  (list (cons 'workspace
              (funcall encode-ref
                       (zettel-workspace-wire-verbs--require message "workspace"
                                                        (plist-get value :workspace))))))

(defun zettel-workspace-wire-encode-update-merge-queue-evict (value)
  "Encode UpdateMergeQueueEvict from plist VALUE (:workspace REF)."
  (zettel-workspace-wire-verbs--encode-merge-queue-workspace-arm
   "UpdateMergeQueueEvict" value #'zettel-workspace-wire-encode-update-merge-queue-evict-workspace))

(defun zettel-workspace-wire-encode-update-merge-queue-move-up-workspace (ref)
  "Encode UpdateMergeQueueMoveUp's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-update-merge-queue-move-up (value)
  "Encode UpdateMergeQueueMoveUp from plist VALUE (:workspace REF)."
  (zettel-workspace-wire-verbs--encode-merge-queue-workspace-arm
   "UpdateMergeQueueMoveUp" value #'zettel-workspace-wire-encode-update-merge-queue-move-up-workspace))

(defun zettel-workspace-wire-encode-update-merge-queue-move-down-workspace (ref)
  "Encode UpdateMergeQueueMoveDown's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-update-merge-queue-move-down (value)
  "Encode UpdateMergeQueueMoveDown from plist VALUE (:workspace REF)."
  (zettel-workspace-wire-verbs--encode-merge-queue-workspace-arm
   "UpdateMergeQueueMoveDown" value #'zettel-workspace-wire-encode-update-merge-queue-move-down-workspace))

(defun zettel-workspace-wire-encode-update-merge-queue-move-to-workspace (ref)
  "Encode UpdateMergeQueueMoveTo's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-update-merge-queue-move-to-anchor (ref)
  "Encode UpdateMergeQueueMoveTo's `place' anchor use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-update-merge-queue-move-to (value)
  "Encode UpdateMergeQueueMoveTo from plist VALUE.
VALUE is (:workspace REF :place (:arm ARM :value ANCHOR)), ARM `:ahead-of'
or `:behind': the waiting merge to move, and the waiting merge it goes
directly ahead of or behind.  Both are required."
  (append
   (zettel-workspace-wire-verbs--encode-merge-queue-workspace-arm
    "UpdateMergeQueueMoveTo" value #'zettel-workspace-wire-encode-update-merge-queue-move-to-workspace)
   (list (zettel-workspace-wire-verbs--encode-oneof
          "UpdateMergeQueueMoveTo" "place" (plist-get value :place)
          (list (list :ahead-of 'aheadOf #'zettel-workspace-wire-encode-update-merge-queue-move-to-anchor)
                (list :behind 'behind #'zettel-workspace-wire-encode-update-merge-queue-move-to-anchor))))))

(defun zettel-workspace-wire-encode-update-merge-queue-request-pause (value)
  "Encode UpdateMergeQueueRequest's `pause' action arm from VALUE."
  (zettel-workspace-wire-encode-update-merge-queue-pause value))

(defun zettel-workspace-wire-encode-update-merge-queue-request-resume (value)
  "Encode UpdateMergeQueueRequest's `resume' action arm from VALUE."
  (zettel-workspace-wire-encode-update-merge-queue-resume value))

(defun zettel-workspace-wire-encode-update-merge-queue-request-evict (value)
  "Encode UpdateMergeQueueRequest's `evict' action arm from VALUE."
  (zettel-workspace-wire-encode-update-merge-queue-evict value))

(defun zettel-workspace-wire-encode-update-merge-queue-request-move-up (value)
  "Encode UpdateMergeQueueRequest's `move_up' action arm from VALUE."
  (zettel-workspace-wire-encode-update-merge-queue-move-up value))

(defun zettel-workspace-wire-encode-update-merge-queue-request-move-down (value)
  "Encode UpdateMergeQueueRequest's `move_down' action arm from VALUE."
  (zettel-workspace-wire-encode-update-merge-queue-move-down value))

(defun zettel-workspace-wire-encode-update-merge-queue-request-move-to (value)
  "Encode UpdateMergeQueueRequest's `move_to' action arm from VALUE."
  (zettel-workspace-wire-encode-update-merge-queue-move-to value))

(defun zettel-workspace-wire-encode-update-merge-queue-request (request)
  "Encode UpdateMergeQueueRequest from plist REQUEST.
REQUEST is (:action ONEOF :requester REQUESTER), both required: every
queue action names who asked, so the daemon records it."
  (list (cons 'requester
              (zettel-workspace-wire-encode-workspace-requester
               (zettel-workspace-wire-verbs--require "UpdateMergeQueueRequest" "requester"
                                                (plist-get request :requester))))
        (zettel-workspace-wire-verbs--encode-oneof
         "UpdateMergeQueueRequest" "action" (plist-get request :action)
         (list (list :pause 'pause #'zettel-workspace-wire-encode-update-merge-queue-request-pause)
               (list :resume 'resume #'zettel-workspace-wire-encode-update-merge-queue-request-resume)
               (list :evict 'evict #'zettel-workspace-wire-encode-update-merge-queue-request-evict)
               (list :move-up 'moveUp #'zettel-workspace-wire-encode-update-merge-queue-request-move-up)
               (list :move-down 'moveDown #'zettel-workspace-wire-encode-update-merge-queue-request-move-down)
               (list :move-to 'moveTo #'zettel-workspace-wire-encode-update-merge-queue-request-move-to)))))

(defun zettel-workspace-wire-decode-update-merge-queue-success (json)
  "Decode UpdateMergeQueueSuccess from JSON, `(:roster-revision N)'.
N is the revision of a roster that carries the action."
  (zettel-workspace-wire--decode-roster-revision-success "UpdateMergeQueueSuccess" json))

(defun zettel-workspace-wire-decode-update-merge-queue-unknown-workspace (json)
  "Decode UpdateMergeQueueUnknownWorkspace from JSON.  Empty: The workspace id
is not in the daemon's registry."
  (zettel-workspace-wire-verbs--decode-empty "UpdateMergeQueueUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-update-merge-queue-workspace-ref-mismatch (json)
  "Decode UpdateMergeQueueWorkspaceRefMismatch from JSON into a plist
(`:registry-dir').
The echoed dir disagrees with the registry's dir for this id."
  (let ((message "UpdateMergeQueueWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string
                       message 'registryDir json))))

(defun zettel-workspace-wire-decode-update-merge-queue-transferring-away (json)
  "Decode UpdateMergeQueueTransferringAway from JSON into a plist (`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((message "UpdateMergeQueueTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string
                       message 'address json))))

(defun zettel-workspace-wire-decode-update-merge-queue-not-yet-adopted (json)
  "Decode UpdateMergeQueueNotYetAdopted from JSON into (:address A).
A joining daemon has not adopted this workspace yet; A is the daemon
serving it meanwhile, nil when none does."
  (zettel-workspace-wire-decode-not-yet-adopted "UpdateMergeQueueNotYetAdopted" json))

(defun zettel-workspace-wire-decode-update-merge-queue-already-paused (json)
  "Decode UpdateMergeQueueAlreadyPaused from JSON.  Empty: The queue is already
paused."
  (zettel-workspace-wire-verbs--decode-empty "UpdateMergeQueueAlreadyPaused" json))

(defun zettel-workspace-wire-decode-update-merge-queue-not-paused (json)
  "Decode UpdateMergeQueueNotPaused from JSON.  Empty: The queue is not paused."
  (zettel-workspace-wire-verbs--decode-empty "UpdateMergeQueueNotPaused" json))

(defun zettel-workspace-wire-decode-update-merge-queue-no-such-queued-merge (json)
  "Decode UpdateMergeQueueNoSuchQueuedMerge from JSON.  Empty: No queued merge
for that workspace."
  (zettel-workspace-wire-verbs--decode-empty "UpdateMergeQueueNoSuchQueuedMerge" json))

(defun zettel-workspace-wire-decode-update-merge-queue-unknown-repository (json)
  "Decode UpdateMergeQueueUnknownRepository from JSON.  Empty: `repository'
named a RepositoryRef the daemon's registry does not hold."
  (zettel-workspace-wire-verbs--decode-empty "UpdateMergeQueueUnknownRepository" json))

(defun zettel-workspace-wire-decode-update-merge-queue-not-merge-queue-lead (json)
  "Decode UpdateMergeQueueNotMergeQueueLead from JSON.  Empty: the deciding
workspace is no repository's merge queue lead."
  (zettel-workspace-wire-verbs--decode-empty "UpdateMergeQueueNotMergeQueueLead" json))

(defun zettel-workspace-wire-decode-update-merge-queue-no-deploy-check-owed (json)
  "Decode UpdateMergeQueueNoDeployCheckOwed from JSON.  Empty: the lead's
repository owes no deploy check."
  (zettel-workspace-wire-verbs--decode-empty "UpdateMergeQueueNoDeployCheckOwed" json))

(defun zettel-workspace-wire-decode-update-merge-queue-no-escalation-held (json)
  "Decode UpdateMergeQueueNoEscalationHeld from JSON.  Empty: no escalation
holds the repository's queue to release."
  (zettel-workspace-wire-verbs--decode-empty "UpdateMergeQueueNoEscalationHeld" json))

(defun zettel-workspace-wire-decode-update-merge-queue-no-repair-turn (json)
  "Decode UpdateMergeQueueNoRepairTurn from JSON.  Empty: the workspace runs
no repair turn of its merge to give it up from."
  (zettel-workspace-wire-verbs--decode-empty "UpdateMergeQueueNoRepairTurn" json))

(defun zettel-workspace-wire-decode-update-merge-queue-remediation-bound-reached (json)
  "Decode UpdateMergeQueueRemediationBoundReached from JSON into
`(:remediations-before-escalation N)': the bound the chain reached."
  (let ((message "UpdateMergeQueueRemediationBoundReached"))
    (zettel-workspace-wire-verbs--check-keys message json '(remediationsBeforeEscalation))
    (list :remediations-before-escalation
          (zettel-workspace-wire--decode-uint32 message 'remediationsBeforeEscalation json))))

(defun zettel-workspace-wire-decode-update-merge-queue-problems-unowned (json)
  "Decode UpdateMergeQueueProblemsUnowned from JSON into `(:groups GROUPS)':
each log group the check's window holds that no one owns, refusing the
approval."
  (let ((message "UpdateMergeQueueProblemsUnowned"))
    (zettel-workspace-wire-verbs--check-keys message json '(groups))
    (list :groups (zettel-workspace-wire--decode-repeated-string message 'groups json))))

(defun zettel-workspace-wire-decode-update-merge-queue-error-problems-unowned (json)
  "Decode UpdateMergeQueueError's `problems_unowned' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-problems-unowned json))

(defun zettel-workspace-wire-decode-update-merge-queue-problems-recurring (json)
  "Decode UpdateMergeQueueProblemsRecurring from JSON into `(:groups GROUPS)':
each log group that came back after more than five of its fixes deployed,
refusing anything but an escalation."
  (let ((message "UpdateMergeQueueProblemsRecurring"))
    (zettel-workspace-wire-verbs--check-keys message json '(groups))
    (list :groups (zettel-workspace-wire--decode-repeated-string message 'groups json))))

(defun zettel-workspace-wire-decode-update-merge-queue-error-problems-recurring (json)
  "Decode UpdateMergeQueueError's `problems_recurring' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-problems-recurring json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-unknown-workspace (json)
  "Decode UpdateMergeQueueError's `unknown_workspace' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-unknown-workspace json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-workspace-ref-mismatch (json)
  "Decode UpdateMergeQueueError's `workspace_ref_mismatch' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-workspace-ref-mismatch json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-transferring-away (json)
  "Decode UpdateMergeQueueError's `transferring_away' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-transferring-away json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-not-yet-adopted (json)
  "Decode UpdateMergeQueueError's `not_yet_adopted' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-not-yet-adopted json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-already-paused (json)
  "Decode UpdateMergeQueueError's `already_paused' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-already-paused json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-not-paused (json)
  "Decode UpdateMergeQueueError's `not_paused' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-not-paused json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-no-such-queued-merge (json)
  "Decode UpdateMergeQueueError's `no_such_queued_merge' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-no-such-queued-merge json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-unknown-repository (json)
  "Decode UpdateMergeQueueError's `unknown_repository' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-unknown-repository json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-not-merge-queue-lead (json)
  "Decode UpdateMergeQueueError's `not_merge_queue_lead' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-not-merge-queue-lead json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-no-deploy-check-owed (json)
  "Decode UpdateMergeQueueError's `no_deploy_check_owed' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-no-deploy-check-owed json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-no-escalation-held (json)
  "Decode UpdateMergeQueueError's `no_escalation_held' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-no-escalation-held json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-no-repair-turn (json)
  "Decode UpdateMergeQueueError's `no_repair_turn' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-no-repair-turn json))

(defun zettel-workspace-wire-decode-update-merge-queue-move-blocker (json)
  "Decode UpdateMergeQueueMoveBlocker from JSON into (:workspace REF :name NAME):
the admitted merge a one-place move cannot pass, as the queue lists it."
  (let ((message "UpdateMergeQueueMoveBlocker"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace name))
    (list :workspace (zettel-workspace-wire-verbs--decode-optional-message
                      message 'workspace json #'zettel-workspace-wire-decode-workspace-ref)
          :name (zettel-workspace-wire-verbs--decode-string message 'name json))))

(defun zettel-workspace-wire-decode-update-merge-queue-move-blocked-not-waiting (json)
  "Decode UpdateMergeQueueMoveBlockedNotWaiting from JSON.  Empty: the merge
is not waiting in line, so it does not move."
  (zettel-workspace-wire-verbs--decode-empty "UpdateMergeQueueMoveBlockedNotWaiting" json))

(defun zettel-workspace-wire-decode-update-merge-queue-move-blocked-at-edge (json)
  "Decode UpdateMergeQueueMoveBlockedAtEdge from JSON.  Empty: no entry stands
in line on the side the merge was asked to move to."
  (zettel-workspace-wire-verbs--decode-empty "UpdateMergeQueueMoveBlockedAtEdge" json))

(defun zettel-workspace-wire-decode-update-merge-queue-move-blocked-by-admitted (json)
  "Decode UpdateMergeQueueMoveBlockedByAdmitted from JSON into (:blocker B):
every entry on that side is admitted, B the one directly there."
  (let ((message "UpdateMergeQueueMoveBlockedByAdmitted"))
    (zettel-workspace-wire-verbs--check-keys message json '(blocker))
    (list :blocker (zettel-workspace-wire-verbs--decode-optional-message
                    message 'blocker json #'zettel-workspace-wire-decode-update-merge-queue-move-blocker))))

(defun zettel-workspace-wire-decode-update-merge-queue-move-blocked (json)
  "Decode UpdateMergeQueueMoveBlocked from JSON into (:cause (:arm ARM :value V)):
why a move up or down left its merge where it stands."
  (let ((message "UpdateMergeQueueMoveBlocked"))
    (zettel-workspace-wire-verbs--check-keys message json '(notWaiting atEdge admitted))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'notWaiting :not-waiting #'zettel-workspace-wire-decode-update-merge-queue-move-blocked-not-waiting)
                 (list 'atEdge :at-edge #'zettel-workspace-wire-decode-update-merge-queue-move-blocked-at-edge)
                 (list 'admitted :admitted #'zettel-workspace-wire-decode-update-merge-queue-move-blocked-by-admitted))))))

(defun zettel-workspace-wire-decode-update-merge-queue-error-move-blocked (json)
  "Decode UpdateMergeQueueError's `move_blocked' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-move-blocked json))

(defun zettel-workspace-wire-decode-update-merge-queue-index-out-of-range (json)
  "Decode UpdateMergeQueueIndexOutOfRange from JSON into (:index I :waiting W):
a move asked for waiting place I, counted from 0, of the W merges waiting."
  (let ((message "UpdateMergeQueueIndexOutOfRange"))
    (zettel-workspace-wire-verbs--check-keys message json '(index waiting))
    (list :index (zettel-workspace-wire--decode-uint32 message 'index json)
          :waiting (zettel-workspace-wire--decode-uint32 message 'waiting json))))

(defun zettel-workspace-wire-decode-update-merge-queue-error-placement-behind-not-in-line (json)
  "Decode UpdateMergeQueueError's `placement_behind_not_in_line' arm from JSON."
  (zettel-workspace-wire-decode-merge-queue-placement-behind-not-in-line json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-index-out-of-range (json)
  "Decode UpdateMergeQueueError's `index_out_of_range' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-index-out-of-range json))

(defun zettel-workspace-wire-decode-update-merge-queue-error-remediation-bound-reached (json)
  "Decode UpdateMergeQueueError's `remediation_bound_reached' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-remediation-bound-reached json))

(defun zettel-workspace-wire-decode-queue-race-finding-ref (json)
  "Decode QueueRaceFindingRef from JSON into (:suite SUITE :test TEST):
one race finding of the merge queue, the test in the suite that ran it."
  (let ((message "QueueRaceFindingRef"))
    (zettel-workspace-wire-verbs--check-keys message json '(suite test))
    (list :suite (zettel-workspace-wire-verbs--decode-string message 'suite json)
          :test (zettel-workspace-wire-verbs--decode-string message 'test json))))

(defun zettel-workspace-wire-decode-update-merge-queue-unknown-race-finding (json)
  "Decode UpdateMergeQueueUnknownRaceFinding from JSON into (:finding F):
the first race finding a deploy check decision named that its repository does
not hold."
  (let ((message "UpdateMergeQueueUnknownRaceFinding"))
    (zettel-workspace-wire-verbs--check-keys message json '(finding))
    (list :finding (zettel-workspace-wire-verbs--decode-optional-message
                    message 'finding json #'zettel-workspace-wire-decode-queue-race-finding-ref))))

(defun zettel-workspace-wire-decode-update-merge-queue-error-unknown-race-finding (json)
  "Decode UpdateMergeQueueError's `unknown_race_finding' cause arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-unknown-race-finding json))

(defun zettel-workspace-wire-decode-update-merge-queue-error (json)
  "Decode UpdateMergeQueueError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "UpdateMergeQueueError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted alreadyPaused notPaused noSuchQueuedMerge unknownRepository notMediator noMediationOwed remediationBoundReached problemsUnowned problemsRecurring noEscalationHeld noRepairTurn placementBehindNotInLine indexOutOfRange moveBlocked unknownRaceFinding))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-update-merge-queue-error-unknown-workspace)
         (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-update-merge-queue-error-workspace-ref-mismatch)
         (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-update-merge-queue-error-transferring-away)
         (list 'notYetAdopted :not-yet-adopted #'zettel-workspace-wire-decode-update-merge-queue-error-not-yet-adopted)
         (list 'alreadyPaused :already-paused #'zettel-workspace-wire-decode-update-merge-queue-error-already-paused)
         (list 'notPaused :not-paused #'zettel-workspace-wire-decode-update-merge-queue-error-not-paused)
         (list 'noSuchQueuedMerge :no-such-queued-merge #'zettel-workspace-wire-decode-update-merge-queue-error-no-such-queued-merge)
         (list 'unknownRepository :unknown-repository #'zettel-workspace-wire-decode-update-merge-queue-error-unknown-repository)
         (list 'notMediator :not-merge-queue-lead #'zettel-workspace-wire-decode-update-merge-queue-error-not-merge-queue-lead)
         (list 'noMediationOwed :no-deploy-check-owed #'zettel-workspace-wire-decode-update-merge-queue-error-no-deploy-check-owed)
         (list 'noEscalationHeld :no-escalation-held #'zettel-workspace-wire-decode-update-merge-queue-error-no-escalation-held)
         (list 'noRepairTurn :no-repair-turn #'zettel-workspace-wire-decode-update-merge-queue-error-no-repair-turn)
         (list 'placementBehindNotInLine :placement-behind-not-in-line #'zettel-workspace-wire-decode-update-merge-queue-error-placement-behind-not-in-line)
         (list 'indexOutOfRange :index-out-of-range #'zettel-workspace-wire-decode-update-merge-queue-error-index-out-of-range)
         (list 'moveBlocked :move-blocked #'zettel-workspace-wire-decode-update-merge-queue-error-move-blocked)
         (list 'remediationBoundReached :remediation-bound-reached #'zettel-workspace-wire-decode-update-merge-queue-error-remediation-bound-reached)
         (list 'problemsUnowned :problems-unowned #'zettel-workspace-wire-decode-update-merge-queue-error-problems-unowned)
         (list 'problemsRecurring :problems-recurring #'zettel-workspace-wire-decode-update-merge-queue-error-problems-recurring)
         (list 'unknownRaceFinding :unknown-race-finding #'zettel-workspace-wire-decode-update-merge-queue-error-unknown-race-finding))))))

(defun zettel-workspace-wire-decode-update-merge-queue-response-success (json)
  "Decode UpdateMergeQueueResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-success json))

(defun zettel-workspace-wire-decode-update-merge-queue-response-error (json)
  "Decode UpdateMergeQueueResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-update-merge-queue-error json))

(defun zettel-workspace-wire-decode-update-merge-queue-response (json)
  "Decode UpdateMergeQueueResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "UpdateMergeQueueResponse" json
   #'zettel-workspace-wire-decode-update-merge-queue-response-success
   #'zettel-workspace-wire-decode-update-merge-queue-response-error))


;;;; ---- DaemonHealth ---------------------------------------------------

(defun zettel-workspace-wire-encode-daemon-health-request (&optional _request)
  "Encode DaemonHealthRequest.  Nothing to ask beyond \"you?\"."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-daemon-health-request")
  nil)

(defun zettel-workspace-wire-decode-daemon-fault-adoption-window-expired-workspace (json)
  "Decode DaemonFaultAdoptionWindowExpired's `workspace' use site from JSON."
  (zettel-workspace-wire-decode-workspace-ref json))

(defun zettel-workspace-wire-decode-daemon-fault-adoption-window-expired (json)
  "Decode DaemonFaultAdoptionWindowExpired from JSON into (:workspace REF).
The workspace whose adoption window expired."
  (let ((message "DaemonFaultAdoptionWindowExpired"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace))
    (list :workspace (zettel-workspace-wire-decode-daemon-fault-adoption-window-expired-workspace
                      (zettel-workspace-wire-verbs--require
                       message "workspace" (alist-get 'workspace json))))))

(defun zettel-workspace-wire-decode-daemon-fault-log-sink-poisoned (json)
  "Decode DaemonFaultLogSinkPoisoned from JSON into (:sink).
Which sink."
  (let ((message "DaemonFaultLogSinkPoisoned"))
    (zettel-workspace-wire-verbs--check-keys message json '(sink))
    (list :sink (zettel-workspace-wire-verbs--decode-string message 'sink json))))

(defun zettel-workspace-wire-decode-daemon-fault-successor-spawn-failed (json)
  "Decode DaemonFaultSuccessorSpawnFailed from JSON into (:detail).
The spawn's own account of the failure."
  (zettel-workspace-wire-verbs--decode-detail "DaemonFaultSuccessorSpawnFailed" json))

(defun zettel-workspace-wire-decode-daemon-fault-prompts-dir-missing (json)
  "Decode DaemonFaultPromptsDirMissing from JSON into (:path).
The path that is not there."
  (let ((message "DaemonFaultPromptsDirMissing"))
    (zettel-workspace-wire-verbs--check-keys message json '(path))
    (list :path (zettel-workspace-wire-verbs--decode-string message 'path json))))

(defun zettel-workspace-wire-decode-daemon-fault-brief-unsplicable (json)
  "Decode DaemonFaultBriefUnsplicable from JSON into (:brief :cause).
A brief that read but would not splice: its placeholders and the values the
daemon handed it disagree.  The brief's name, and the splice's own account."
  (let ((message "DaemonFaultBriefUnsplicable"))
    (zettel-workspace-wire-verbs--check-keys message json '(brief cause))
    (list :brief (zettel-workspace-wire-verbs--decode-string message 'brief json)
          :cause (zettel-workspace-wire-verbs--decode-string message 'cause json))))

(defun zettel-workspace-wire-decode-daemon-fault-wsm-read-only (json)
  "Decode DaemonFaultWsmReadOnly from JSON.  Empty: the arm is the whole fact."
  (zettel-workspace-wire-verbs--decode-empty "DaemonFaultWsmReadOnly" json))

(defun zettel-workspace-wire-decode-daemon-fault-daemon-state-unreadable (json)
  "Decode DaemonFaultDaemonStateUnreadable from JSON into (:cause).
The self-check's OWN fault: the state client would not answer, so the
daemon's standing faults could not be read at all.  It is the one fault the
daemon can always detect about itself, and it says THE ANSWER IS INCOMPLETE
rather than naming a condition the daemon is in.  Before this arm existed the
self-check was the one site that put a fault on the wire with the `kind'
oneof unset, which every consumer reads as a contract breach."
  (let ((message "DaemonFaultDaemonStateUnreadable"))
    (zettel-workspace-wire-verbs--check-keys message json '(cause))
    (list :cause (zettel-workspace-wire-verbs--decode-string message 'cause json))))

(defun zettel-workspace-wire-decode-daemon-fault-keepalive-drive-stopped (json)
  "Decode DaemonFaultKeepaliveDriveStopped from JSON into (:cause).
The cache keeper's loop stopped before the daemon did: no keep-alive goes
out for any workspace until the next daemon runs its own."
  (let ((message "DaemonFaultKeepaliveDriveStopped"))
    (zettel-workspace-wire-verbs--check-keys message json '(cause))
    (list :cause (zettel-workspace-wire-verbs--decode-string message 'cause json))))

(defun zettel-workspace-wire-decode-daemon-fault-deploy-failed-build (json)
  "Decode DaemonFaultDeployFailed's `build' step arm from JSON as a
`DeployBuildFailed'."
  (zettel-workspace-wire-decode-deploy-build-failed json))

(defun zettel-workspace-wire-decode-daemon-fault-deploy-failed-install (json)
  "Decode DaemonFaultDeployFailed's `install' step arm from JSON as a
`DeployInstallFailed'."
  (zettel-workspace-wire-decode-deploy-install-failed json))

(defun zettel-workspace-wire-decode-daemon-fault-deploy-failed-restart-services (json)
  "Decode DaemonFaultDeployFailed's `restart_services' step arm from JSON as
a `DeployServiceRestartFailed'."
  (zettel-workspace-wire-decode-deploy-service-restart-failed json))

(defun zettel-workspace-wire-decode-deploy-rollback-failed (json)
  "Decode DeployRollbackFailed from JSON into (:component K :detail D).
A failed deploy's rollback did not restore the previous build.  Both are
REQUIRED."
  (let ((message "DeployRollbackFailed"))
    (zettel-workspace-wire-verbs--check-keys message json '(component detail))
    (list :component (zettel-workspace-wire-decode-deploy-component message 'component json)
          :detail (zettel-workspace-wire-verbs--decode-required-string message 'detail json))))

(defun zettel-workspace-wire-decode-daemon-fault-deploy-failed-rollback (json)
  "Decode DaemonFaultDeployFailed's `rollback' step arm from JSON as a
`DeployRollbackFailed'."
  (zettel-workspace-wire-decode-deploy-rollback-failed json))

(defun zettel-workspace-wire-decode-daemon-fault-deploy-failed (json)
  "Decode DaemonFaultDeployFailed from JSON into (:step (:arm ARM :value V)).
THE ARM IS THE STEP THAT FAILED, carrying the very refusal the Deploy rpc
answered its caller with, or the failed rollback, so an unset step is a
contract breach."
  (let ((message "DaemonFaultDeployFailed"))
    (zettel-workspace-wire-verbs--check-keys message json '(build install restartServices rollback))
    (list :step
          (zettel-workspace-wire-verbs--decode-oneof
           message "step" json
           (list (list 'build :build
                       #'zettel-workspace-wire-decode-daemon-fault-deploy-failed-build)
                 (list 'install :install
                       #'zettel-workspace-wire-decode-daemon-fault-deploy-failed-install)
                 (list 'restartServices :restart-services
                       #'zettel-workspace-wire-decode-daemon-fault-deploy-failed-restart-services)
                 (list 'rollback :rollback
                       #'zettel-workspace-wire-decode-daemon-fault-deploy-failed-rollback))))))

(defun zettel-workspace-wire-decode-daemon-fault-kind-adoption-window-expired (json)
  "Decode DaemonFault's `adoption_window_expired' kind arm from JSON as a
`DaemonFaultAdoptionWindowExpired'."
  (zettel-workspace-wire-decode-daemon-fault-adoption-window-expired json))

(defun zettel-workspace-wire-decode-daemon-fault-kind-log-sink-poisoned (json)
  "Decode DaemonFault's `log_sink_poisoned' kind arm from JSON as a
`DaemonFaultLogSinkPoisoned'."
  (zettel-workspace-wire-decode-daemon-fault-log-sink-poisoned json))

(defun zettel-workspace-wire-decode-daemon-fault-kind-successor-spawn-failed (json)
  "Decode DaemonFault's `successor_spawn_failed' kind arm from JSON as a
`DaemonFaultSuccessorSpawnFailed'."
  (zettel-workspace-wire-decode-daemon-fault-successor-spawn-failed json))

(defun zettel-workspace-wire-decode-daemon-fault-kind-prompts-dir-missing (json)
  "Decode DaemonFault's `prompts_dir_missing' kind arm from JSON as a
`DaemonFaultPromptsDirMissing'."
  (zettel-workspace-wire-decode-daemon-fault-prompts-dir-missing json))

(defun zettel-workspace-wire-decode-daemon-fault-kind-wsm-read-only (json)
  "Decode DaemonFault's `wsm_read_only' kind arm from JSON as a
`DaemonFaultWsmReadOnly'."
  (zettel-workspace-wire-decode-daemon-fault-wsm-read-only json))

(defun zettel-workspace-wire-decode-daemon-fault-kind-daemon-state-unreadable (json)
  "Decode DaemonFault's `daemon_state_unreadable' kind arm from JSON as a
`DaemonFaultDaemonStateUnreadable'."
  (zettel-workspace-wire-decode-daemon-fault-daemon-state-unreadable json))

(defun zettel-workspace-wire-decode-daemon-fault-kind-deploy-failed (json)
  "Decode DaemonFault's `deploy_failed' kind arm from JSON as a
`DaemonFaultDeployFailed'."
  (zettel-workspace-wire-decode-daemon-fault-deploy-failed json))

(defun zettel-workspace-wire-decode-daemon-fault-kind-keepalive-drive-stopped (json)
  "Decode DaemonFault's `keepalive_drive_stopped' kind arm from JSON as a
`DaemonFaultKeepaliveDriveStopped'."
  (zettel-workspace-wire-decode-daemon-fault-keepalive-drive-stopped json))

(defun zettel-workspace-wire-decode-daemon-fault-kind-brief-unsplicable (json)
  "Decode DaemonFault's `brief_unsplicable' kind arm from JSON as a
`DaemonFaultBriefUnsplicable'."
  (zettel-workspace-wire-decode-daemon-fault-brief-unsplicable json))

(defun zettel-workspace-wire-decode-daemon-fault-kind (json)
  "Decode DaemonFault's `kind' oneof from JSON into (:arm ARM :value V).
THE KIND IS A TYPED ARM: `detail' carries only what prose must, so a
fault with no kind is a contract breach."
  (zettel-workspace-wire-verbs--decode-oneof
   "DaemonFault" "kind" json
   (list (list 'adoptionWindowExpired :adoption-window-expired #'zettel-workspace-wire-decode-daemon-fault-kind-adoption-window-expired)
                 (list 'logSinkPoisoned :log-sink-poisoned #'zettel-workspace-wire-decode-daemon-fault-kind-log-sink-poisoned)
                 (list 'successorSpawnFailed :successor-spawn-failed #'zettel-workspace-wire-decode-daemon-fault-kind-successor-spawn-failed)
                 (list 'promptsDirMissing :prompts-dir-missing #'zettel-workspace-wire-decode-daemon-fault-kind-prompts-dir-missing)
                 (list 'wsmReadOnly :wsm-read-only #'zettel-workspace-wire-decode-daemon-fault-kind-wsm-read-only)
                 (list 'daemonStateUnreadable :daemon-state-unreadable #'zettel-workspace-wire-decode-daemon-fault-kind-daemon-state-unreadable)
                 (list 'deployFailed :deploy-failed #'zettel-workspace-wire-decode-daemon-fault-kind-deploy-failed)
                 (list 'keepaliveDriveStopped :keepalive-drive-stopped #'zettel-workspace-wire-decode-daemon-fault-kind-keepalive-drive-stopped)
                 (list 'briefUnsplicable :brief-unsplicable #'zettel-workspace-wire-decode-daemon-fault-kind-brief-unsplicable))))

(defun zettel-workspace-wire-decode-daemon-fault (json)
  "Decode DaemonFault from JSON into (:detail STRING :kind ONEOF)."
  (let ((message "DaemonFault"))
    (zettel-workspace-wire-verbs--check-keys message json '(detail adoptionWindowExpired logSinkPoisoned successorSpawnFailed promptsDirMissing wsmReadOnly daemonStateUnreadable deployFailed keepaliveDriveStopped briefUnsplicable))
    (list :detail (zettel-workspace-wire-verbs--decode-string message 'detail json)
          :kind (zettel-workspace-wire-decode-daemon-fault-kind json))))

(defun zettel-workspace-wire-decode-daemon-unhealthy-faults (json)
  "Decode one element of DaemonUnhealthy's repeated `faults' use site from
JSON."
  (zettel-workspace-wire-decode-daemon-fault json))

(defun zettel-workspace-wire-decode-daemon-unhealthy (json)
  "Decode DaemonUnhealthy from JSON into (:faults LIST)."
  (let ((message "DaemonUnhealthy"))
    (zettel-workspace-wire-verbs--check-keys message json '(faults))
    (list :faults (zettel-workspace-wire-verbs--decode-repeated
                   message 'faults json
                   #'zettel-workspace-wire-decode-daemon-unhealthy-faults))))

(defun zettel-workspace-wire-decode-daemon-healthy (json)
  "Decode DaemonHealthy from JSON.  Empty: the arm is the whole verdict."
  (zettel-workspace-wire-verbs--decode-empty "DaemonHealthy" json))

(defun zettel-workspace-wire-decode-daemon-identity (json)
  "Decode DaemonIdentity into its immutable process and build fields."
  (let ((message "DaemonIdentity"))
    (zettel-workspace-wire-verbs--check-keys message json '(instanceId pid buildSha))
    (list :instance-id (zettel-workspace-wire-verbs--decode-string message 'instanceId json)
          :pid (zettel-workspace-wire--decode-int64 message 'pid json)
          :build-sha (zettel-workspace-wire-verbs--decode-string message 'buildSha json))))

(defun zettel-workspace-wire-decode-daemon-health-success-healthy (json)
  "Decode DaemonHealthSuccess's `healthy' verdict arm from JSON."
  (zettel-workspace-wire-decode-daemon-healthy json))

(defun zettel-workspace-wire-decode-daemon-health-success-unhealthy (json)
  "Decode DaemonHealthSuccess's `unhealthy' verdict arm from JSON."
  (zettel-workspace-wire-decode-daemon-unhealthy json))

(defun zettel-workspace-wire-decode-daemon-health-success (json)
  "Decode DaemonHealthSuccess with its verdict and process identity.
UNHEALTHY IS AN ANSWER: it arrives inside success, never as an error.
An absent identity decodes as nil for the one-version transition from a
daemon built before `zettel.v1.DaemonIdentity' existed; restart
coordination refuses to declare a replacement until the new daemon states
one."
  (let ((message "DaemonHealthSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(healthy unhealthy identity))
    (let ((verdict
           (zettel-workspace-wire-verbs--decode-oneof
            message "health" json
            (list (list 'healthy :healthy #'zettel-workspace-wire-decode-daemon-health-success-healthy)
                  (list 'unhealthy :unhealthy
                        #'zettel-workspace-wire-decode-daemon-health-success-unhealthy))))
          (identity (alist-get 'identity json)))
      (append verdict
              (list :identity
                    (and identity
                         (zettel-workspace-wire-decode-daemon-identity identity)))))))

(defun zettel-workspace-wire-decode-daemon-health-error (json)
  "Decode DaemonHealthError from JSON.
Empty until its arms are derived; error means the question could not be
ANSWERED at all."
  (zettel-workspace-wire-verbs--decode-empty "DaemonHealthError" json))

(defun zettel-workspace-wire-decode-daemon-health-response-success (json)
  "Decode DaemonHealthResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-daemon-health-success json))

(defun zettel-workspace-wire-decode-daemon-health-response-error (json)
  "Decode DaemonHealthResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-daemon-health-error json))

(defun zettel-workspace-wire-decode-daemon-health-response (json)
  "Decode DaemonHealthResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "DaemonHealthResponse" json
   #'zettel-workspace-wire-decode-daemon-health-response-success
   #'zettel-workspace-wire-decode-daemon-health-response-error))


;;;; ---- SessionHealth --------------------------------------------------

(defun zettel-workspace-wire-encode-session-health-request-workspace (ref)
  "Encode SessionHealthRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-session-health-request (request)
  "Encode SessionHealthRequest from plist REQUEST (:workspace REF)."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-session-health-request")
  (list (cons 'workspace
              (zettel-workspace-wire-encode-session-health-request-workspace
               (zettel-workspace-wire-verbs--require "SessionHealthRequest" "workspace"
                                                (plist-get request :workspace))))))

(defun zettel-workspace-wire-decode-session-fault-kind-shim-start-failed (json)
  "Decode SessionFault's `shim_start_failed' kind arm from JSON as a
`SessionFaultShimStartFailed'."
  (zettel-workspace-wire-decode-session-fault-shim-start-failed json))

(defun zettel-workspace-wire-decode-session-fault-kind-shim-died (json)
  "Decode SessionFault's `shim_died' kind arm from JSON as a
`SessionFaultShimDied'."
  (zettel-workspace-wire-decode-session-fault-shim-died json))

(defun zettel-workspace-wire-decode-session-fault-kind-link-severed (json)
  "Decode SessionFault's `link_severed' kind arm from JSON as a
`SessionFaultLinkSevered'."
  (zettel-workspace-wire-decode-session-fault-link-severed json))

(defun zettel-workspace-wire-decode-session-fault-kind-resume-failed (json)
  "Decode SessionFault's `resume_failed' kind arm from JSON as a
`SessionFaultResumeFailed'."
  (zettel-workspace-wire-decode-session-fault-resume-failed json))

(defun zettel-workspace-wire-decode-session-fault-kind-bounce-died (json)
  "Decode SessionFault's `bounce_died' kind arm from JSON as a
`SessionFaultBounceDied'."
  (zettel-workspace-wire-decode-session-fault-bounce-died json))

(defun zettel-workspace-wire-decode-session-fault-kind-bounce-unknown (json)
  "Decode SessionFault's `bounce_unknown' kind arm from JSON as a
`SessionFaultBounceUnknown'."
  (zettel-workspace-wire-decode-session-fault-bounce-unknown json))

(defun zettel-workspace-wire-decode-session-fault-kind-classifier-failed (json)
  "Decode SessionFault's `classifier_failed' kind arm from JSON as a
`SessionFaultClassifierFailed'."
  (zettel-workspace-wire-decode-session-fault-classifier-failed json))

(defun zettel-workspace-wire-decode-session-fault-kind-shim-reported (json)
  "Decode SessionFault's `shim_reported' kind arm from JSON as a
`SessionFaultShimReported'."
  (zettel-workspace-wire-decode-session-fault-shim-reported json))

(defun zettel-workspace-wire-decode-session-fault-kind-conversation-abandoned (json)
  "Decode SessionFault's `conversation_abandoned' kind arm from JSON as a
`SessionFaultConversationAbandoned'."
  (zettel-workspace-wire-decode-session-fault-conversation-abandoned json))

(defun zettel-workspace-wire-decode-session-fault-kind-session-absent (json)
  "Decode SessionFault's `session_absent' kind arm from JSON as a
`SessionFaultSessionAbsent'."
  (zettel-workspace-wire-decode-session-fault-session-absent json))

(defun zettel-workspace-wire-decode-session-fault-kind-watch-open-refused (json)
  "Decode SessionFault's `watch_open_refused' kind arm from JSON as a
`SessionFaultWatchOpenRefused'."
  (zettel-workspace-wire-decode-session-fault-watch-open-refused json))

(defun zettel-workspace-wire-decode-session-fault-kind-daemon-state-unreadable (json)
  "Decode SessionFault's `daemon_state_unreadable' kind arm from JSON as a
`SessionFaultDaemonStateUnreadable'."
  (zettel-workspace-wire-decode-session-fault-daemon-state-unreadable json))

(defun zettel-workspace-wire-decode-session-fault-kind-adoption-window-expired (json)
  "Decode SessionFault's `adoption_window_expired' kind arm from JSON as a
`SessionFaultAdoptionWindowExpired'."
  (zettel-workspace-wire-decode-session-fault-adoption-window-expired json))

(defun zettel-workspace-wire-decode-session-fault-kind-final-answer-unresolved (json)
  "Decode SessionFault's `final_answer_unresolved' kind arm from JSON as a
`SessionFaultFinalAnswerUnresolved'."
  (zettel-workspace-wire-decode-session-fault-final-answer-unresolved json))

(defun zettel-workspace-wire-decode-session-fault-kind-vendor-start-retrying (json)
  "Decode SessionFault's `vendor_start_retrying' kind arm from JSON as a
`SessionFaultVendorStartRetrying'."
  (zettel-workspace-wire-decode-session-fault-vendor-start-retrying json))

(defun zettel-workspace-wire-decode-session-fault-kind-vendor-start-rejected (json)
  "Decode SessionFault's `vendor_start_rejected' kind arm from JSON as a
`SessionFaultVendorStartRejected'."
  (zettel-workspace-wire-decode-session-fault-vendor-start-rejected json))

(defun zettel-workspace-wire-decode-session-fault-kind-vendor-start-failed (json)
  "Decode SessionFault's `vendor_start_failed' kind arm from JSON as a
`SessionFaultVendorStartFailed'."
  (zettel-workspace-wire-decode-session-fault-vendor-start-failed json))

(defun zettel-workspace-wire-decode-session-fault-kind-keepalive-undelivered (json)
  "Decode SessionFault's `keepalive_undelivered' kind arm from JSON as a
`SessionFaultKeepaliveUndelivered'."
  (zettel-workspace-wire-decode-session-fault-keepalive-undelivered json))

(defun zettel-workspace-wire-decode-session-fault-kind (json)
  "Decode SessionFault's `kind' oneof from JSON into (:arm ARM :value V).
THE ARM IS THE FAULT CLASS: `detail' supplements it and never replaces
it, so a fault with no kind is a contract breach."
  (zettel-workspace-wire-verbs--decode-oneof
   "SessionFault" "kind" json
   (list (list 'shimStartFailed :shim-start-failed #'zettel-workspace-wire-decode-session-fault-kind-shim-start-failed)
                 (list 'shimDied :shim-died #'zettel-workspace-wire-decode-session-fault-kind-shim-died)
                 (list 'linkSevered :link-severed #'zettel-workspace-wire-decode-session-fault-kind-link-severed)
                 (list 'resumeFailed :resume-failed #'zettel-workspace-wire-decode-session-fault-kind-resume-failed)
                 (list 'bounceDied :bounce-died #'zettel-workspace-wire-decode-session-fault-kind-bounce-died)
                 (list 'bounceUnknown :bounce-unknown #'zettel-workspace-wire-decode-session-fault-kind-bounce-unknown)
                 (list 'classifierFailed :classifier-failed #'zettel-workspace-wire-decode-session-fault-kind-classifier-failed)
                 (list 'shimReported :shim-reported #'zettel-workspace-wire-decode-session-fault-kind-shim-reported)
                 (list 'conversationAbandoned :conversation-abandoned #'zettel-workspace-wire-decode-session-fault-kind-conversation-abandoned)
                 (list 'sessionAbsent :session-absent #'zettel-workspace-wire-decode-session-fault-kind-session-absent)
                 (list 'watchOpenRefused :watch-open-refused #'zettel-workspace-wire-decode-session-fault-kind-watch-open-refused)
                 (list 'daemonStateUnreadable :daemon-state-unreadable #'zettel-workspace-wire-decode-session-fault-kind-daemon-state-unreadable)
                 (list 'adoptionWindowExpired :adoption-window-expired #'zettel-workspace-wire-decode-session-fault-kind-adoption-window-expired)
                 (list 'finalAnswerUnresolved :final-answer-unresolved #'zettel-workspace-wire-decode-session-fault-kind-final-answer-unresolved)
                 (list 'vendorStartRetrying :vendor-start-retrying #'zettel-workspace-wire-decode-session-fault-kind-vendor-start-retrying)
                 (list 'vendorStartRejected :vendor-start-rejected #'zettel-workspace-wire-decode-session-fault-kind-vendor-start-rejected)
                 (list 'vendorStartFailed :vendor-start-failed #'zettel-workspace-wire-decode-session-fault-kind-vendor-start-failed)
                 (list 'keepaliveUndelivered :keepalive-undelivered #'zettel-workspace-wire-decode-session-fault-kind-keepalive-undelivered))))

(defun zettel-workspace-wire-decode-session-fault (json)
  "Decode SessionFault from JSON into (:detail STRING :kind ONEOF).
Deliberately NOT DaemonFault: a session's fault classes are the session
controller's own vocabulary — the host stream's HostFault carries the first
fourteen, decoded through the same shared arm messages."
  (let ((message "SessionFault"))
    (zettel-workspace-wire-verbs--check-keys message json '(detail shimStartFailed shimDied linkSevered resumeFailed bounceDied bounceUnknown classifierFailed shimReported conversationAbandoned sessionAbsent watchOpenRefused daemonStateUnreadable adoptionWindowExpired finalAnswerUnresolved vendorStartRetrying vendorStartRejected vendorStartFailed keepaliveUndelivered))
    (list :detail (zettel-workspace-wire-verbs--decode-string message 'detail json)
          :kind (zettel-workspace-wire-decode-session-fault-kind json))))

(defun zettel-workspace-wire-decode-session-unhealthy-faults (json)
  "Decode one element of SessionUnhealthy's repeated `faults' use site from
JSON."
  (zettel-workspace-wire-decode-session-fault json))

(defun zettel-workspace-wire-decode-session-unhealthy (json)
  "Decode SessionUnhealthy from JSON into (:faults LIST)."
  (let ((message "SessionUnhealthy"))
    (zettel-workspace-wire-verbs--check-keys message json '(faults))
    (list :faults (zettel-workspace-wire-verbs--decode-repeated
                   message 'faults json
                   #'zettel-workspace-wire-decode-session-unhealthy-faults))))

(defun zettel-workspace-wire-decode-session-healthy (json)
  "Decode SessionHealthy from JSON.  Empty: the arm is the whole verdict."
  (zettel-workspace-wire-verbs--decode-empty "SessionHealthy" json))

(defun zettel-workspace-wire-decode-session-health-success-healthy (json)
  "Decode SessionHealthSuccess's `healthy' verdict arm from JSON."
  (zettel-workspace-wire-decode-session-healthy json))

(defun zettel-workspace-wire-decode-session-health-success-unhealthy (json)
  "Decode SessionHealthSuccess's `unhealthy' verdict arm from JSON."
  (zettel-workspace-wire-decode-session-unhealthy json))

(defun zettel-workspace-wire-decode-session-health-success (json)
  "Decode SessionHealthSuccess from JSON into (:arm ARM :value V).
UNHEALTHY IS AN ANSWER: it arrives inside success, never as an error."
  (let ((message "SessionHealthSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(healthy unhealthy))
    (zettel-workspace-wire-verbs--decode-oneof
     message "health" json
     (list (list 'healthy :healthy #'zettel-workspace-wire-decode-session-health-success-healthy)
           (list 'unhealthy :unhealthy
                 #'zettel-workspace-wire-decode-session-health-success-unhealthy)))))

(defun zettel-workspace-wire-decode-session-health-unknown-workspace (json)
  "Decode SessionHealthUnknownWorkspace from JSON.  Empty: The workspace id is
not in the daemon's registry."
  (zettel-workspace-wire-verbs--decode-empty "SessionHealthUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-session-health-workspace-ref-mismatch (json)
  "Decode SessionHealthWorkspaceRefMismatch from JSON into a plist (`:registry-
dir').
The echoed dir disagrees with the registry's dir for this id."
  (let ((message "SessionHealthWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string
                       message 'registryDir json))))

(defun zettel-workspace-wire-decode-session-health-transferring-away (json)
  "Decode SessionHealthTransferringAway from JSON into a plist (`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((message "SessionHealthTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string
                       message 'address json))))

(defun zettel-workspace-wire-decode-session-health-not-yet-adopted (json)
  "Decode SessionHealthNotYetAdopted from JSON into (:address A).
A joining daemon has not adopted this workspace yet; A is the daemon
serving it meanwhile, nil when none does."
  (zettel-workspace-wire-decode-not-yet-adopted "SessionHealthNotYetAdopted" json))

(defun zettel-workspace-wire-decode-session-health-error-unknown-workspace (json)
  "Decode SessionHealthError's `unknown_workspace' cause arm from JSON."
  (zettel-workspace-wire-decode-session-health-unknown-workspace json))

(defun zettel-workspace-wire-decode-session-health-error-workspace-ref-mismatch (json)
  "Decode SessionHealthError's `workspace_ref_mismatch' cause arm from JSON."
  (zettel-workspace-wire-decode-session-health-workspace-ref-mismatch json))

(defun zettel-workspace-wire-decode-session-health-error-transferring-away (json)
  "Decode SessionHealthError's `transferring_away' cause arm from JSON."
  (zettel-workspace-wire-decode-session-health-transferring-away json))

(defun zettel-workspace-wire-decode-session-health-error-not-yet-adopted (json)
  "Decode SessionHealthError's `not_yet_adopted' cause arm from JSON."
  (zettel-workspace-wire-decode-session-health-not-yet-adopted json))

(defun zettel-workspace-wire-decode-session-health-error (json)
  "Decode SessionHealthError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an
arm this codec does not know is refused as an unknown field."
  (let ((message "SessionHealthError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-session-health-error-unknown-workspace)
         (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-session-health-error-workspace-ref-mismatch)
         (list 'transferringAway :transferring-away #'zettel-workspace-wire-decode-session-health-error-transferring-away)
         (list 'notYetAdopted :not-yet-adopted #'zettel-workspace-wire-decode-session-health-error-not-yet-adopted))))))

(defun zettel-workspace-wire-decode-session-health-response-success (json)
  "Decode SessionHealthResponse's `success' arm from JSON."
  (zettel-workspace-wire-decode-session-health-success json))

(defun zettel-workspace-wire-decode-session-health-response-error (json)
  "Decode SessionHealthResponse's `error' arm from JSON."
  (zettel-workspace-wire-decode-session-health-error json))

(defun zettel-workspace-wire-decode-session-health-response (json)
  "Decode SessionHealthResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "SessionHealthResponse" json
   #'zettel-workspace-wire-decode-session-health-response-success
   #'zettel-workspace-wire-decode-session-health-response-error))


;;;; ---- Interrupt ------------------------------------------------------
;;
;; Interrupt is a FEED verb whose ARM IS THE TARGET.  Emacs authors only the
;; two targets it can name from what it holds: `turn' (the running vendor
;; query) and `all_agents' (the fan-wide stop).  The `detached' target names
;; a bubble by `frontend.v1.FeedId', vocabulary Emacs has no feed to build,
;; so no encoder is offered for it and an attempt to send it is refused as an
;; unknown oneof arm rather than an ill-formed FeedId reaching the wire.

(defun zettel-workspace-wire-encode-interrupt-turn (value)
  "Encode InterruptTurn from VALUE, nil or (:roll-back-unanswered BOOL).
The arm's presence IS the target.  ROLL-BACK-UNANSWERED asks the stop to roll
the running turn's prompt back when nothing has answered it yet; it rides
as the empty `InterruptTurnRollBackUnanswered' message, and absent it the
key is omitted (the turn is only stopped)."
  (when (plist-get value :roll-back-unanswered)
    (list (cons 'rollBackUnanswered nil))))

(defun zettel-workspace-wire-encode-interrupt-all-agents (_present)
  "Encode InterruptAllAgents.  Empty: the arm's presence IS the target."
  nil)

(defun zettel-workspace-wire-encode-interrupt-request-workspace (ref)
  "Encode InterruptRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-interrupt-request-target (value)
  "Encode InterruptRequest's `target' oneof from VALUE.
VALUE is (:arm KEYWORD :value V).  Only `turn' and `all-agents' can be
authored here; `detached' and `merge-tab' are refused as unknown arms
because Emacs holds no feed from which to build their FeedId."
  (zettel-workspace-wire-verbs--encode-oneof
   "InterruptRequest" "target" value
   (list (list :turn 'turn #'zettel-workspace-wire-encode-interrupt-turn)
         (list :all-agents 'allAgents #'zettel-workspace-wire-encode-interrupt-all-agents))))

(defun zettel-workspace-wire-encode-interrupt-request (request)
  "Encode InterruptRequest from plist REQUEST.
REQUEST is (:workspace REF :target (:arm KEYWORD :value V) :confirm-agents
BOOL).  `confirm_agents' is spelled EXPLICITLY even when false, mirroring
`force' on RestartWorkspace and the footer: the challenge answer is a fact
the request states, never an omitted default."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-interrupt-request confirm={confirm}"
                    :confirm (prin1-to-string (and (plist-get request :confirm-agents) t)))
  (list (cons 'workspace
              (zettel-workspace-wire-encode-interrupt-request-workspace
               (zettel-workspace-wire-verbs--require "InterruptRequest" "workspace"
                                                (plist-get request :workspace))))
        (zettel-workspace-wire-encode-interrupt-request-target
         (zettel-workspace-wire-verbs--require "InterruptRequest" "target"
                                          (plist-get request :target)))
        (cons 'confirmAgents
              (zettel-workspace-wire-verbs--encode-bool (plist-get request :confirm-agents)))))

(defun zettel-workspace-wire-decode-interrupt-interrupted-turn-not-rolled-back (json)
  "Decode InterruptedTurnNotRolledBack from JSON into (:cause CAUSE).
CAUSE is the RollBackError's own (:arm ARM :value V), why the prompt stayed."
  (let ((message "InterruptedTurnNotRolledBack"))
    (zettel-workspace-wire-verbs--check-keys message json '(cause))
    (zettel-workspace-wire-verbs--decode-required-message
     message 'cause json #'zettel-workspace-wire-decode-roll-back-error)))

(defun zettel-workspace-wire-decode-interrupt-interrupted-turn (json)
  "Decode InterruptedTurn from JSON into (:not-rolled-back REFUSAL-or-nil).
The turn was interrupted.  REFUSAL, (:cause CAUSE), is why a rollback the
stop asked for did not happen; nil when none was attempted."
  (let ((message "InterruptedTurn"))
    (zettel-workspace-wire-verbs--check-keys message json '(notRolledBack))
    (list :not-rolled-back
          (zettel-workspace-wire-verbs--decode-optional-message
           message 'notRolledBack json
           #'zettel-workspace-wire-decode-interrupt-interrupted-turn-not-rolled-back))))

(defun zettel-workspace-wire-decode-interrupt-rolled-back-unanswered (json)
  "Decode InterruptRolledBackUnanswered from JSON into (:prompt SAID).
The prompt is REQUIRED: it is what the composer holds again."
  (let ((message "InterruptRolledBackUnanswered"))
    (zettel-workspace-wire-verbs--check-keys message json '(prompt))
    (list :prompt (zettel-workspace-wire-verbs--decode-required-message
                   message 'prompt json #'zettel-workspace-wire-decode-user-said))))

(defun zettel-workspace-wire-decode-interrupt-interrupted-detached (json)
  "Decode InterruptedDetached from JSON into a plist (`:count').
COUNT is how many detached agents the stop reached."
  (let ((message "InterruptedDetached"))
    (zettel-workspace-wire-verbs--check-keys message json '(count))
    (list :count (zettel-workspace-wire--decode-int64 message 'count json))))

(defun zettel-workspace-wire-decode-interrupt-interrupted-revisions (json)
  "Decode InterruptedRevisions from JSON into a plist (`:count').
COUNT is how many response revisions the turn stop ended."
  (let ((message "InterruptedRevisions"))
    (zettel-workspace-wire-verbs--check-keys message json '(count))
    (list :count (zettel-workspace-wire--decode-int64 message 'count json))))

(defun zettel-workspace-wire-decode-interrupt-turn-still-running (json)
  "Decode InterruptTurnStillRunning from JSON into a plist (`:turn').
TURN is the turn in flight, a `conversation.v1.TurnId' plist: a stop of
detached work reached none of it while this turn ran on."
  (let ((message "InterruptTurnStillRunning"))
    (zettel-workspace-wire-verbs--check-keys message json '(turn))
    (list :turn (zettel-workspace-wire-verbs--decode-required-message
                 message 'turn json #'zettel-workspace-wire-decode-turn-id))))

(defun zettel-workspace-wire-decode-interrupt-nothing-running-rollback-immediate (json)
  "Decode InterruptNothingRunningRollbackImmediate from JSON into (:token TOKEN).
TOKEN is a rollback plan's opaque token, handed to RollBack unchanged."
  (let ((message "InterruptNothingRunningRollbackImmediate"))
    (zettel-workspace-wire-verbs--check-keys message json '(token))
    (list :token (zettel-workspace-wire-verbs--decode-required-message
                  message 'token json #'zettel-workspace-wire-decode-rollback-token))))

(defun zettel-workspace-wire-decode-interrupt-nothing-running-rollback (json)
  "Decode InterruptNothingRunningRollback from JSON into (:arm ARM :value V).
ARM is `:immediate' (V the token plist) or `:choose' (V nil)."
  (let ((message "InterruptNothingRunningRollback"))
    (zettel-workspace-wire-verbs--check-keys message json '(immediate choose))
    (zettel-workspace-wire-verbs--decode-oneof
     message "offer" json
     (list (list 'immediate :immediate
                 #'zettel-workspace-wire-decode-interrupt-nothing-running-rollback-immediate)
           (list 'choose :choose
                 (zettel-workspace-wire-verbs--empty-arm "InterruptNothingRunningRollbackChoose"))))))

(defun zettel-workspace-wire-decode-interrupt-nothing-running (json)
  "Decode InterruptNothingRunning from JSON into (:rollback OFFER-or-nil).
Nothing was running -- an ANSWER (a stop that found the session already
quiet), never a failure.  OFFER is what rolling the latest prompt back
offers (the stop key's second press), nil when no prompt can be."
  (let ((message "InterruptNothingRunning"))
    (zettel-workspace-wire-verbs--check-keys message json '(rollback))
    (list :rollback (zettel-workspace-wire-verbs--decode-optional-message
                     message 'rollback json
                     #'zettel-workspace-wire-decode-interrupt-nothing-running-rollback))))

(defun zettel-workspace-wire-decode-interrupt-success (json)
  "Decode InterruptSuccess from JSON into (:arm ARM :value V).
THE ARM IS WHAT THE STOP DID, so each outcome is its own arm; `nothing_running'
is one of them, not a failure smuggled into success."
  (let ((message "InterruptSuccess"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(interruptedTurn interruptedDetached nothingRunning mergeQueueOffered
                    rolledBackUnanswered interruptedRevisions turnStillRunning))
    (zettel-workspace-wire-verbs--decode-oneof
     message "outcome" json
     (list (list 'interruptedTurn :interrupted-turn
                 #'zettel-workspace-wire-decode-interrupt-interrupted-turn)
           (list 'interruptedDetached :interrupted-detached
                 #'zettel-workspace-wire-decode-interrupt-interrupted-detached)
           (list 'nothingRunning :nothing-running
                 #'zettel-workspace-wire-decode-interrupt-nothing-running)
           (list 'mergeQueueOffered :merge-queue-offered
                 (zettel-workspace-wire-verbs--empty-arm "InterruptMergeQueueOffered"))
           (list 'rolledBackUnanswered :rolled-back-unanswered
                 #'zettel-workspace-wire-decode-interrupt-rolled-back-unanswered)
           (list 'interruptedRevisions :interrupted-revisions
                 #'zettel-workspace-wire-decode-interrupt-interrupted-revisions)
           (list 'turnStillRunning :turn-still-running
                 #'zettel-workspace-wire-decode-interrupt-turn-still-running)))))

(defun zettel-workspace-wire-decode-interrupt-confirm-required (json)
  "Decode InterruptConfirmRequired from JSON into a plist (`:live-agent-count').
LIVE-AGENT-COUNT is how many live detached agents a turn stop would also end."
  (let ((message "InterruptConfirmRequired"))
    (zettel-workspace-wire-verbs--check-keys message json '(liveAgentCount))
    (list :live-agent-count
          (zettel-workspace-wire--decode-int64 message 'liveAgentCount json))))

(defun zettel-workspace-wire-decode-interrupt-unknown-workspace (json)
  "Decode InterruptUnknownWorkspace from JSON.  Empty: the workspace id is not
in the daemon's registry."
  (zettel-workspace-wire-verbs--decode-empty "InterruptUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-interrupt-workspace-ref-mismatch (json)
  "Decode InterruptWorkspaceRefMismatch from JSON into a plist (`:registry-dir').
The echoed dir disagrees with the registry's dir for this id."
  (let ((message "InterruptWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir
          (zettel-workspace-wire-verbs--decode-string message 'registryDir json))))

(defun zettel-workspace-wire-decode-interrupt-transferring-away (json)
  "Decode InterruptTransferringAway from JSON into a plist (`:address').
This daemon released the workspace to a successor; dial `address'."
  (let ((message "InterruptTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address
          (zettel-workspace-wire-verbs--decode-string message 'address json))))

(defun zettel-workspace-wire-decode-interrupt-not-yet-adopted (json)
  "Decode InterruptNotYetAdopted from JSON into (:address A).
A joining daemon has not adopted this workspace yet; A is the daemon
serving it meanwhile, nil when none does."
  (zettel-workspace-wire-decode-not-yet-adopted "InterruptNotYetAdopted" json))

(defun zettel-workspace-wire-decode-interrupt-not-detached-work (json)
  "Decode InterruptNotDetachedWork from JSON.  Empty: the FeedId names no
detached item."
  (zettel-workspace-wire-verbs--decode-empty "InterruptNotDetachedWork" json))

(defun zettel-workspace-wire-decode-interrupt-not-merge-tab (json)
  "Decode InterruptNotMergeTab from JSON.  Empty: the FeedId names no merge
bubble tab whose agent is running."
  (zettel-workspace-wire-verbs--decode-empty "InterruptNotMergeTab" json))

(defun zettel-workspace-wire-decode-interrupt-no-session (json)
  "Decode InterruptNoSession from JSON.  Empty: the workspace has no session to
interrupt."
  (zettel-workspace-wire-verbs--decode-empty "InterruptNoSession" json))

(defun zettel-workspace-wire-decode-interrupt-shim-refused (json)
  "Decode InterruptShimRefused from JSON into a plist (`:detail').
DETAIL is the shim's own account of the refusal."
  (zettel-workspace-wire-verbs--decode-detail "InterruptShimRefused" json))

(defun zettel-workspace-wire-decode-interrupt-error (json)
  "Decode InterruptError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset kind is a contract breach and an arm
this codec does not know is refused as an unknown field.  The oneof is
spelled `:cause' so `verbs.el's' arm-generic refusal handling reads it
with the same accessor every other verb's error uses."
  (let ((message "InterruptError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(confirmRequired unknownWorkspace workspaceRefMismatch
                    transferringAway notYetAdopted notDetachedWork noSession
                    shimRefused notMergeTab))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "kind" json
           (list (list 'confirmRequired :confirm-required
                       #'zettel-workspace-wire-decode-interrupt-confirm-required)
                 (list 'unknownWorkspace :unknown-workspace
                       #'zettel-workspace-wire-decode-interrupt-unknown-workspace)
                 (list 'workspaceRefMismatch :workspace-ref-mismatch
                       #'zettel-workspace-wire-decode-interrupt-workspace-ref-mismatch)
                 (list 'transferringAway :transferring-away
                       #'zettel-workspace-wire-decode-interrupt-transferring-away)
                 (list 'notYetAdopted :not-yet-adopted
                       #'zettel-workspace-wire-decode-interrupt-not-yet-adopted)
                 (list 'notDetachedWork :not-detached-work
                       #'zettel-workspace-wire-decode-interrupt-not-detached-work)
                 (list 'noSession :no-session
                       #'zettel-workspace-wire-decode-interrupt-no-session)
                 (list 'shimRefused :shim-refused
                       #'zettel-workspace-wire-decode-interrupt-shim-refused)
                 (list 'notMergeTab :not-merge-tab
                       #'zettel-workspace-wire-decode-interrupt-not-merge-tab))))))

(defun zettel-workspace-wire-decode-interrupt-response (json)
  "Decode InterruptResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "InterruptResponse" json
   #'zettel-workspace-wire-decode-interrupt-success
   #'zettel-workspace-wire-decode-interrupt-error))

;;;; ---- SelectFeedRow --------------------------------------------------
;;
;; Moving the feed's selection.  THE ARM IS THE MOVE on the request: Emacs
;; steps through the turn boundaries -- the prompts a rollback can reach and
;; the final responses, together (`M-s-j' / `M-s-k') -- or clears the
;; selection (escape twice).  The daemon owns the ordered rows and the selection, computes where
;; a step lands, pushes the result to the webapp and to Emacs's host watch,
;; and acks it here.  THE ARM IS THE OUTCOME on the success.  See
;; endpoint_select_feed_row.proto.  The webapp's own `left_view' move is
;; never sent from Emacs, so it has no elisp spelling.

(defconst zettel-workspace-wire-select-feed-row-directions
  '((:older . "SELECT_FEED_ROW_DIRECTION_OLDER")
    (:newer . "SELECT_FEED_ROW_DIRECTION_NEWER"))
  "The SelectFeedRowDirection vocabulary Emacs sends, keyword to wire name.
UNSPECIFIED is deliberately ABSENT: a request carrying it is refused as
InvalidArgument, so the zero value has no elisp spelling to reach for by
accident.")

(defun zettel-workspace-wire-encode-select-feed-row-direction (value)
  "Encode the SelectFeedRowDirection keyword VALUE as its protojson enum name.
The vocabulary is closed; an unknown keyword — `:unspecified' in
particular — is refused before the request is built."
  (let ((name (cdr (assq value zettel-workspace-wire-select-feed-row-directions))))
    (unless name
      (zettel-workspace-wire-verbs--fail "SelectFeedRowStep" "direction" "unknown direction"))
    name))

(defun zettel-workspace-wire-encode-select-feed-row-step (value)
  "Encode SelectFeedRowStep from plist VALUE (:direction K).
The direction is REQUIRED: a step names which way it moves."
  (list (cons 'direction
              (zettel-workspace-wire-encode-select-feed-row-direction
               (zettel-workspace-wire-verbs--require "SelectFeedRowStep" "direction"
                                                (plist-get value :direction))))))

(defun zettel-workspace-wire-encode-select-feed-row-clear (_value)
  "Encode the empty SelectFeedRowClear.  Presence IS the dismissal."
  nil)

(defun zettel-workspace-wire-encode-select-feed-row-request-workspace (ref)
  "Encode SelectFeedRowRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-select-feed-row-request-move (value)
  "Encode SelectFeedRowRequest's `move' oneof from VALUE.
VALUE is (:arm KEYWORD :value V), KEYWORD `:turn-boundary' (V a step
plist) or `:clear' (V nil)."
  (zettel-workspace-wire-verbs--encode-oneof
   "SelectFeedRowRequest" "move" value
   (list (list :turn-boundary 'turnBoundary #'zettel-workspace-wire-encode-select-feed-row-step)
         (list :clear 'clear #'zettel-workspace-wire-encode-select-feed-row-clear))))

(defun zettel-workspace-wire-encode-select-feed-row-request (request)
  "Encode SelectFeedRowRequest from plist REQUEST (:workspace REF :move MOVE).
Both are required: the workspace is the daemon-minted echo token naming
WHICH workspace's selection to change, and the move says what to do to
it.  An incomplete request errors here rather than reaching the wire."
  (let ((message "SelectFeedRowRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-select-feed-row-request-workspace
                 (zettel-workspace-wire-verbs--require message "workspace"
                                                  (plist-get request :workspace))))
          (zettel-workspace-wire-encode-select-feed-row-request-move
           (zettel-workspace-wire-verbs--require message "move" (plist-get request :move))))))

(defun zettel-workspace-wire-decode-feed-selection-row-viewport (json)
  "Decode FeedSelectionRowViewport from JSON into (:viewport VP).
VP is (:arm ARM :value V), and ARM is `:center' (a step from Emacs),
`:hold' (a click in the webapp), `:reveal' (a click on a label a prompt
answers, V being (:entry-label LABEL)) or `:reveal-node' (a click on a
prompt's entry, V being (:label LABEL), the response node it answers);
exactly one is set.  `:center' and `:hold' carry a nil V."
  (let ((message "FeedSelectionRowViewport"))
    (zettel-workspace-wire-verbs--check-keys message json '(center hold reveal revealNode))
    (list :viewport
          (zettel-workspace-wire-verbs--decode-oneof
           message "viewport" json
           (list (list 'center :center
                       (zettel-workspace-wire-verbs--empty-arm "FeedSelectionRowViewportCenter"))
                 (list 'hold :hold
                       (zettel-workspace-wire-verbs--empty-arm "FeedSelectionRowViewportHold"))
                 (list 'reveal :reveal
                       #'zettel-workspace-wire-decode-feed-selection-row-viewport-reveal)
                 (list 'revealNode :reveal-node
                       #'zettel-workspace-wire-decode-feed-selection-row-viewport-reveal-node))))))

(defun zettel-workspace-wire-decode-feed-selection-row-viewport-reveal (json)
  "Decode FeedSelectionRowViewportReveal from JSON into (:entry-label LABEL)."
  (let ((message "FeedSelectionRowViewportReveal"))
    (zettel-workspace-wire-verbs--check-keys message json '(entryLabel))
    (list :entry-label (zettel-workspace-wire-verbs--decode-string message 'entryLabel json))))

(defun zettel-workspace-wire-decode-feed-selection-row-viewport-reveal-node (json)
  "Decode FeedSelectionRowViewportRevealNode from JSON into (:label LABEL).
The label is never empty."
  (let ((message "FeedSelectionRowViewportRevealNode"))
    (zettel-workspace-wire-verbs--check-keys message json '(label))
    (list :label (zettel-workspace-wire-verbs--decode-required-string message 'label json))))

(defun zettel-workspace-wire-decode-feed-selection-row (message json)
  "Decode the selected-row MESSAGE from JSON into (:row FEEDID :viewport VP).
MESSAGE is `FeedSelectionResponse', `FeedSelectionPrompt' or
`FeedSelectionBubble'.  The row and the viewport are REQUIRED: a
selection that names no row, or does not say what the viewport does
about it, is a contract breach.  VP is the decoded
`FeedSelectionRowViewport'."
  (zettel-workspace-wire-verbs--check-keys message json '(row viewport))
  (list :row (zettel-workspace-wire-verbs--decode-required-message
              message 'row json #'zettel-workspace-wire-decode-feed-id)
        :viewport (zettel-workspace-wire-verbs--decode-required-message
                   message 'viewport json
                   #'zettel-workspace-wire-decode-feed-selection-row-viewport)))

(defun zettel-workspace-wire-decode-feed-selection-none (json)
  "Decode FeedSelectionNone from JSON into (:viewport (:arm ARM :value nil)).
ARM is `:return-to-tail', `:stay' or `:hold'; exactly one is set."
  (let ((message "FeedSelectionNone"))
    (zettel-workspace-wire-verbs--check-keys message json '(returnToTail stay hold))
    (list :viewport
          (zettel-workspace-wire-verbs--decode-oneof
           message "viewport" json
           (list (list 'returnToTail :return-to-tail
                       (zettel-workspace-wire-verbs--empty-arm "FeedSelectionNoneReturnToTail"))
                 (list 'stay :stay
                       (zettel-workspace-wire-verbs--empty-arm "FeedSelectionNoneStay"))
                 (list 'hold :hold
                       (zettel-workspace-wire-verbs--empty-arm "FeedSelectionNoneHold")))))))

(defun zettel-workspace-wire-decode-feed-selection (json)
  "Decode frontend.v1.FeedSelection from JSON into (:arm ARM :value V).
ARM is `:none' (V the none plist), `:response', `:prompt' or `:bubble'
\(V (:row ID))."
  (let ((message "FeedSelection"))
    (zettel-workspace-wire-verbs--check-keys message json '(none response prompt bubble))
    (zettel-workspace-wire-verbs--decode-oneof
     message "selection" json
     (list (list 'none :none #'zettel-workspace-wire-decode-feed-selection-none)
           (list 'response :response
                 (lambda (v) (zettel-workspace-wire-decode-feed-selection-row
                              "FeedSelectionResponse" v)))
           (list 'prompt :prompt
                 (lambda (v) (zettel-workspace-wire-decode-feed-selection-row
                              "FeedSelectionPrompt" v)))
           (list 'bubble :bubble
                 (lambda (v) (zettel-workspace-wire-decode-feed-selection-row
                              "FeedSelectionBubble" v)))))))

(defun zettel-workspace-wire-decode-select-feed-row-success-selected (json)
  "Decode SelectFeedRowSuccessSelected from JSON into (:selection SEL).
The selection is REQUIRED: a selected outcome names what is selected."
  (let ((message "SelectFeedRowSuccessSelected"))
    (zettel-workspace-wire-verbs--check-keys message json '(selection))
    (list :selection (zettel-workspace-wire-verbs--decode-required-message
                      message 'selection json #'zettel-workspace-wire-decode-feed-selection))))

(defun zettel-workspace-wire-decode-select-feed-row-success (json)
  "Decode SelectFeedRowSuccess from JSON into (:outcome (:arm ARM :value V)).
ARM is `:selected' (V (:selection SEL)), `:nothing-selectable' or `:none'
\(V nil).  THE ARM IS THE OUTCOME, so an unset outcome is a contract breach."
  (let ((message "SelectFeedRowSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(selected nothingSelectable none))
    (list :outcome
          (zettel-workspace-wire-verbs--decode-oneof
           message "outcome" json
           (list (list 'selected :selected
                       #'zettel-workspace-wire-decode-select-feed-row-success-selected)
                 (list 'nothingSelectable :nothing-selectable
                       (zettel-workspace-wire-verbs--empty-arm "SelectFeedRowSuccessNothingSelectable"))
                 (list 'none :none
                       (zettel-workspace-wire-verbs--empty-arm "SelectFeedRowSuccessNone")))))))

(defun zettel-workspace-wire-decode-select-feed-row-error (json)
  "Decode SelectFeedRowError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach and an arm
this codec does not know is refused as an unknown field."
  (let ((message "SelectFeedRowError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted
                    notSelectable))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (append (zettel-workspace-wire-verbs--handover-arms "SelectFeedRow")
                   (list (list 'notSelectable :not-selectable
                               #'zettel-workspace-wire-decode-select-feed-row-not-selectable)))))))

(defun zettel-workspace-wire-decode-select-feed-row-not-selectable (json)
  "Decode SelectFeedRowNotSelectable from JSON into (:row FEEDID).
The clicked row the daemon does not deem selectable, echoed.  Emacs never
sends a click, but its decoder knows every arm the contract has."
  (let ((message "SelectFeedRowNotSelectable"))
    (zettel-workspace-wire-verbs--check-keys message json '(row))
    (list :row (zettel-workspace-wire-verbs--decode-required-message
                message 'row json #'zettel-workspace-wire-decode-feed-id))))

(defun zettel-workspace-wire-decode-select-feed-row-response (json)
  "Decode SelectFeedRowResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "SelectFeedRowResponse" json
   #'zettel-workspace-wire-decode-select-feed-row-success
   #'zettel-workspace-wire-decode-select-feed-row-error))

;;;; ---- OpenFeedImage ---------------------------------------------------
;;
;; Open one image large over a workspace's feed.  Emacs sends only the
;; `composer' arm: an image in its input window, by the ImageBlock the
;; composer would submit.  See endpoint_open_feed_image.proto.

(defun zettel-workspace-wire-encode-open-feed-image-composer (value)
  "Encode OpenFeedImageComposer from VALUE (:image IMAGEBLOCK)."
  (list (cons 'image (zettel-workspace-wire-encode-image-block
                      (zettel-workspace-wire-verbs--require "OpenFeedImageComposer" "image"
                                                      (plist-get value :image))))))

(defun zettel-workspace-wire-encode-open-feed-image-request (request)
  "Encode OpenFeedImageRequest from plist REQUEST (:workspace REF :image IMAGE).
IMAGE is (:arm :composer :value (:image IMAGEBLOCK)).  Both are required:
the workspace names whose feed the image opens over, and the image is what
opens."
  (let ((message "OpenFeedImageRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-workspace-ref
                 (zettel-workspace-wire-verbs--require message "workspace" (plist-get request :workspace))))
          (zettel-workspace-wire-verbs--encode-oneof
           message "image"
           (zettel-workspace-wire-verbs--require message "image" (plist-get request :image))
           (list (list :composer 'composer #'zettel-workspace-wire-encode-open-feed-image-composer))))))

(defun zettel-workspace-wire-decode-open-feed-image-error (json)
  "Decode OpenFeedImageError from JSON into (:cause (:arm ARM :value V)).
Beside the four handover arms, `:unservable' (V (:detail STRING)) and
`:not-drawn' (V (:src STRING))."
  (let ((message "OpenFeedImageError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted
                    unservable notDrawn))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (append (zettel-workspace-wire-verbs--handover-arms "OpenFeedImage")
                   (list (list 'unservable :unservable
                               (lambda (v) (zettel-workspace-wire-verbs--decode-detail "OpenFeedImageUnservable" v)))
                         (list 'notDrawn :not-drawn
                               (lambda (v)
                                 (zettel-workspace-wire-verbs--check-keys "OpenFeedImageNotDrawn" v '(src))
                                 (list :src (zettel-workspace-wire-verbs--decode-string
                                             "OpenFeedImageNotDrawn" 'src v))))))))))

(defun zettel-workspace-wire-decode-open-feed-image-response (json)
  "Decode OpenFeedImageResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "OpenFeedImageResponse" json
   (zettel-workspace-wire-verbs--empty-arm "OpenFeedImageSuccess")
   #'zettel-workspace-wire-decode-open-feed-image-error))

;;;; ---- ReportUnconfiguredFeature --------------------------------------
;;
;; Say a workspace met a feature the user has not configured, so the
;; daemon's Configuration Monitor tells it.  Emacs reports two features: the
;; `multi_repo_root' a command refused for want of `MULTI_REPO_ROOT', and the
;; `chesscom_features' a command refused while `ZETTEL_CHESSCOM' is off.  See
;; endpoint_report_unconfigured_feature.proto and unconfigured_feature.proto.

(defun zettel-workspace-wire-encode-unconfigured-multi-repo-root (value)
  "Encode UnconfiguredMultiRepoRoot from VALUE (:refused STRING)."
  (list (cons 'refused (zettel-workspace-wire-verbs--require "UnconfiguredMultiRepoRoot" "refused"
                                                       (plist-get value :refused)))))

(defun zettel-workspace-wire-encode-unconfigured-chesscom-features (value)
  "Encode UnconfiguredChesscomFeatures from VALUE (:refused STRING)."
  (list (cons 'refused (zettel-workspace-wire-verbs--require "UnconfiguredChesscomFeatures" "refused"
                                                       (plist-get value :refused)))))

(defun zettel-workspace-wire-encode-report-unconfigured-feature-request (request)
  "Encode ReportUnconfiguredFeatureRequest from REQUEST.
REQUEST is (:workspace REF :feature FEATURE), FEATURE being
\(:arm ARM :value (:refused STRING)), ARM being `:multi-repo-root\=' or
`:chesscom-features\='.  Both are required."
  (let ((message "ReportUnconfiguredFeatureRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-workspace-ref
                 (zettel-workspace-wire-verbs--require message "workspace" (plist-get request :workspace))))
          (cons 'feature
                (list (zettel-workspace-wire-verbs--encode-oneof
                       "UnconfiguredFeature" "feature"
                       (zettel-workspace-wire-verbs--require message "feature" (plist-get request :feature))
                       (list (list :multi-repo-root 'multiRepoRoot
                                   #'zettel-workspace-wire-encode-unconfigured-multi-repo-root)
                             (list :chesscom-features 'chesscomFeatures
                                   #'zettel-workspace-wire-encode-unconfigured-chesscom-features))))))))

(defun zettel-workspace-wire-decode-report-unconfigured-feature-error (json)
  "Decode ReportUnconfiguredFeatureError from JSON.
The answer is (:cause (:arm ARM :value V)); its arms are the four
handover arms."
  (let ((message "ReportUnconfiguredFeatureError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (zettel-workspace-wire-verbs--handover-arms "ReportUnconfiguredFeature")))))

(defun zettel-workspace-wire-decode-report-unconfigured-feature-response (json)
  "Decode ReportUnconfiguredFeatureResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "ReportUnconfiguredFeatureResponse" json
   (zettel-workspace-wire-verbs--empty-arm "ReportUnconfiguredFeatureSuccess")
   #'zettel-workspace-wire-decode-report-unconfigured-feature-error))

;;;; ---- ReportComposerEntries ------------------------------------------
;;
;; The composer's entry labels and the one point is on.  The daemon answers
;; with state on the feed and host watches, never in the success.  See
;; endpoint_report_composer_entries.proto.

(defun zettel-workspace-wire-encode-report-composer-entries-request (request)
  "Encode ReportComposerEntriesRequest from plist REQUEST.
\(:workspace REF :labels LABELS :at-point AT :edits N): LABELS the composer's
entry labels in order, AT which entry point is on, (:arm :entry :value (:label
L)) or (:arm :none), N how many text edits the composer has had.  REF and AT
are required; N defaults to 0."
  (let ((message "ReportComposerEntriesRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-workspace-ref
                 (zettel-workspace-wire-verbs--require message "workspace" (plist-get request :workspace))))
          (cons 'labels (vconcat (plist-get request :labels)))
          (cons 'edits (or (plist-get request :edits) 0))
          (cons 'atPoint
                (list (zettel-workspace-wire-verbs--encode-oneof
                       "ComposerEntryAtPoint" "at"
                       (zettel-workspace-wire-verbs--require message "at_point" (plist-get request :at-point))
                       (list (list :none 'none #'ignore)
                             (list :entry 'entry
                                   (lambda (v)
                                     (list (cons 'label (zettel-workspace-wire-verbs--require-string
                                                         "ComposerEntryAtPointEntry" "label"
                                                         (plist-get v :label)))))))))))))

(defun zettel-workspace-wire-decode-report-composer-entries-response (json)
  "Decode ReportComposerEntriesResponse from JSON into (:arm ARM :value V).
The success is empty; the error is one of the four handover arms."
  (zettel-workspace-wire-verbs--decode-result
   "ReportComposerEntriesResponse" json
   (zettel-workspace-wire-verbs--empty-arm "ReportComposerEntriesSuccess")
   (lambda (v)
     (zettel-workspace-wire-verbs--check-keys
      "ReportComposerEntriesError" v '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted))
     (list :cause (zettel-workspace-wire-verbs--decode-oneof
                   "ReportComposerEntriesError" "cause" v
                   (zettel-workspace-wire-verbs--handover-arms "ReportComposerEntries"))))))

;;;; ---- FindEntryNeighbor ----------------------------------------------
;;
;; The label a line opened beside an entry line answers.  See
;; endpoint_find_entry_neighbor.proto.

(defun zettel-workspace-wire-encode-find-entry-neighbor-request (request)
  "Encode FindEntryNeighborRequest from plist REQUEST.
\(:workspace REF :label LABEL :direction DIRECTION): DIRECTION (:arm :next)
for the node below (`o'), (:arm :previous) for the node above (`O'),
\(:arm :following) for the node read after it (`C-i'), or (:arm :enclosing) for
the node `C-o' steps out to.  All three keys are required."
  (let ((message "FindEntryNeighborRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-workspace-ref
                 (zettel-workspace-wire-verbs--require message "workspace" (plist-get request :workspace))))
          (cons 'label (zettel-workspace-wire-verbs--require-string message "label" (plist-get request :label)))
          (cons 'direction
                (list (zettel-workspace-wire-verbs--encode-oneof
                       "EntryNeighborDirection" "way"
                       (zettel-workspace-wire-verbs--require message "direction" (plist-get request :direction))
                       (list (list :next 'next #'ignore)
                             (list :previous 'previous #'ignore)
                             (list :following 'following #'ignore)
                             (list :enclosing 'enclosing #'ignore))))))))

(defun zettel-workspace-wire-decode-find-entry-neighbor-response (json)
  "Decode FindEntryNeighborResponse from JSON into (:arm ARM :value V).
The success is (:neighbor (:arm :found :value (:label L)) or (:arm :none
:value nil)); the error one of the four handover arms."
  (zettel-workspace-wire-verbs--decode-result
   "FindEntryNeighborResponse" json
   (lambda (v)
     (zettel-workspace-wire-verbs--check-keys "FindEntryNeighborSuccess" v '(found none))
     (list :neighbor
           (zettel-workspace-wire-verbs--decode-oneof
            "FindEntryNeighborSuccess" "neighbor" v
            (list (list 'found :found
                        (lambda (found)
                          (zettel-workspace-wire-verbs--check-keys "FindEntryNeighborFound" found '(label))
                          (list :label (zettel-workspace-wire-verbs--decode-required-string
                                        "FindEntryNeighborFound" 'label found))))
                  (list 'none :none (zettel-workspace-wire-verbs--empty-arm "FindEntryNeighborNone"))))))
   (lambda (v)
     (zettel-workspace-wire-verbs--check-keys
      "FindEntryNeighborError" v '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted))
     (list :cause (zettel-workspace-wire-verbs--decode-oneof
                   "FindEntryNeighborError" "cause" v
                   (zettel-workspace-wire-verbs--handover-arms "FindEntryNeighbor"))))))

;;;; ---- Rollback: the shared token ------------------------------------
;;
;; See rollback.proto.  The token is OPAQUE: decoded from a PlanRollback
;; plan and handed back to RollBack unchanged, never built by Emacs.

(defun zettel-workspace-wire-decode-rollback-token (json)
  "Decode RollbackToken from JSON into (:value STRING).
The value is REQUIRED: a plan without a token cannot be confirmed."
  (let ((message "RollbackToken"))
    (zettel-workspace-wire-verbs--check-keys message json '(value))
    (list :value (zettel-workspace-wire-verbs--decode-required-string message 'value json))))

(defun zettel-workspace-wire-encode-rollback-token (token)
  "Encode RollbackToken from TOKEN, the plist a plan decoded, verbatim."
  (list (cons 'value (zettel-workspace-wire-verbs--require-string
                      "RollbackToken" "value" (plist-get token :value)))))

;;;; ---- PlanRollback ---------------------------------------------------
;;
;; Say what a rollback would do, for the user to confirm.  THE ARM IS THE
;; FILES CHOICE on the request and THE ARM IS THE OUTCOME on the success.
;; See endpoint_plan_rollback.proto.

(defun zettel-workspace-wire-encode-plan-rollback-empty-files (_value)
  "Encode the empty PlanRollbackKeepFiles / PlanRollbackRestoreFiles arm."
  nil)

(defun zettel-workspace-wire-encode-plan-rollback-request-files (value)
  "Encode PlanRollbackRequest's `files' oneof from VALUE.
VALUE is (:arm KEYWORD :value nil), KEYWORD `:keep-files' or
`:restore-files'."
  (zettel-workspace-wire-verbs--encode-oneof
   "PlanRollbackRequest" "files" value
   (list (list :keep-files 'keepFiles #'zettel-workspace-wire-encode-plan-rollback-empty-files)
         (list :restore-files 'restoreFiles #'zettel-workspace-wire-encode-plan-rollback-empty-files))))

(defun zettel-workspace-wire-encode-plan-rollback-request (request)
  "Encode PlanRollbackRequest from plist REQUEST.
\(:workspace REF :files FILES :prompt FEEDID-or-nil).  REF and FILES are
required; an incomplete request errors here rather than reaching the wire.
PROMPT names the prompt to roll back to, echoed exactly as
ListRollbackPrompts served it; nil leaves it unset (the selected prompt,
else the latest)."
  (let ((message "PlanRollbackRequest")
        (prompt (plist-get request :prompt)))
    (append
     (list (cons 'workspace
                 (zettel-workspace-wire-encode-workspace-ref
                  (zettel-workspace-wire-verbs--require message "workspace"
                                                   (plist-get request :workspace))))
           (zettel-workspace-wire-encode-plan-rollback-request-files
            (zettel-workspace-wire-verbs--require message "files" (plist-get request :files))))
     (when prompt
       (list (cons 'prompt (zettel-workspace-wire-encode-feed-id prompt)))))))

(defun zettel-workspace-wire-decode-rollback-plan-target (json)
  "Decode RollbackPlanTarget from JSON into a plist.
\(:chosen ARM :excerpt STRING :prompts-dropped N), ARM `:selected',
`:latest' or `:named'; exactly one is set."
  (let ((message "RollbackPlanTarget"))
    (zettel-workspace-wire-verbs--check-keys message json '(selected latest named excerpt promptsDropped))
    (list :chosen (plist-get
                   (zettel-workspace-wire-verbs--decode-oneof
                    message "chosen" json
                    (list (list 'selected :selected
                                (zettel-workspace-wire-verbs--empty-arm "RollbackPlanTargetSelected"))
                          (list 'latest :latest
                                (zettel-workspace-wire-verbs--empty-arm "RollbackPlanTargetLatest"))
                          (list 'named :named
                                (zettel-workspace-wire-verbs--empty-arm "RollbackPlanTargetNamed"))))
                   :arm)
          :excerpt (zettel-workspace-wire-verbs--decode-string message 'excerpt json)
          :prompts-dropped (zettel-workspace-wire--decode-uint32 message 'promptsDropped json))))

(defun zettel-workspace-wire-decode-rollback-plan-cancel-detached (json)
  "Decode RollbackPlanCancelDetached from JSON into (:items N)."
  (let ((message "RollbackPlanCancelDetached"))
    (zettel-workspace-wire-verbs--check-keys message json '(items))
    (list :items (zettel-workspace-wire--decode-uint32 message 'items json))))

(defun zettel-workspace-wire-decode-rollback-plan-files-restored (json)
  "Decode RollbackPlanFilesRestored from JSON into (:cancel-detached C-or-nil)."
  (let ((message "RollbackPlanFilesRestored"))
    (zettel-workspace-wire-verbs--check-keys message json '(cancelDetached))
    (list :cancel-detached
          (zettel-workspace-wire-verbs--decode-optional-message
           message 'cancelDetached json
           #'zettel-workspace-wire-decode-rollback-plan-cancel-detached))))

(defun zettel-workspace-wire-decode-rollback-plan-files (json)
  "Decode RollbackPlanFiles from JSON into (:arm ARM :value V).
ARM is `:kept' (V nil) or `:restored' (V the restored plist)."
  (let ((message "RollbackPlanFiles"))
    (zettel-workspace-wire-verbs--check-keys message json '(kept restored))
    (zettel-workspace-wire-verbs--decode-oneof
     message "files" json
     (list (list 'kept :kept
                 (zettel-workspace-wire-verbs--empty-arm "RollbackPlanFilesKept"))
           (list 'restored :restored #'zettel-workspace-wire-decode-rollback-plan-files-restored)))))

(defun zettel-workspace-wire-decode-rollback-plan-drop-queued (json)
  "Decode RollbackPlanDropQueued from JSON into (:prompts N)."
  (let ((message "RollbackPlanDropQueued"))
    (zettel-workspace-wire-verbs--check-keys message json '(prompts))
    (list :prompts (zettel-workspace-wire--decode-uint32 message 'prompts json))))

(defun zettel-workspace-wire-decode-rollback-plan (json)
  "Decode RollbackPlan from JSON into a plist.
\(:token TOKEN :target TARGET :files FILES :interrupt BOOL :drop-queued D).
TOKEN, TARGET and FILES are required.  `interrupt' is an OPTIONAL EMPTY
message, so its PRESENCE is the fact: t when set, nil when unset.
`drop_queued' is nil when unset."
  (let ((message "RollbackPlan"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(token target files interrupt dropQueued))
    (list :token (zettel-workspace-wire-verbs--decode-required-message
                  message 'token json #'zettel-workspace-wire-decode-rollback-token)
          :target (zettel-workspace-wire-verbs--decode-required-message
                   message 'target json #'zettel-workspace-wire-decode-rollback-plan-target)
          :files (zettel-workspace-wire-verbs--decode-required-message
                  message 'files json #'zettel-workspace-wire-decode-rollback-plan-files)
          :interrupt (and (zettel-workspace-wire-verbs--decode-optional-message
                           message 'interrupt json
                           (lambda (v)
                             (zettel-workspace-wire-verbs--decode-empty "RollbackPlanInterrupt" v)
                             t))
                          t)
          :drop-queued (zettel-workspace-wire-verbs--decode-optional-message
                        message 'dropQueued json
                        #'zettel-workspace-wire-decode-rollback-plan-drop-queued))))

(defun zettel-workspace-wire-decode-plan-rollback-success (json)
  "Decode PlanRollbackSuccess from JSON into (:outcome (:arm ARM :value V)).
ARM is `:plan' (V the plan plist) or `:nothing-to-roll-back' (V nil)."
  (let ((message "PlanRollbackSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(plan nothingToRollBack))
    (list :outcome
          (zettel-workspace-wire-verbs--decode-oneof
           message "outcome" json
           (list (list 'plan :plan #'zettel-workspace-wire-decode-rollback-plan)
                 (list 'nothingToRollBack :nothing-to-roll-back
                       (zettel-workspace-wire-verbs--empty-arm "PlanRollbackNothingToRollBack")))))))

(defun zettel-workspace-wire-verbs--decode-detail (message json)
  "Decode MESSAGE, which carries only its `detail' sentence, from JSON.
Returns (:detail DETAIL)."
  (zettel-workspace-wire-verbs--check-keys message json '(detail))
  (list :detail (zettel-workspace-wire-verbs--decode-string message 'detail json)))

(defun zettel-workspace-wire-verbs--decode-registry-dir (message json)
  "Decode the workspace-ref-mismatch MESSAGE from JSON into (:registry-dir)."
  (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
  (list :registry-dir (zettel-workspace-wire-verbs--decode-string message 'registryDir json)))

(defun zettel-workspace-wire-verbs--decode-address (message json)
  "Decode the transferring-away MESSAGE from JSON into (:address)."
  (zettel-workspace-wire-verbs--check-keys message json '(address))
  (list :address (zettel-workspace-wire-verbs--decode-string message 'address json)))

(defun zettel-workspace-wire-verbs--decode-vendor-message (message json)
  "Decode the vendor-refusal MESSAGE from JSON into (:vendor-message)."
  (zettel-workspace-wire-verbs--check-keys message json '(vendorMessage))
  (list :vendor-message (zettel-workspace-wire-verbs--decode-string message 'vendorMessage json)))

(defun zettel-workspace-wire-verbs--handover-arms (prefix)
  "Return the four cross-cutting refusal arms, their messages named PREFIX*.
`unknown_workspace', `workspace_ref_mismatch', `transferring_away' and
`not_yet_adopted', as `zettel-workspace-wire-verbs--decode-oneof' arms."
  (list (list 'unknownWorkspace :unknown-workspace
              (zettel-workspace-wire-verbs--empty-arm (concat prefix "UnknownWorkspace")))
        (list 'workspaceRefMismatch :workspace-ref-mismatch
              (lambda (json) (zettel-workspace-wire-verbs--decode-registry-dir
                              (concat prefix "WorkspaceRefMismatch") json)))
        (list 'transferringAway :transferring-away
              (lambda (json) (zettel-workspace-wire-verbs--decode-address
                              (concat prefix "TransferringAway") json)))
        (list 'notYetAdopted :not-yet-adopted
              (zettel-workspace-wire-verbs--not-yet-adopted-arm (concat prefix "NotYetAdopted")))))

(defun zettel-workspace-wire-decode-plan-rollback-prompt-not-reachable (json)
  "Decode PlanRollbackPromptNotReachable from JSON into (:prompt FEEDID).
The prompt the request named, which a rollback can no longer reach."
  (let ((message "PlanRollbackPromptNotReachable"))
    (zettel-workspace-wire-verbs--check-keys message json '(prompt))
    (list :prompt (zettel-workspace-wire-verbs--decode-required-message
                   message 'prompt json #'zettel-workspace-wire-decode-feed-id))))

(defun zettel-workspace-wire-decode-plan-rollback-error (json)
  "Decode PlanRollbackError from JSON into (:cause (:arm ARM :value V))."
  (let ((message "PlanRollbackError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted
                    promptNotReachable))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (append (zettel-workspace-wire-verbs--handover-arms "PlanRollback")
                   (list (list 'promptNotReachable :prompt-not-reachable
                               #'zettel-workspace-wire-decode-plan-rollback-prompt-not-reachable)))))))

(defun zettel-workspace-wire-decode-plan-rollback-response (json)
  "Decode PlanRollbackResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "PlanRollbackResponse" json
   #'zettel-workspace-wire-decode-plan-rollback-success
   #'zettel-workspace-wire-decode-plan-rollback-error))

;;;; ---- ListRollbackPrompts --------------------------------------------
;;
;; The prompts a rollback can reach, newest first, for the reader to choose
;; among.  See endpoint_list_rollback_prompts.proto.

(defun zettel-workspace-wire-encode-list-rollback-prompts-request (request)
  "Encode ListRollbackPromptsRequest from plist REQUEST (:workspace REF).
REF is required."
  (list (cons 'workspace
              (zettel-workspace-wire-encode-workspace-ref
               (zettel-workspace-wire-verbs--require "ListRollbackPromptsRequest" "workspace"
                                                (plist-get request :workspace))))))

(defun zettel-workspace-wire-decode-rollback-prompt-entry (json)
  "Decode RollbackPromptEntry from JSON into a plist.
\(:prompt FEEDID :text STRING :sent-at-ms MS-or-nil
:context-tokens N-or-nil :window-fill FILL-or-nil).  PROMPT is required:
it is what a pick hands back to PlanRollback.  TEXT is the prompt in
full.  The figures are nil when unset, never zero; FILL, the context
figure over the topbar chip's window, is set exactly when the context
figure is, and is never outside [0, 1]."
  (let ((message "RollbackPromptEntry"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(prompt text sentAtMs contextTokens windowFill))
    (let ((tokens (zettel-workspace-wire--decode-optional-uint64 message 'contextTokens json))
          (fill (zettel-workspace-wire--decode-optional-double message 'windowFill json)))
      (unless (eq (null tokens) (null fill))
        (zettel-workspace-wire--fail message 'windowFill "set exactly when contextTokens is"))
      (when (and fill (not (<= 0.0 fill 1.0)))
        (zettel-workspace-wire--fail message 'windowFill "outside [0, 1]"))
      (list :prompt (zettel-workspace-wire-verbs--decode-required-message
                     message 'prompt json #'zettel-workspace-wire-decode-feed-id)
            :text (zettel-workspace-wire-verbs--decode-string message 'text json)
            :sent-at-ms (zettel-workspace-wire--decode-optional-int64 message 'sentAtMs json)
            :context-tokens tokens
            :window-fill fill))))

(defun zettel-workspace-wire-decode-list-rollback-prompts-success (json)
  "Decode ListRollbackPromptsSuccess from JSON into (:prompts ENTRIES).
ENTRIES are newest first, possibly none."
  (let ((message "ListRollbackPromptsSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(prompts))
    (list :prompts (zettel-workspace-wire--decode-repeated
                    message 'prompts json #'zettel-workspace-wire-decode-rollback-prompt-entry))))

(defun zettel-workspace-wire-decode-list-rollback-prompts-error (json)
  "Decode ListRollbackPromptsError from JSON into (:cause (:arm ARM :value V))."
  (let ((message "ListRollbackPromptsError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json (zettel-workspace-wire-verbs--handover-arms "ListRollbackPrompts")))))

(defun zettel-workspace-wire-decode-list-rollback-prompts-response (json)
  "Decode ListRollbackPromptsResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "ListRollbackPromptsResponse" json
   #'zettel-workspace-wire-decode-list-rollback-prompts-success
   #'zettel-workspace-wire-decode-list-rollback-prompts-error))

;;;; ---- RollBack -------------------------------------------------------
;;
;; Perform a confirmed plan: the token goes back exactly as PlanRollback
;; served it.  See endpoint_roll_back.proto.

(defun zettel-workspace-wire-encode-roll-back-resend (resend)
  "Encode RollBackResend from plist RESEND.
RESEND is (:idempotency-key KEY :origin KEYWORD :edit EDIT), all required.
EDIT is (:arm :whole :value (:said SAID)), the whole new prompt."
  (let* ((message "RollBackResend")
         (edit (zettel-workspace-wire-verbs--require message "edit" (plist-get resend :edit)))
         (value (plist-get edit :value)))
    (list (cons 'idempotencyKey
                (zettel-workspace-wire-verbs--require message "idempotency_key"
                                                 (plist-get resend :idempotency-key)))
          (cons 'origin
                (zettel-workspace-wire-encode-prompt-origin
                 (zettel-workspace-wire-verbs--require message "origin" (plist-get resend :origin))))
          (pcase (plist-get edit :arm)
            (:whole (cons 'whole
                          (list (cons 'said
                                      (zettel-workspace-wire-encode-user-said
                                       (zettel-workspace-wire-verbs--require
                                        "RollBackResendWhole" "said" (plist-get value :said)))))))
            (other (zettel-workspace-wire-verbs--fail message "edit" (format "unknown edit arm %S" other)))))))

(defun zettel-workspace-wire-encode-roll-back-request (request)
  "Encode RollBackRequest from plist REQUEST (:workspace REF :token TOKEN).
Both are required.  TOKEN is the plan's decoded token, echoed verbatim.
The OPTIONAL :resend is the prompt sent in the rolled-back one's place
\(`zettel-workspace-wire-encode-roll-back-resend'); absent is a plain rollback."
  (let ((message "RollBackRequest"))
    (append
     (list (cons 'workspace
                 (zettel-workspace-wire-encode-workspace-ref
                  (zettel-workspace-wire-verbs--require message "workspace"
                                                   (plist-get request :workspace))))
           (cons 'token
                 (zettel-workspace-wire-encode-rollback-token
                  (zettel-workspace-wire-verbs--require message "token"
                                                   (plist-get request :token)))))
     (when-let* ((resend (plist-get request :resend)))
       (list (cons 'resend (zettel-workspace-wire-encode-roll-back-resend resend)))))))

(defun zettel-workspace-wire-decode-roll-back-files-restored (json)
  "Decode RollBackFilesRestored from JSON into (:files N)."
  (let ((message "RollBackFilesRestored"))
    (zettel-workspace-wire-verbs--check-keys message json '(files))
    (list :files (zettel-workspace-wire--decode-uint32 message 'files json))))

(defun zettel-workspace-wire-decode-roll-back-success (json)
  "Decode RollBackSuccess from JSON into a plist.
\(:prompt SAID :files-restored F-or-nil :resend R-or-nil).  The prompt is
REQUIRED: it is what the composer holds again.  RESEND is the resend's
submission decoded as SubmitPromptResponse, present exactly when the
request carried a resend."
  (let ((message "RollBackSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(prompt filesRestored resend))
    (list :prompt (zettel-workspace-wire-verbs--decode-required-message
                   message 'prompt json #'zettel-workspace-wire-decode-user-said)
          :files-restored (zettel-workspace-wire-verbs--decode-optional-message
                           message 'filesRestored json
                           #'zettel-workspace-wire-decode-roll-back-files-restored)
          :resend (zettel-workspace-wire-verbs--decode-optional-message
                   message 'resend json
                   #'zettel-workspace-wire-decode-submit-prompt-response))))

(defconst zettel-workspace-wire-roll-back-error-own-arms
  '((planStale :plan-stale "RollBackPlanStale")
    (noSession :no-session "RollBackNoSession")
    (promptNotRecorded :prompt-not-recorded "RollBackPromptNotRecorded")
    (unseenPrompt :unseen-prompt "RollBackUnseenPrompt"))
  "RollBackError's own EMPTY cause arms: wire key, keyword, message name.")

(defun zettel-workspace-wire-decode-roll-back-error (json)
  "Decode RollBackError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS WHY.  `files_not_restorable' carries the vendor's message as
\(:vendor-message STRING).  A cut the vendor refuses is no refusal here: it
is judged after the answer, and the daemon draws the prompts back."
  (let ((message "RollBackError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted
                    planStale noSession promptNotRecorded unseenPrompt
                    filesNotRestorable))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (append
            (zettel-workspace-wire-verbs--handover-arms "RollBack")
            (mapcar (lambda (arm)
                      (list (nth 0 arm) (nth 1 arm)
                            (zettel-workspace-wire-verbs--empty-arm (nth 2 arm))))
                    zettel-workspace-wire-roll-back-error-own-arms)
            (list (list 'filesNotRestorable :files-not-restorable
                        (lambda (v) (zettel-workspace-wire-verbs--decode-vendor-message
                                     "RollBackFilesNotRestorable" v)))))))))

(defun zettel-workspace-wire-decode-roll-back-response (json)
  "Decode RollBackResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "RollBackResponse" json
   #'zettel-workspace-wire-decode-roll-back-success
   #'zettel-workspace-wire-decode-roll-back-error))

;;;; ---- EditHeldPrompt -------------------------------------------------
;;
;; Editing a held prompt.  The webapp's tray card BEGINS an edit; this
;; composer COMMITS (the new content, whole) or CANCELS it.  THE ARM IS THE
;; STEP on the request and THE ARM IS THE OUTCOME on the response.  See
;; endpoint_edit_held_prompt.proto.

(defun zettel-workspace-wire-encode-edit-held-prompt-request-workspace (ref)
  "Encode EditHeldPromptRequest's `workspace' use site from REF."
  (zettel-workspace-wire-encode-workspace-ref ref))

(defun zettel-workspace-wire-encode-edit-held-prompt-request-turn (turn)
  "Encode EditHeldPromptRequest's `turn' use site from TURN.
TURN is the decoded TurnId plist the host view's edit carried, echoed."
  (zettel-workspace-wire-encode-turn-id turn))

(defun zettel-workspace-wire-encode-edit-held-prompt-commit-said (said)
  "Encode EditHeldPromptCommit's `said' use site from SAID."
  (zettel-workspace-wire-encode-user-said said))

(defun zettel-workspace-wire-encode-edit-held-prompt-commit (value)
  "Encode EditHeldPromptCommit from plist VALUE (:said SAID).
The content is REQUIRED: a commit replaces the held prompt's content whole."
  (list (cons 'said
              (zettel-workspace-wire-encode-edit-held-prompt-commit-said
               (zettel-workspace-wire-verbs--require "EditHeldPromptCommit" "said"
                                                (plist-get value :said))))))

(defun zettel-workspace-wire-encode-edit-held-prompt-empty-step (_value)
  "Encode the empty EditHeldPromptBegin / EditHeldPromptCancel step."
  nil)

(defun zettel-workspace-wire-encode-edit-held-prompt-request-action (value)
  "Encode EditHeldPromptRequest's `action' oneof from VALUE.
VALUE is (:arm KEYWORD :value V), KEYWORD one of `:begin', `:commit' and
`:cancel'."
  (zettel-workspace-wire-verbs--encode-oneof
   "EditHeldPromptRequest" "action" value
   (list (list :begin 'begin #'zettel-workspace-wire-encode-edit-held-prompt-empty-step)
         (list :commit 'commit #'zettel-workspace-wire-encode-edit-held-prompt-commit)
         (list :cancel 'cancel #'zettel-workspace-wire-encode-edit-held-prompt-empty-step))))

(defun zettel-workspace-wire-encode-edit-held-prompt-request (request)
  "Encode EditHeldPromptRequest from plist REQUEST (:workspace :turn :action).
All three are required; an incomplete request errors here rather than
reaching the wire."
  (let ((message "EditHeldPromptRequest"))
    (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace")
                     "elisp.wire.verbs-encode-edit-held-prompt-request step={step}"
                     :step (prin1-to-string (plist-get (plist-get request :action) :arm)))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-edit-held-prompt-request-workspace
                 (zettel-workspace-wire-verbs--require message "workspace" (plist-get request :workspace))))
          (cons 'turn
                (zettel-workspace-wire-encode-edit-held-prompt-request-turn
                 (zettel-workspace-wire-verbs--require message "turn" (plist-get request :turn))))
          (zettel-workspace-wire-encode-edit-held-prompt-request-action
           (zettel-workspace-wire-verbs--require message "action" (plist-get request :action))))))

(defun zettel-workspace-wire-decode-edit-held-prompt-success (json)
  "Decode EditHeldPromptSuccess from JSON.  Empty: the step was taken."
  (zettel-workspace-wire-verbs--decode-empty "EditHeldPromptSuccess" json))

(defun zettel-workspace-wire-decode-edit-held-prompt-workspace-ref-mismatch (json)
  "Decode EditHeldPromptWorkspaceRefMismatch from JSON into (:registry-dir)."
  (let ((message "EditHeldPromptWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string message 'registryDir json))))

(defun zettel-workspace-wire-decode-edit-held-prompt-transferring-away (json)
  "Decode EditHeldPromptTransferringAway from JSON into (:address)."
  (let ((message "EditHeldPromptTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string message 'address json))))

(defun zettel-workspace-wire-decode-edit-held-prompt-being-edited-editing-turn (json)
  "Decode EditHeldPromptBeingEdited's `editing_turn' use site from JSON."
  (zettel-workspace-wire-decode-turn-id json))

(defun zettel-workspace-wire-decode-edit-held-prompt-being-edited (json)
  "Decode EditHeldPromptBeingEdited from JSON into (:editing-turn TURN)."
  (let ((message "EditHeldPromptBeingEdited"))
    (zettel-workspace-wire-verbs--check-keys message json '(editingTurn))
    (list :editing-turn
          (zettel-workspace-wire--decode-message
           message 'editingTurn json
           #'zettel-workspace-wire-decode-edit-held-prompt-being-edited-editing-turn))))

(defun zettel-workspace-wire-decode-edit-held-prompt-error (json)
  "Decode EditHeldPromptError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach."
  (let ((message "EditHeldPromptError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted
                    noSuchHold notHeld alreadyDelivered beingEdited notEditing noEditor
                    beingDelivered))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace
                       (zettel-workspace-wire-verbs--empty-arm "EditHeldPromptUnknownWorkspace"))
                 (list 'workspaceRefMismatch :workspace-ref-mismatch
                       #'zettel-workspace-wire-decode-edit-held-prompt-workspace-ref-mismatch)
                 (list 'transferringAway :transferring-away
                       #'zettel-workspace-wire-decode-edit-held-prompt-transferring-away)
                 (list 'notYetAdopted :not-yet-adopted
                       (zettel-workspace-wire-verbs--not-yet-adopted-arm "EditHeldPromptNotYetAdopted"))
                 (list 'noSuchHold :no-such-hold
                       (zettel-workspace-wire-verbs--empty-arm "EditHeldPromptNoSuchHold"))
                 (list 'notHeld :not-held
                       (zettel-workspace-wire-verbs--empty-arm "EditHeldPromptNotHeld"))
                 (list 'alreadyDelivered :already-delivered
                       (zettel-workspace-wire-verbs--empty-arm "EditHeldPromptAlreadyDelivered"))
                 (list 'beingEdited :being-edited
                       #'zettel-workspace-wire-decode-edit-held-prompt-being-edited)
                 (list 'notEditing :not-editing
                       (zettel-workspace-wire-verbs--empty-arm "EditHeldPromptNotEditing"))
                 (list 'noEditor :no-editor
                       (zettel-workspace-wire-verbs--empty-arm "EditHeldPromptNoEditor"))
                 ;; The prompt's delivery call is in flight: neither held nor
                 ;; delivered yet, and back in the tray if the call fails.
                 (list 'beingDelivered :being-delivered
                       (zettel-workspace-wire-verbs--empty-arm "EditHeldPromptBeingDelivered")))))))

(defun zettel-workspace-wire-decode-edit-held-prompt-response (json)
  "Decode EditHeldPromptResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "EditHeldPromptResponse" json
   #'zettel-workspace-wire-decode-edit-held-prompt-success
   #'zettel-workspace-wire-decode-edit-held-prompt-error))

;;;; ---- UpdateHeldPrompt -----------------------------------------------
;;
;; The held card's two actions on a held PROMPT: release (the card's "Send
;; now") and drop.  THE ARM IS THE ACTION on the request and THE ARM IS THE
;; OUTCOME on the response.  See endpoint_update_held_prompt.proto.

(defun zettel-workspace-wire-encode-update-held-prompt-empty-action (_value)
  "Encode the empty UpdateHeldPromptRelease / UpdateHeldPromptDrop action."
  nil)

(defun zettel-workspace-wire-encode-update-held-prompt-request-action (value)
  "Encode UpdateHeldPromptRequest's `action' oneof from VALUE.
VALUE is (:arm KEYWORD :value V), KEYWORD one of `:release' and `:drop'."
  (zettel-workspace-wire-verbs--encode-oneof
   "UpdateHeldPromptRequest" "action" value
   (list (list :release 'release #'zettel-workspace-wire-encode-update-held-prompt-empty-action)
         (list :drop 'drop #'zettel-workspace-wire-encode-update-held-prompt-empty-action))))

(defun zettel-workspace-wire-encode-update-held-prompt-request (request)
  "Encode UpdateHeldPromptRequest from plist REQUEST (:workspace :turn :action).
All three are required; an incomplete request errors here rather than
reaching the wire."
  (let ((message "UpdateHeldPromptRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-workspace-ref
                 (zettel-workspace-wire-verbs--require message "workspace" (plist-get request :workspace))))
          (cons 'turn
                (zettel-workspace-wire-encode-turn-id
                 (zettel-workspace-wire-verbs--require message "turn" (plist-get request :turn))))
          (zettel-workspace-wire-encode-update-held-prompt-request-action
           (zettel-workspace-wire-verbs--require message "action" (plist-get request :action))))))

(defun zettel-workspace-wire-decode-update-held-prompt-success (json)
  "Decode UpdateHeldPromptSuccess from JSON.  Empty: the action was taken."
  (zettel-workspace-wire-verbs--decode-empty "UpdateHeldPromptSuccess" json))

(defun zettel-workspace-wire-decode-update-held-prompt-workspace-ref-mismatch (json)
  "Decode UpdateHeldPromptWorkspaceRefMismatch from JSON into (:registry-dir)."
  (let ((message "UpdateHeldPromptWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string message 'registryDir json))))

(defun zettel-workspace-wire-decode-update-held-prompt-transferring-away (json)
  "Decode UpdateHeldPromptTransferringAway from JSON into (:address)."
  (let ((message "UpdateHeldPromptTransferringAway"))
    (zettel-workspace-wire-verbs--check-keys message json '(address))
    (list :address (zettel-workspace-wire-verbs--decode-string message 'address json))))

(defun zettel-workspace-wire-decode-update-held-prompt-release-refused (json)
  "Decode UpdateHeldPromptReleaseRefused from JSON.
Returns (:cause (:arm ARM :value nil)).
THE ARM IS THE CAUSE, so an unset cause is a contract breach."
  (let ((message "UpdateHeldPromptReleaseRefused"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(beingEdited behindEdit coldGate sessionRefused))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'beingEdited :being-edited
                       (zettel-workspace-wire-verbs--empty-arm "UpdateHeldPromptReleaseRefusedBeingEdited"))
                 (list 'behindEdit :behind-edit
                       (zettel-workspace-wire-verbs--empty-arm "UpdateHeldPromptReleaseRefusedBehindEdit"))
                 (list 'coldGate :cold-gate
                       (zettel-workspace-wire-verbs--empty-arm "UpdateHeldPromptReleaseRefusedColdGate"))
                 (list 'sessionRefused :session-refused
                       (zettel-workspace-wire-verbs--empty-arm "UpdateHeldPromptReleaseRefusedSessionRefused")))))))

(defun zettel-workspace-wire-decode-update-held-prompt-error (json)
  "Decode UpdateHeldPromptError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach."
  (let ((message "UpdateHeldPromptError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted
                    noSuchHold alreadyDelivered releaseRefused beingDelivered))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace
                       (zettel-workspace-wire-verbs--empty-arm "UpdateHeldPromptUnknownWorkspace"))
                 (list 'workspaceRefMismatch :workspace-ref-mismatch
                       #'zettel-workspace-wire-decode-update-held-prompt-workspace-ref-mismatch)
                 (list 'transferringAway :transferring-away
                       #'zettel-workspace-wire-decode-update-held-prompt-transferring-away)
                 (list 'notYetAdopted :not-yet-adopted
                       (zettel-workspace-wire-verbs--not-yet-adopted-arm "UpdateHeldPromptNotYetAdopted"))
                 (list 'noSuchHold :no-such-hold
                       (zettel-workspace-wire-verbs--empty-arm "UpdateHeldPromptNoSuchHold"))
                 (list 'alreadyDelivered :already-delivered
                       (zettel-workspace-wire-verbs--empty-arm "UpdateHeldPromptAlreadyDelivered"))
                 (list 'releaseRefused :release-refused
                       #'zettel-workspace-wire-decode-update-held-prompt-release-refused)
                 (list 'beingDelivered :being-delivered
                       (zettel-workspace-wire-verbs--empty-arm "UpdateHeldPromptBeingDelivered")))))))

(defun zettel-workspace-wire-decode-update-held-prompt-response (json)
  "Decode UpdateHeldPromptResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "UpdateHeldPromptResponse" json
   #'zettel-workspace-wire-decode-update-held-prompt-success
   #'zettel-workspace-wire-decode-update-held-prompt-error))

;; AdjustFeedTextScale — the feed text zoom nudge. The request is a bare
;; DIRECTION (the scale is daemon-global, so there is no workspace ref); the
;; response is a bare `scale' double (no result oneof, because the preference
;; has no per-workspace ownership to refuse on). See
;; endpoint_adjust_feed_text_scale.proto.

(defconst zettel-workspace-wire-adjust-feed-text-scale-directions
  '((:increase . "ADJUST_FEED_TEXT_SCALE_DIRECTION_INCREASE")
    (:decrease . "ADJUST_FEED_TEXT_SCALE_DIRECTION_DECREASE"))
  "Map an AdjustFeedTextScaleDirection keyword to its protojson enum name.
`:unspecified' is deliberately ABSENT: it is never a legitimate nudge, so
a request carrying it is refused before it reaches the wire.")

(defun zettel-workspace-wire-encode-adjust-feed-text-scale-direction (value)
  "Encode the AdjustFeedTextScaleDirection keyword VALUE as its enum name.
The vocabulary is closed; an unknown keyword — `:unspecified' in
particular — is refused rather than sent."
  (let ((name (cdr (assq value zettel-workspace-wire-adjust-feed-text-scale-directions))))
    (unless name
      (zettel-workspace-wire-verbs--fail "AdjustFeedTextScaleRequest" "direction" "unknown direction"))
    name))

(defun zettel-workspace-wire-encode-adjust-feed-text-scale-request (request)
  "Encode AdjustFeedTextScaleRequest from plist REQUEST (:direction K).
The direction is required; an incomplete request errors here rather than
reaching the wire."
  (let ((message "AdjustFeedTextScaleRequest"))
    (list (cons 'direction
                (zettel-workspace-wire-encode-adjust-feed-text-scale-direction
                 (zettel-workspace-wire-verbs--require message "direction"
                                                 (plist-get request :direction)))))))

(defun zettel-workspace-wire-decode-adjust-feed-text-scale-response (json)
  "Decode AdjustFeedTextScaleResponse from JSON into (:scale FLOAT).
There is no result oneof to unwrap: the response is the clamped scale now
in force, which the caller may echo."
  (list :scale (zettel-workspace-wire--decode-double "AdjustFeedTextScaleResponse" 'scale json)))

;;;; ---- ValidateWorkspaceName -----------------------------------------
;;
;; Would a create accept this supplied name?  Asked while the user can
;; still edit it.  See endpoint_validate_workspace_name.proto.

(defun zettel-workspace-wire-encode-validate-workspace-name-request (request)
  "Encode ValidateWorkspaceNameRequest from plist REQUEST, (:name NAME).
NAME is required and non-blank: a blank required name is the caller\='s
own refusal to make, before anything is sent."
  (list (cons 'name (zettel-workspace-wire-verbs--require-string
                     "ValidateWorkspaceNameRequest" "name" (plist-get request :name)))))

(defun zettel-workspace-wire-decode-validate-workspace-name-success (json)
  "Decode ValidateWorkspaceNameSuccess from JSON.
The answer is (:verdict (:arm ARM :value V)).
ARM is `:legal\=' with no value, or `:invalid\=' with the decoded
CreateWorkspaceInvalidName -- the very shape a create\='s `invalid_name\='
refusal carries, so one sentence words both."
  (let ((message "ValidateWorkspaceNameSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(legal invalid))
    (list :verdict
          (zettel-workspace-wire-verbs--decode-oneof
           message "verdict" json
           (list (list 'legal :legal (zettel-workspace-wire-verbs--empty-arm "ValidateWorkspaceNameLegal"))
                 (list 'invalid :invalid #'zettel-workspace-wire-decode-create-workspace-invalid-name))))))

(defun zettel-workspace-wire-decode-validate-workspace-name-error (json)
  "Decode ValidateWorkspaceNameError from JSON.
Empty: the contract names no cause, and a set error is a failed check."
  (zettel-workspace-wire-verbs--decode-empty "ValidateWorkspaceNameError" json))

(defun zettel-workspace-wire-decode-validate-workspace-name-response (json)
  "Decode ValidateWorkspaceNameResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "ValidateWorkspaceNameResponse" json
   #'zettel-workspace-wire-decode-validate-workspace-name-success
   #'zettel-workspace-wire-decode-validate-workspace-name-error))

;;;; ---- ListCreationModels --------------------------------------------
;;
;; Which models may a create in this repository name?  The catalog of the
;; login its workspace would spend as.  See endpoint_list_creation_models.proto.

(defun zettel-workspace-wire-encode-list-creation-models-request (request)
  "Encode ListCreationModelsRequest from plist REQUEST, (:repository REF)."
  (list (cons 'repository
              (zettel-workspace-wire-encode-repository-ref
               (zettel-workspace-wire-verbs--require "ListCreationModelsRequest" "repository"
                                               (plist-get request :repository))))))

(defun zettel-workspace-wire-decode-list-creation-models-known (json)
  "Decode ListCreationModelsKnown from JSON into (:options OPTIONS).
OPTIONS are `zettel-workspace-wire-decode-model-option\=' plists, in the
vendor\='s order."
  (let ((message "ListCreationModelsKnown"))
    (zettel-workspace-wire-verbs--check-keys message json '(options))
    (list :options (zettel-workspace-wire-verbs--decode-repeated
                    message 'options json #'zettel-workspace-wire-decode-model-option))))

(defun zettel-workspace-wire-decode-list-creation-models-success (json)
  "Decode ListCreationModelsSuccess from JSON.
The answer is (:config-dir D :catalog (:arm ARM :value V)).  ARM is
`:known\=' with (:options OPTIONS), or `:unknown\=' with no value when no
session on login D has served a catalog yet."
  (let ((message "ListCreationModelsSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(configDir known unknown))
    (list :config-dir (zettel-workspace-wire-verbs--decode-string message 'configDir json)
          :catalog (zettel-workspace-wire-verbs--decode-oneof
                    message "catalog" json
                    (list (list 'known :known #'zettel-workspace-wire-decode-list-creation-models-known)
                          (list 'unknown :unknown (zettel-workspace-wire-verbs--empty-arm "ListCreationModelsUnknown")))))))

(defun zettel-workspace-wire-decode-list-creation-models-error (json)
  "Decode ListCreationModelsError from JSON into (:cause (:arm ARM :value V)).
The one cause is `:unknown-repository\='."
  (let ((message "ListCreationModelsError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownRepository))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownRepository :unknown-repository
                       (zettel-workspace-wire-verbs--empty-arm "ListCreationModelsUnknownRepository")))))))

(defun zettel-workspace-wire-decode-list-creation-models-response (json)
  "Decode ListCreationModelsResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "ListCreationModelsResponse" json
   #'zettel-workspace-wire-decode-list-creation-models-success
   #'zettel-workspace-wire-decode-list-creation-models-error))

;;;; ---- SetWorkspaceBacklogged ---------------------------------------------
;;
;; Move a workspace into the sidebar's backlog, or back out of it.
;; See endpoint_set_workspace_backlogged.proto.

(defun zettel-workspace-wire-encode-set-workspace-backlogged-hide (value)
  "Encode SetWorkspaceBackloggedHide from VALUE.  Empty: the arm is the request."
  (zettel-workspace-wire--encode-empty "SetWorkspaceBackloggedHide" value))

(defun zettel-workspace-wire-encode-set-workspace-backlogged-show (value)
  "Encode SetWorkspaceBackloggedShow from VALUE.  Empty: the arm is the request."
  (zettel-workspace-wire--encode-empty "SetWorkspaceBackloggedShow" value))

(defun zettel-workspace-wire-encode-set-workspace-backlogged-request (request)
  "Encode SetWorkspaceBackloggedRequest from plist REQUEST.
REQUEST is (:workspace REF :visibility (:arm ARM :value nil)), ARM `:hide'
or `:show'.  Both are required: an unset visibility is refused here,
before anything is sent."
  (let ((message "SetWorkspaceBackloggedRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-workspace-ref
                 (zettel-workspace-wire-verbs--require message "workspace"
                                                  (plist-get request :workspace))))
          (zettel-workspace-wire-verbs--encode-oneof
           message "visibility" (plist-get request :visibility)
           '((:hide hide zettel-workspace-wire-encode-set-workspace-backlogged-hide)
             (:show show zettel-workspace-wire-encode-set-workspace-backlogged-show))))))

(defun zettel-workspace-wire-decode-set-workspace-backlogged-success (json)
  "Decode SetWorkspaceBackloggedSuccess from JSON.
Empty: the roster push carries the new state."
  (zettel-workspace-wire-verbs--decode-empty "SetWorkspaceBackloggedSuccess" json))

(defun zettel-workspace-wire-decode-set-workspace-backlogged-error (json)
  "Decode SetWorkspaceBackloggedError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL: the four cross-cutting ownership arms, and the two
family rules a hide and a show keep."
  (let ((message "SetWorkspaceBackloggedError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted hasOpenChildren parentNotOpen repositoryLead))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (append (zettel-workspace-wire-verbs--handover-arms "SetWorkspaceBacklogged")
                   (list zettel-workspace-wire-verbs--has-open-children-arm zettel-workspace-wire-verbs--parent-not-open-arm
                         zettel-workspace-wire-verbs--repository-lead-arm))))))

(defun zettel-workspace-wire-decode-set-workspace-backlogged-response (json)
  "Decode SetWorkspaceBackloggedResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "SetWorkspaceBackloggedResponse" json
   #'zettel-workspace-wire-decode-set-workspace-backlogged-success
   #'zettel-workspace-wire-decode-set-workspace-backlogged-error))

;;;; ---- RetryVendorError -----------------------------------------------
;;
;; RET in an empty composer: retry the turn the vendor failed now, rather
;; than at the end of the footer's countdown.  See
;; endpoint_retry_vendor_error.proto.

(defun zettel-workspace-wire-encode-retry-vendor-error-request (request)
  "Encode RetryVendorErrorRequest from plist REQUEST (:workspace REF)."
  (let ((message "RetryVendorErrorRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-workspace-ref
                 (zettel-workspace-wire-verbs--require message "workspace"
                                                  (plist-get request :workspace)))))))

(defun zettel-workspace-wire-decode-retry-vendor-error-success (json)
  "Decode RetryVendorErrorSuccess from JSON into (:outcome (:arm ARM :value V)).
THE ARM IS WHAT HAPPENED: `:retried', `:nothing-scheduled', `:busy' or
`:ended', the last two carrying the shim's `:detail'."
  (let ((message "RetryVendorErrorSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(retried nothingScheduled busy ended))
    (list :outcome
          (zettel-workspace-wire-verbs--decode-oneof
           message "outcome" json
           (list (list 'retried :retried (zettel-workspace-wire-verbs--empty-arm "RetryVendorErrorRetried"))
                 (list 'nothingScheduled :nothing-scheduled
                       (zettel-workspace-wire-verbs--empty-arm "RetryVendorErrorNothingScheduled"))
                 (list 'busy :busy
                       (lambda (value) (zettel-workspace-wire-verbs--decode-detail "RetryVendorErrorBusy" value)))
                 (list 'ended :ended
                       (lambda (value) (zettel-workspace-wire-verbs--decode-detail "RetryVendorErrorEnded" value))))))))

(defun zettel-workspace-wire-decode-retry-vendor-error-error (json)
  "Decode RetryVendorErrorError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL: the four cross-cutting ownership arms, and
`no_session'."
  (let ((message "RetryVendorErrorError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted noSession))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (append (zettel-workspace-wire-verbs--handover-arms "RetryVendorError")
                   (list (list 'noSession :no-session
                               (zettel-workspace-wire-verbs--empty-arm "RetryVendorErrorNoSession"))))))))

(defun zettel-workspace-wire-decode-retry-vendor-error-response (json)
  "Decode RetryVendorErrorResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "RetryVendorErrorResponse" json
   #'zettel-workspace-wire-decode-retry-vendor-error-success
   #'zettel-workspace-wire-decode-retry-vendor-error-error))

;;;; ---- SendBackloggedKeepalives ------------------------------------------

(defun zettel-workspace-wire-encode-send-backlogged-keepalives-request (&optional _request)
  "Encode SendBackloggedKeepalivesRequest.  Empty: the call is the request."
  (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.verbs-encode-send-backlogged-keepalives-request")
  nil)

(defun zettel-workspace-wire-decode-send-backlogged-keepalives-skipped (json)
  "Decode SendBackloggedKeepalivesSkipped from JSON into (:reason ONEOF).
ONEOF is (:arm :busy :value (:detail S)), (:arm :detached-work-live :value
\(:live-items N)) or (:arm :cache-lapsed :value (:lapsed-at-ms MS))."
  (let ((message "SendBackloggedKeepalivesSkipped"))
    (zettel-workspace-wire-verbs--check-keys message json '(busy detachedWorkLive cacheLapsed))
    (list :reason
          (zettel-workspace-wire-verbs--decode-oneof
           message "reason" json
           (list (list 'busy :busy
                       (lambda (value)
                         (zettel-workspace-wire-verbs--decode-scalar-fields
                          "SendBackloggedKeepalivesSkippedBusy" value '((detail :detail)))))
                 (list 'detachedWorkLive :detached-work-live
                       (lambda (value)
                         (let ((arm "SendBackloggedKeepalivesSkippedDetachedWorkLive"))
                           (zettel-workspace-wire-verbs--check-keys arm value '(liveItems))
                           (list :live-items (zettel-workspace-wire--decode-uint32 arm 'liveItems value)))))
                 (list 'cacheLapsed :cache-lapsed
                       (lambda (value)
                         (let ((arm "SendBackloggedKeepalivesSkippedCacheLapsed"))
                           (zettel-workspace-wire-verbs--check-keys arm value '(lapsedAtMs))
                           (list :lapsed-at-ms (zettel-workspace-wire--decode-int64 arm 'lapsedAtMs value))))))))))

(defun zettel-workspace-wire-decode-send-backlogged-keepalives-workspace (json)
  "Decode SendBackloggedKeepalivesWorkspace from JSON.
Returns (:workspace REF :outcome ONEOF), ONEOF's arm one of `:sent',
`:skipped', `:not-running' or `:failed' (whose value is (:detail S))."
  (let ((message "SendBackloggedKeepalivesWorkspace"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspace sent skipped notRunning failed))
    (list :workspace (zettel-workspace-wire--decode-message
                      message 'workspace json #'zettel-workspace-wire-decode-workspace-ref)
          :outcome
          (zettel-workspace-wire-verbs--decode-oneof
           message "outcome" json
           (list (list 'sent :sent
                       (zettel-workspace-wire-verbs--empty-arm "SendBackloggedKeepalivesSent"))
                 (list 'skipped :skipped #'zettel-workspace-wire-decode-send-backlogged-keepalives-skipped)
                 (list 'notRunning :not-running
                       (zettel-workspace-wire-verbs--empty-arm "SendBackloggedKeepalivesNotRunning"))
                 (list 'failed :failed
                       (lambda (value)
                         (zettel-workspace-wire-verbs--decode-scalar-fields
                          "SendBackloggedKeepalivesFailed" value '((detail :detail))))))))))

(defun zettel-workspace-wire-decode-send-backlogged-keepalives-success (json)
  "Decode SendBackloggedKeepalivesSuccess from JSON into (:workspaces LIST).
LIST holds one decoded SendBackloggedKeepalivesWorkspace per backlogged
workspace, in the registry's order; empty when the section is."
  (let ((message "SendBackloggedKeepalivesSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspaces))
    (list :workspaces (zettel-workspace-wire-verbs--decode-repeated
                       message 'workspaces json
                       #'zettel-workspace-wire-decode-send-backlogged-keepalives-workspace))))

(defun zettel-workspace-wire-decode-send-backlogged-keepalives-error (json)
  "Decode SendBackloggedKeepalivesError JSON into (:cause (:arm ARM :value V))."
  (list :cause (zettel-workspace-wire-verbs--decode-scalar-arms
                "SendBackloggedKeepalivesError" "cause" json
                '((registryUnreadable :registry-unreadable ((detail :detail)))))))

(defun zettel-workspace-wire-decode-send-backlogged-keepalives-response (json)
  "Decode SendBackloggedKeepalivesResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "SendBackloggedKeepalivesResponse" json
   #'zettel-workspace-wire-decode-send-backlogged-keepalives-success
   #'zettel-workspace-wire-decode-send-backlogged-keepalives-error))

;;;; ---- UpdateQuestionDraft --------------------------------------------
;;
;; One click on a standing question card, sent from the composer when a
;; lone number names one of the shown question's options (the host view's
;; `HostAsk').  THE ARM IS THE CLICK on the request: Emacs sends a `pick'
;; (an option number) or a `confirm' (`C-RET' on a multi-select), and never
;; a tab's `show', which is the webapp's alone.  Every arm names its
;; question by ECHOING the served text.  See
;; endpoint_update_question_draft.proto.

(defun zettel-workspace-wire-encode-update-question-draft-pick (value)
  "Encode UpdateQuestionDraftPick from plist VALUE (:question-text :label).
Both are REQUIRED echoes of what the host view served."
  (let ((message "UpdateQuestionDraftPick"))
    (list (cons 'questionText (zettel-workspace-wire-verbs--require-string
                               message "question_text" (plist-get value :question-text)))
          (cons 'label (zettel-workspace-wire-verbs--require-string
                        message "label" (plist-get value :label))))))

(defun zettel-workspace-wire-encode-update-question-draft-confirm (value)
  "Encode UpdateQuestionDraftConfirm from plist VALUE (:question-text).
The text is a REQUIRED echo of what the host view served."
  (list (cons 'questionText (zettel-workspace-wire-verbs--require-string
                             "UpdateQuestionDraftConfirm" "question_text"
                             (plist-get value :question-text)))))

(defun zettel-workspace-wire-encode-update-question-draft-request (request)
  "Encode UpdateQuestionDraftRequest from plist REQUEST.
\(:workspace REF :question FEEDID :edit EDIT), all REQUIRED.  EDIT is
\(:arm :pick|:confirm :value V); an incomplete request errors here rather
than reaching the wire."
  (let ((message "UpdateQuestionDraftRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-workspace-ref
                 (zettel-workspace-wire-verbs--require message "workspace" (plist-get request :workspace))))
          (cons 'question
                (zettel-workspace-wire-encode-feed-id
                 (zettel-workspace-wire-verbs--require message "question" (plist-get request :question))))
          (zettel-workspace-wire-verbs--encode-oneof
           message "edit" (zettel-workspace-wire-verbs--require message "edit" (plist-get request :edit))
           (list (list :pick 'pick #'zettel-workspace-wire-encode-update-question-draft-pick)
                 (list :confirm 'confirm #'zettel-workspace-wire-encode-update-question-draft-confirm))))))

(defun zettel-workspace-wire-decode-update-question-draft-unserved-value (json)
  "Decode UpdateQuestionDraftUnservedValue from JSON into (:text STRING)."
  (let ((message "UpdateQuestionDraftUnservedValue"))
    (zettel-workspace-wire-verbs--check-keys message json '(text))
    (list :text (zettel-workspace-wire-verbs--decode-string message 'text json))))

(defun zettel-workspace-wire-decode-update-question-draft-error (json)
  "Decode UpdateQuestionDraftError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach."
  (let ((message "UpdateQuestionDraftError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted
                    askNotStanding askSessionEnded unservedValue noSession))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (append (zettel-workspace-wire-verbs--handover-arms "UpdateQuestionDraft")
                   (list (list 'askNotStanding :ask-not-standing
                               (zettel-workspace-wire-verbs--empty-arm "UpdateQuestionDraftAskNotStanding"))
                         (list 'askSessionEnded :ask-session-ended
                               (zettel-workspace-wire-verbs--empty-arm "UpdateQuestionDraftAskSessionEnded"))
                         (list 'unservedValue :unserved-value
                               #'zettel-workspace-wire-decode-update-question-draft-unserved-value)
                         (list 'noSession :no-session
                               (zettel-workspace-wire-verbs--empty-arm "UpdateQuestionDraftNoSession"))))))))

(defun zettel-workspace-wire-decode-update-question-draft-response (json)
  "Decode UpdateQuestionDraftResponse from JSON into (:arm ARM :value V).
The success is EMPTY: the card's new state is the feed's push."
  (zettel-workspace-wire-verbs--decode-result
   "UpdateQuestionDraftResponse" json
   (zettel-workspace-wire-verbs--empty-arm "UpdateQuestionDraftSuccess")
   #'zettel-workspace-wire-decode-update-question-draft-error))

;;;; ---- AnswerPermission -----------------------------------------------
;;
;; A consent card's button, pressed from the composer when a lone number
;; names it (the host view's `HostAsk').  THE ARM IS THE BUTTON.  Emacs
;; never sends a deny WITH a reason here: a reason is typed text, which a
;; plain send delivers (SubmitPromptAskAnswered).  See
;; endpoint_answer_permission.proto.

(defun zettel-workspace-wire-encode-answer-permission-request (request)
  "Encode AnswerPermissionRequest from plist REQUEST.
\(:workspace REF :permission FEEDID :answer ANSWER), all REQUIRED.  ANSWER
is `:allow-once', `:allow-standing' or `:deny' (a deny with no reason)."
  (let ((message "AnswerPermissionRequest"))
    (list (cons 'workspace
                (zettel-workspace-wire-encode-workspace-ref
                 (zettel-workspace-wire-verbs--require message "workspace" (plist-get request :workspace))))
          (cons 'permission
                (zettel-workspace-wire-encode-feed-id
                 (zettel-workspace-wire-verbs--require message "permission" (plist-get request :permission))))
          (zettel-workspace-wire-verbs--encode-oneof
           message "answer"
           (list :arm (zettel-workspace-wire-verbs--require message "answer" (plist-get request :answer))
                 :value nil)
           (list (list :allow-once 'allowOnce #'ignore)
                 (list :allow-standing 'allowStanding #'ignore)
                 (list :deny 'deny #'ignore))))))

(defun zettel-workspace-wire-decode-answer-permission-error (json)
  "Decode AnswerPermissionError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, so an unset cause is a contract breach."
  (let ((message "AnswerPermissionError"))
    (zettel-workspace-wire-verbs--check-keys
     message json '(unknownWorkspace workspaceRefMismatch transferringAway notYetAdopted
                    askNotStanding askSessionEnded noStandingOffer noSession))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (append (zettel-workspace-wire-verbs--handover-arms "AnswerPermission")
                   (list (list 'askNotStanding :ask-not-standing
                               (zettel-workspace-wire-verbs--empty-arm "AnswerPermissionAskNotStanding"))
                         (list 'askSessionEnded :ask-session-ended
                               (zettel-workspace-wire-verbs--empty-arm "AnswerPermissionAskSessionEnded"))
                         (list 'noStandingOffer :no-standing-offer
                               (zettel-workspace-wire-verbs--empty-arm "AnswerPermissionNoStandingOffer"))
                         (list 'noSession :no-session
                               (zettel-workspace-wire-verbs--empty-arm "AnswerPermissionNoSession"))))))))

(defun zettel-workspace-wire-decode-answer-permission-response (json)
  "Decode AnswerPermissionResponse from JSON into (:arm ARM :value V).
The success is EMPTY: the card's new state is the feed's push."
  (zettel-workspace-wire-verbs--decode-result
   "AnswerPermissionResponse" json
   (zettel-workspace-wire-verbs--empty-arm "AnswerPermissionSuccess")
   #'zettel-workspace-wire-decode-answer-permission-error))

;;;; ---- ReportLatencies: the editor's startup milestones ------------------

(defconst zettel-workspace-wire-editor-startup-milestones
  '((:init . "EDITOR_STARTUP_MILESTONE_INIT")
    (:daemon-linked . "EDITOR_STARTUP_MILESTONE_DAEMON_LINKED")
    (:first-tab . "EDITOR_STARTUP_MILESTONE_FIRST_TAB")
    (:all-tabs . "EDITOR_STARTUP_MILESTONE_ALL_TABS"))
  "The EditorStartupMilestone vocabulary Emacs sends, keyword to wire name.
UNSPECIFIED is deliberately ABSENT: the daemon refuses it, so it has no
elisp spelling to reach for by accident.")

(defconst zettel-workspace-wire-editor-startup-daemons
  '((:spawned . spawned) (:running . running))
  "How the editor came to a daemon, keyword to the `daemon' oneof's arm.")

(defun zettel-workspace-wire-verbs--editor-seconds (message field seconds)
  "Answer SECONDS as a float, failing MESSAGE's FIELD unless it is valid.
Valid is finite and non-negative.  THE ONE check of every duration the
editor reports."
  (unless (and (numberp seconds) (>= seconds 0) (< seconds 1.0e+INF))
    (zettel-workspace-wire-verbs--fail message field "not a finite, non-negative number"))
  (float seconds))

(defun zettel-workspace-wire-encode-reported-editor-startup (milestone)
  "Encode one ReportedEditorStartup from plist MILESTONE.
MILESTONE is (:milestone KEYWORD :daemon KEYWORD :seconds NUMBER), each
required: the milestone and the daemon arm from their closed vocabularies,
the seconds a finite, non-negative number since the process start."
  (let* ((message "ReportedEditorStartup")
         (name (cdr (assq (plist-get milestone :milestone) zettel-workspace-wire-editor-startup-milestones)))
         (arm (cdr (assq (plist-get milestone :daemon) zettel-workspace-wire-editor-startup-daemons)))
         (seconds (plist-get milestone :seconds)))
    (unless name
      (zettel-workspace-wire-verbs--fail message "milestone" "unknown milestone"))
    (unless arm
      (zettel-workspace-wire-verbs--fail message "daemon" "unknown daemon arm"))
    (list (cons 'milestone name)
          (cons arm nil)
          (cons 'secondsSinceProcessStart
                (zettel-workspace-wire-verbs--editor-seconds message "seconds_since_process_start" seconds)))))

(defconst zettel-workspace-wire-editor-latency-kinds
  '((:stall . "EDITOR_LATENCY_KIND_STALL")
    (:elisp-reload . "EDITOR_LATENCY_KIND_ELISP_RELOAD")
    (:input-wait . "EDITOR_LATENCY_KIND_INPUT_WAIT")
    (:viewed-reattach . "EDITOR_LATENCY_KIND_VIEWED_REATTACH"))
  "The EditorLatencyKind vocabulary Emacs sends, keyword to wire name.
UNSPECIFIED is deliberately ABSENT, as for the startup milestones.")

(defun zettel-workspace-wire-encode-reported-editor-latency (latency)
  "Encode one ReportedEditorLatency from plist LATENCY.
LATENCY is (:kind KEYWORD :seconds NUMBER), each required: the kind from
its closed vocabulary, the seconds a finite, non-negative number."
  (let* ((message "ReportedEditorLatency")
         (name (cdr (assq (plist-get latency :kind) zettel-workspace-wire-editor-latency-kinds)))
         (seconds (zettel-workspace-wire-verbs--editor-seconds message "seconds" (plist-get latency :seconds))))
    (unless name
      (zettel-workspace-wire-verbs--fail message "kind" "unknown kind"))
    (list (cons 'kind name)
          (cons 'seconds seconds))))

(defun zettel-workspace-wire-encode-editor-stall-function (fn)
  "Encode the EditorStallFunction FN: a function symbol, or `:anonymous'."
  (cond
   ((eq fn :anonymous) (list (cons 'anonymous nil)))
   ((and fn (symbolp fn)) (list (cons 'named (list (cons 'symbol (symbol-name fn))))))
   (t (zettel-workspace-wire-verbs--fail "EditorStallFunction" "function" "neither a symbol nor :anonymous"))))

(defun zettel-workspace-wire-encode-editor-stall-culprit (culprit)
  "Encode the EditorStallCulprit from plist CULPRIT.
CULPRIT is (:source SOURCE ...): `timer' or `command' with `:function', a
symbol or `:anonymous'; `process-filter' or `process-sentinel' with
`:method', a Zettel rpc method's name; `garbage-collection' or
`unattributed' alone."
  (let ((message "EditorStallCulprit")
        (fn (plist-get culprit :function))
        (method (plist-get culprit :method)))
    (pcase (plist-get culprit :source)
      ('timer
       (list (cons 'timer (list (cons 'function (zettel-workspace-wire-encode-editor-stall-function fn))))))
      ('command
       (list (cons 'command (list (cons 'function (zettel-workspace-wire-encode-editor-stall-function fn))))))
      ((and (or 'process-filter 'process-sentinel) source)
       (unless (and (stringp method) (not (string-empty-p method)))
         (zettel-workspace-wire-verbs--fail message "rpc_method" "not a method name"))
       (list (cons (if (eq source 'process-filter) 'processFilter 'processSentinel)
                   (list (cons 'rpcMethod method)))))
      ('garbage-collection (list (cons 'garbageCollection nil)))
      ('unattributed (list (cons 'unattributed nil)))
      (source (zettel-workspace-wire-verbs--fail message "work" (format "unknown source %S" source))))))

(defun zettel-workspace-wire-encode-reported-editor-stall (stall)
  "Encode one ReportedEditorStall from plist STALL.
STALL is (:seconds NUMBER :culprit PLIST), each required: the seconds a
finite, non-negative number, the culprit one for
`zettel-workspace-wire-encode-editor-stall-culprit'."
  (let ((message "ReportedEditorStall"))
    (unless (plist-get stall :culprit)
      (zettel-workspace-wire-verbs--fail message "culprit" "missing"))
    (list (cons 'seconds (zettel-workspace-wire-verbs--editor-seconds message "seconds" (plist-get stall :seconds)))
          (cons 'culprit (zettel-workspace-wire-encode-editor-stall-culprit (plist-get stall :culprit))))))

(defun zettel-workspace-wire-encode-reported-editor-memory (window)
  "Encode one ReportedEditorMemory from plist WINDOW.
WINDOW is (:kind :memory :collections INTEGER :collection-seconds NUMBER
:allocated-bytes INTEGER), each figure required and covering that window
alone: the counts non-negative integers, the seconds a finite,
non-negative number."
  (let ((message "ReportedEditorMemory")
        (collections (plist-get window :collections))
        (bytes (plist-get window :allocated-bytes)))
    (unless (natnump collections)
      (zettel-workspace-wire-verbs--fail message "collections" "not a non-negative integer"))
    (unless (natnump bytes)
      (zettel-workspace-wire-verbs--fail message "allocated_bytes" "not a non-negative integer"))
    (list (cons 'collections collections)
          (cons 'collectionSeconds
                (zettel-workspace-wire-verbs--editor-seconds message "collection_seconds"
                                                       (plist-get window :collection-seconds)))
          (cons 'allocatedBytes bytes))))

(defun zettel-workspace-wire-encode-report-latencies-request (request)
  "Encode ReportLatenciesRequest from plist REQUEST.
REQUEST is (:editor-startup MILESTONES :editor-latencies LATENCIES), each
milestone a plist for `zettel-workspace-wire-encode-reported-editor-startup' and
each latency one for `zettel-workspace-wire-encode-reported-editor-latency',
except a stall (`:kind' `:attributed-stall'), which is one for
`zettel-workspace-wire-encode-reported-editor-stall' and goes in `editorStalls',
and a memory window (`:kind' `:memory'), which is one for
`zettel-workspace-wire-encode-reported-editor-memory' and goes in
`editorMemory'.
Emacs reports no workspace's latency, so `latencies' is never spelled."
  (let ((latencies nil) (stalls nil) (memory nil))
    (dolist (entry (plist-get request :editor-latencies))
      (pcase (plist-get entry :kind)
        (:attributed-stall (push entry stalls))
        (:memory (push entry memory))
        (_ (push entry latencies))))
    (list (cons 'editorStartup
                (vconcat (mapcar #'zettel-workspace-wire-encode-reported-editor-startup
                                 (plist-get request :editor-startup))))
          (cons 'editorLatencies
                (vconcat (mapcar #'zettel-workspace-wire-encode-reported-editor-latency
                                 (nreverse latencies))))
          (cons 'editorStalls
                (vconcat (mapcar #'zettel-workspace-wire-encode-reported-editor-stall
                                 (nreverse stalls))))
          (cons 'editorMemory
                (vconcat (mapcar #'zettel-workspace-wire-encode-reported-editor-memory
                                 (nreverse memory)))))))

(defun zettel-workspace-wire-decode-report-latencies-recorded (json)
  "Decode ReportLatenciesRecorded from JSON into (:recorded N)."
  (let ((message "ReportLatenciesRecorded"))
    (zettel-workspace-wire-verbs--check-keys message json '(recorded))
    (list :recorded (zettel-workspace-wire--decode-uint32 message 'recorded json))))

(defun zettel-workspace-wire-decode-report-latencies-partly-recorded (json)
  "Decode ReportLatenciesPartlyRecorded from JSON into (:recorded N :dropped N)."
  (let ((message "ReportLatenciesPartlyRecorded"))
    (zettel-workspace-wire-verbs--check-keys message json '(recorded droppedUnknownWorkspace))
    (list :recorded (zettel-workspace-wire--decode-uint32 message 'recorded json)
          :dropped (zettel-workspace-wire--decode-uint32 message 'droppedUnknownWorkspace json))))

(defun zettel-workspace-wire-decode-report-latencies-metrics-off (json)
  "Decode the empty ReportLatenciesMetricsOff from JSON."
  (zettel-workspace-wire-verbs--decode-empty "ReportLatenciesMetricsOff" json))

(defun zettel-workspace-wire-decode-report-latencies-success (json)
  "Decode ReportLatenciesSuccess from JSON into (:arm ARM :value V).
Every arm is an answer to a valid report, so every arm ends the batch."
  (let ((message "ReportLatenciesSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(recorded partlyRecorded metricsOff))
    (zettel-workspace-wire-verbs--decode-oneof
     message "outcome" json
     (list (list 'recorded :recorded #'zettel-workspace-wire-decode-report-latencies-recorded)
           (list 'partlyRecorded :partly-recorded #'zettel-workspace-wire-decode-report-latencies-partly-recorded)
           (list 'metricsOff :metrics-off #'zettel-workspace-wire-decode-report-latencies-metrics-off)))))

(defun zettel-workspace-wire-decode-report-latencies-workspace-ref-mismatch (json)
  "Decode ReportLatenciesWorkspaceRefMismatch from JSON."
  (let ((message "ReportLatenciesWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspaceId reportedDir registryDir))
    (list :workspace-id (zettel-workspace-wire-verbs--decode-string message 'workspaceId json)
          :reported-dir (zettel-workspace-wire-verbs--decode-string message 'reportedDir json)
          :registry-dir (zettel-workspace-wire-verbs--decode-string message 'registryDir json))))

(defun zettel-workspace-wire-decode-report-latencies-error (json)
  "Decode ReportLatenciesError from JSON into (:arm ARM :value V)."
  (let ((message "ReportLatenciesError"))
    (zettel-workspace-wire-verbs--check-keys message json '(workspaceRefMismatch))
    (zettel-workspace-wire-verbs--decode-oneof
     message "cause" json
     (list (list 'workspaceRefMismatch :workspace-ref-mismatch
                 #'zettel-workspace-wire-decode-report-latencies-workspace-ref-mismatch)))))

(defun zettel-workspace-wire-decode-report-latencies-response (json)
  "Decode ReportLatenciesResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "ReportLatenciesResponse" json
   #'zettel-workspace-wire-decode-report-latencies-success
   #'zettel-workspace-wire-decode-report-latencies-error))

;;;; ---- ReportVendorSpend -------------------------------------------
;;
;; Emacs reports the vendor calls of the headless runs it makes itself (the
;; prompt summaries): each call's model and raw usage, which the daemon
;; tallies.  See endpoint_report_vendor_spend.proto.

(defun zettel-workspace-wire-encode-vendor-tokens (tokens)
  "Encode VendorTokens from plist TOKENS.
TOKENS is (:uncached-input N :cache-read N :cache-write-5m N
:cache-write-1h N :output N), every count a natural number."
  (list (cons 'uncachedInput (or (plist-get tokens :uncached-input) 0))
        (cons 'cacheRead (or (plist-get tokens :cache-read) 0))
        (cons 'cacheWrite5m (or (plist-get tokens :cache-write-5m) 0))
        (cons 'cacheWrite1h (or (plist-get tokens :cache-write-1h) 0))
        (cons 'output (or (plist-get tokens :output) 0))))

(defun zettel-workspace-wire-encode-reported-vendor-call (call)
  "Encode ReportedVendorCall from plist CALL, (:model M :tokens TOKENS)."
  (list (cons 'model (zettel-workspace-wire--encode-string "ReportedVendorCall" 'model (plist-get call :model)))
        (cons 'tokens (zettel-workspace-wire-encode-vendor-tokens (plist-get call :tokens)))))

(defun zettel-workspace-wire-encode-report-vendor-spend-request (request)
  "Encode ReportVendorSpendRequest from plist REQUEST.
REQUEST is (:workspace REF :config-dir DIR :cause CAUSE :calls CALLS):
CAUSE a conversation.v1.VendorCallCause spelling such as
\"VENDOR_CALL_CAUSE_PROMPT_SUMMARY\", each call a plist for
`zettel-workspace-wire-encode-reported-vendor-call'."
  (list (cons 'workspace (zettel-workspace-wire-encode-workspace-ref (plist-get request :workspace)))
        (cons 'configDir (zettel-workspace-wire--encode-string "ReportVendorSpendRequest" 'configDir (plist-get request :config-dir)))
        (cons 'cause (zettel-workspace-wire--encode-string "ReportVendorSpendRequest" 'cause (plist-get request :cause)))
        (cons 'calls (vconcat (mapcar #'zettel-workspace-wire-encode-reported-vendor-call (plist-get request :calls))))))

(defun zettel-workspace-wire-decode-report-vendor-spend-success (json)
  "Decode ReportVendorSpendSuccess from JSON into (:arm ARM :value nil)."
  (let ((message "ReportVendorSpendSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(recorded metricsOff))
    (zettel-workspace-wire-verbs--decode-oneof
     message "outcome" json
     (list (list 'recorded :recorded (zettel-workspace-wire-verbs--empty-arm "ReportVendorSpendRecorded"))
           (list 'metricsOff :metrics-off (zettel-workspace-wire-verbs--empty-arm "ReportVendorSpendMetricsOff"))))))

(defun zettel-workspace-wire-decode-report-vendor-spend-error (json)
  "Decode ReportVendorSpendError from JSON into (:arm :invalid :value (:detail D))."
  (let ((message "ReportVendorSpendError"))
    (zettel-workspace-wire-verbs--check-keys message json '(invalid))
    (zettel-workspace-wire-verbs--decode-oneof
     message "kind" json
     (list (list 'invalid :invalid
                 (lambda (v) (zettel-workspace-wire-verbs--decode-detail "ReportVendorSpendInvalid" v)))))))

(defun zettel-workspace-wire-decode-report-vendor-spend-response (json)
  "Decode ReportVendorSpendResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "ReportVendorSpendResponse" json
   #'zettel-workspace-wire-decode-report-vendor-spend-success
   #'zettel-workspace-wire-decode-report-vendor-spend-error))

;;;; ---- GetWorkspaceStatus -------------------------------------------
;;
;; Emacs asks only whether a workspace is still open: the log router asks
;; it of a registered workspace whose directory is gone (stale-sink.el).
;; Every field of the status is accepted; only its standing is decoded.
;; See endpoint_get_workspace_status.proto and workspace_status.proto.

(defun zettel-workspace-wire-encode-get-workspace-status-request (request)
  "Encode GetWorkspaceStatusRequest from plist REQUEST, (:workspace REF)."
  (list (cons 'workspace (zettel-workspace-wire-encode-workspace-ref (plist-get request :workspace)))))

(defun zettel-workspace-wire-decode-workspace-status-open (json)
  "Decode WorkspaceStatusOpen from JSON into (); its activity is not read."
  (zettel-workspace-wire-verbs--check-keys "WorkspaceStatusOpen" json '(activity))
  nil)

(defun zettel-workspace-wire-decode-workspace-status-finished (json)
  "Decode the empty WorkspaceStatusFinished from JSON."
  (zettel-workspace-wire-verbs--decode-empty "WorkspaceStatusFinished" json))

(defun zettel-workspace-wire-decode-workspace-status-standing (json)
  "Decode WorkspaceStatusStanding from JSON into (:arm :open|:finished :value V)."
  (let ((message "WorkspaceStatusStanding"))
    (zettel-workspace-wire-verbs--check-keys message json '(open finished))
    (zettel-workspace-wire-verbs--decode-oneof
     message "standing" json
     (list (list 'open :open #'zettel-workspace-wire-decode-workspace-status-open)
           (list 'finished :finished #'zettel-workspace-wire-decode-workspace-status-finished)))))

(defconst zettel-workspace-wire-workspace-status-keys
  '(workspace name branch mergeTarget backlogged standing oneShot awaiting repository
    links relationship owner createdBy children longSummary shortSummary turnActivity
    finishRequest)
  "The JSON names of every WorkspaceStatus field workspace_status.proto declares.
A test pins this list to the proto, so a field the daemon adds is accepted.")

(defun zettel-workspace-wire-decode-workspace-status (json)
  "Decode WorkspaceStatus from JSON into (:standing STANDING).
Every field is accepted; only the standing is decoded."
  (let ((message "WorkspaceStatus"))
    (zettel-workspace-wire-verbs--check-keys message json zettel-workspace-wire-workspace-status-keys)
    (list :standing (zettel-workspace-wire-decode-workspace-status-standing
                     (alist-get 'standing json)))))

(defun zettel-workspace-wire-decode-get-workspace-status-success (json)
  "Decode GetWorkspaceStatusSuccess from JSON into (:status STATUS)."
  (let ((message "GetWorkspaceStatusSuccess"))
    (zettel-workspace-wire-verbs--check-keys message json '(status))
    (list :status (zettel-workspace-wire-decode-workspace-status (alist-get 'status json)))))

(defun zettel-workspace-wire-decode-get-workspace-status-unknown-workspace (json)
  "Decode the empty GetWorkspaceStatusUnknownWorkspace from JSON."
  (zettel-workspace-wire-verbs--decode-empty "GetWorkspaceStatusUnknownWorkspace" json))

(defun zettel-workspace-wire-decode-get-workspace-status-workspace-ref-mismatch (json)
  "Decode GetWorkspaceStatusWorkspaceRefMismatch from JSON into (:registry-dir D)."
  (let ((message "GetWorkspaceStatusWorkspaceRefMismatch"))
    (zettel-workspace-wire-verbs--check-keys message json '(registryDir))
    (list :registry-dir (zettel-workspace-wire-verbs--decode-string message 'registryDir json))))

(defun zettel-workspace-wire-decode-get-workspace-status-error (json)
  "Decode GetWorkspaceStatusError from JSON into (:arm ARM :value V)."
  (let ((message "GetWorkspaceStatusError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownWorkspace workspaceRefMismatch))
    (zettel-workspace-wire-verbs--decode-oneof
     message "cause" json
     (list (list 'unknownWorkspace :unknown-workspace #'zettel-workspace-wire-decode-get-workspace-status-unknown-workspace)
           (list 'workspaceRefMismatch :workspace-ref-mismatch #'zettel-workspace-wire-decode-get-workspace-status-workspace-ref-mismatch)))))

(defun zettel-workspace-wire-decode-get-workspace-status-response (json)
  "Decode GetWorkspaceStatusResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "GetWorkspaceStatusResponse" json
   #'zettel-workspace-wire-decode-get-workspace-status-success
   #'zettel-workspace-wire-decode-get-workspace-status-error))

;;;; ---- UpdateSidebarView --------------------------------------------
;;
;; The editor folds the sidebar's one-of-a-kind sections: the backlog at every
;; startup (owner request, 2026-10-27).  A space's fold (the `space' arm,
;; naming its lead) is the sidebar's own ask, never the editor's, so that arm
;; is not encoded here.  See endpoint_update_sidebar_view.proto.

(defun zettel-workspace-wire-encode-sidebar-view-empty (message)
  "Return an encoder for the empty message MESSAGE."
  (lambda (value) (zettel-workspace-wire--encode-empty message value)))

(defun zettel-workspace-wire-encode-sidebar-view-fold-section (value)
  "Encode SidebarViewFoldSection from plist VALUE.
VALUE is (:section (:arm SECTION) :fold (:arm FOLD)), SECTION `:backlog',
`:open' or `:recently-merged', FOLD `:expand' or `:collapse'.  Both are
required."
  (let ((message "SidebarViewFoldSection"))
    (list (zettel-workspace-wire-verbs--encode-oneof
           message "section" (plist-get value :section)
           (list (list :backlog 'backlog (zettel-workspace-wire-encode-sidebar-view-empty "SidebarViewBacklog"))
                 (list :open 'open (zettel-workspace-wire-encode-sidebar-view-empty "SidebarViewOpen"))
                 (list :recently-merged 'recentlyMerged
                       (zettel-workspace-wire-encode-sidebar-view-empty "SidebarViewRecentlyMerged"))))
          (zettel-workspace-wire-verbs--encode-oneof
           message "fold" (plist-get value :fold)
           (list (list :expand 'expand (zettel-workspace-wire-encode-sidebar-view-empty "SidebarViewExpand"))
                 (list :collapse 'collapse (zettel-workspace-wire-encode-sidebar-view-empty "SidebarViewCollapse")))))))

(defun zettel-workspace-wire-encode-update-sidebar-view-request (request)
  "Encode UpdateSidebarViewRequest from plist REQUEST.
REQUEST is (:change (:arm :fold-section :value FOLD)), FOLD as
`zettel-workspace-wire-encode-sidebar-view-fold-section' takes it.  The change
is required: an unset one is refused here, before anything is sent."
  (list (zettel-workspace-wire-verbs--encode-oneof
         "UpdateSidebarViewRequest" "change" (plist-get request :change)
         '((:fold-section foldSection zettel-workspace-wire-encode-sidebar-view-fold-section)))))

(defun zettel-workspace-wire-decode-update-sidebar-view-success (json)
  "Decode UpdateSidebarViewSuccess from JSON.
Empty: the roster push carries the new fold."
  (zettel-workspace-wire-verbs--decode-empty "UpdateSidebarViewSuccess" json))

(defun zettel-workspace-wire-decode-update-sidebar-view-error (json)
  "Decode UpdateSidebarViewError from JSON into (:cause (:arm ARM :value V)).
THE ARM IS THE REFUSAL, and the one cause is `:unknown-workspace', empty:
no workspace matches the space's lead the request named.  The editor folds
no space, so it never provokes it, but the codec refuses unknown fields,
so the whole response is decoded."
  (let ((message "UpdateSidebarViewError"))
    (zettel-workspace-wire-verbs--check-keys message json '(unknownWorkspace))
    (list :cause
          (zettel-workspace-wire-verbs--decode-oneof
           message "cause" json
           (list (list 'unknownWorkspace :unknown-workspace
                       (zettel-workspace-wire-verbs--empty-arm "UpdateSidebarViewUnknownWorkspace")))))))

(defun zettel-workspace-wire-decode-update-sidebar-view-response (json)
  "Decode UpdateSidebarViewResponse from JSON into (:arm ARM :value V)."
  (zettel-workspace-wire-verbs--decode-result
   "UpdateSidebarViewResponse" json
   #'zettel-workspace-wire-decode-update-sidebar-view-success
   #'zettel-workspace-wire-decode-update-sidebar-view-error))

(provide 'zettel-workspace-wire-verbs)

;;; wire-verbs.el ends here
