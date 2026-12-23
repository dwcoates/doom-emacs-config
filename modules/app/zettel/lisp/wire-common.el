;;; wire-common.el --- Shared protojson codec vocabulary -*- lexical-binding: t; -*-

;;; Commentary:

;; THE PROTOJSON CODEC, SHARED LEAF.  Emacs speaks the same schema as the
;; webapp does, in JSON: Connect serves binary or protojson per client, and
;; elisp takes the JSON codec.  This file carries the pieces every other
;; `wire-*.el' needs — the error, the shared decode/encode primitives, and
;; the leaf vocabularies (workspace.v1 identities, the conversation.v1 user
;; message Emacs produces, PromptOrigin, DrainReason, WorkspacePriority,
;; TurnId).
;;
;; THE PROTOJSON SHAPE THIS CODE ASSUMES (Go's protojson, which is what the
;; daemon emits and accepts):
;;   - object keys are lowerCamelCase (`atMs', `shimAttached');
;;   - int64 is EMITTED as a decimal string and ACCEPTED as string or number;
;;   - uint32 is a number;
;;   - default-valued scalars are OMITTED (absent bool = false, absent string
;;     = "", absent number = 0);
;;   - an unset message field is omitted; a SET but empty message is `{}';
;;   - enums travel as their string names; repeated fields as arrays.
;;
;; THE ELISP SHAPE (fixed by the fanout spec, §2):
;;   - a decoded message is a plist with kebab-case keyword keys (`:at-ms',
;;     `:shim-attached');
;;   - a decoded oneof is `(:arm KEYWORD :value V)', where V is the decoded
;;     arm message and nil for an empty arm;
;;   - a repeated field is a list; an absent optional field is nil;
;;   - an empty message is nil, which `json-serialize' renders as `{}'.
;;
;; VALIDATION LIVES ONCE PER MESSAGE.  Every message has ONE base
;; decode/encode function that validates it; every non-primitive USE SITE (a
;; message-typed field, a oneof arm) has its own dedicated function
;; delegating to the child's base.  Where the use-site name computed from
;; `<parent-message-kebab>-<field-kebab>' is IDENTICAL to the child's base
;; name — which the proto's own naming makes the common case, e.g. RosterRow's
;; `when' field holding a `RosterRowWhen' — the base function IS the use-site
;; function, and no synonym is defined.
;;
;; Primitives get no wrappers.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)


;;;; ---- The contract-breach error ----

(define-error 'zettel-workspace-wire-error
  "Zettel wire contract breach")

(defun zettel-workspace-wire--fail (message-name field reason)
  "Log an ERROR and signal `zettel-workspace-wire-error' for MESSAGE-NAME.
FIELD names the offending field (or oneof); REASON says what is wrong.
The signalled data is `(MESSAGE-NAME FIELD REASON)'.

THE ONE PLACE a wire contract breach becomes a signal.  Every codec file
routes here (`wire-verbs.el' keeps a same-named thin wrapper for
readability at its own call sites), so the breach path is a single
function rather than a shape re-derived per file.

The two acts are separate and both happen, in order: `zettel-workspace--error'
RECORDS the breach on the durable sink at ERROR level, and the `signal'
then ABORTS the caller with the TYPED error every wire consumer catches —
carrying which message, which field, and why.  There is no
`condition-case' anywhere in the codec: `zettel-workspace--error' is a pure
logging rung that never signals, so nothing here can swallow anything."
  (zettel-workspace--error '(:zettel-workspace-context "a codec call outside a request has no workspace") "elisp.wire.contract-breach message={message} field={field} reason={reason}"
                     :message message-name :field field :reason reason)
  (signal 'zettel-workspace-wire-error (list message-name field reason)))

;;;; ---- One record per top-level codec call ----
;;
;; A decode is a TREE of messages: one roster push is ~680 of them.  Each
;; used to log its own debug line, and those lines -- built, routed and
;; dropped one by one at the info level -- were ~120 ms of a ~134 ms decode
;; plus the garbage behind ~50 ms collector pauses, twice per workspace
;; switch (measured 2026-10-08).  So the messages are COUNTED, and the
;; top-level call that started the tree (`zettel-workspace-wire-call') writes the
;; one debug record.  A contract breach is untouched: `zettel-workspace-wire--fail'
;; still records its ERROR and signals, message by message.

(defvar zettel-workspace-wire--codec-tally nil
  "The top-level codec call in progress, or nil outside one.
A cons (MESSAGE-NAME . COUNT): the last message the tree finished, which
is the outermost one once the call returns, and how many it finished.")

(defun zettel-workspace-wire--noted (value message-name)
  "Count MESSAGE-NAME into the codec call in progress and return VALUE."
  (when zettel-workspace-wire--codec-tally
    (setcar zettel-workspace-wire--codec-tally message-name)
    (setcdr zettel-workspace-wire--codec-tally (1+ (cdr zettel-workspace-wire--codec-tally))))
  value)

(defun zettel-workspace-wire--decoded (message-name value)
  "Count a successful decode of MESSAGE-NAME and return VALUE.
The record is written once for the whole tree, by `zettel-workspace-wire-call'."
  (zettel-workspace-wire--noted value message-name))

(defun zettel-workspace-wire--encoded (message-name value)
  "Count a successful encode of MESSAGE-NAME and return VALUE.
The record is written once for the whole tree, by `zettel-workspace-wire-call'."
  (zettel-workspace-wire--noted value message-name))

(defun zettel-workspace-wire-call (direction codec value)
  "Run CODEC on VALUE as one top-level codec call and return its result.
DIRECTION is `decode' or `encode'.  The call writes ONE debug record,
`elisp.wire.decoded' or `elisp.wire.encoded', naming the outermost message
and how many messages the tree held.  A call nested in another call is
counted into the outer one.  A CODEC that signals writes no success record;
its breach was recorded by `zettel-workspace-wire--fail'."
  (unless (memq direction '(decode encode))
    (error "zettel-workspace-wire-call: direction must be decode or encode, got %S"
           direction))
  (if zettel-workspace-wire--codec-tally
      (funcall codec value)
    (let* ((tally (cons nil 0))
           (result (let ((zettel-workspace-wire--codec-tally tally))
                     (funcall codec value))))
      (if (eq direction 'decode)
          (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace")
                           "elisp.wire.decoded message={message} messages={messages} codec={codec}"
                           :message (car tally) :messages (cdr tally) :codec codec)
        (zettel-workspace--log '(:zettel-workspace-context "a codec call outside a request has no workspace")
                         "elisp.wire.encoded message={message} messages={messages} codec={codec}"
                         :message (car tally) :messages (cdr tally) :codec codec))
      result)))

;;;; ---- Shared decode primitives ----

(defun zettel-workspace-wire--object (message-name value)
  "Return VALUE as a protojson object alist for MESSAGE-NAME.
`json-parse-string' with `:object-type' `alist' yields nil for `{}', so an
empty object and an empty message are the same value here."
  (cond
   ((null value) nil)
   ((eq value :null) nil)
   ((and (consp value) (consp (car value)) (symbolp (caar value))) value)
   (t (zettel-workspace-wire--fail message-name '- "expected a JSON object"))))

(defun zettel-workspace-wire--raw (object key)
  "Return OBJECT's KEY value, or nil when absent or JSON null."
  (let ((cell (assq key object)))
    (when (and cell (not (eq (cdr cell) :null)))
      (cdr cell))))

(defun zettel-workspace-wire--present-p (object key)
  "Return non-nil when OBJECT carries KEY with a non-null value."
  (let ((cell (assq key object)))
    (and cell (not (eq (cdr cell) :null)))))

(defun zettel-workspace-wire--check-keys (message-name object allowed)
  "Refuse any key of OBJECT that is not in ALLOWED, for MESSAGE-NAME.
The same strictness a generated client has: an unknown field is a schema
the consumer does not hold, and drawing from it would be a guess."
  (dolist (cell object)
    (unless (memq (car cell) allowed)
      (zettel-workspace-wire--fail message-name (car cell) "unknown field")))
  object)

(defun zettel-workspace-wire--decode-empty (message-name value)
  "Decode VALUE as the empty message MESSAGE-NAME, returning nil."
  (zettel-workspace-wire--check-keys
   message-name (zettel-workspace-wire--object message-name value) nil)
  nil)

(defun zettel-workspace-wire-decode-not-yet-adopted (message-name value)
  "Decode VALUE as a `<Rpc>NotYetAdopted' arm MESSAGE-NAME, `(:address A)'.
A is the daemon that serves the workspace until the joining daemon adopts
it (the handover's incumbent), where the workspace is viewed and acted on
meanwhile; nil when no live daemon serves it, and the caller waits for the
adoption.  Every endpoint's arm has this one shape, so one decoder reads
them all."
  (let ((object (zettel-workspace-wire--object message-name value)))
    (zettel-workspace-wire--check-keys message-name object '(address))
    (list :address (zettel-workspace-wire--decode-optional-string message-name 'address object))))

(defun zettel-workspace-wire--decode-string (message-name field object)
  "Decode OBJECT's non-optional string FIELD of MESSAGE-NAME.
An absent field is the proto3 default, which protojson omits."
  (let ((raw (zettel-workspace-wire--raw object field)))
    (cond ((null raw) "")
          ((stringp raw) raw)
          (t (zettel-workspace-wire--fail message-name field "expected a string")))))

(defun zettel-workspace-wire--require-fields (message-name value fields)
  "Refuse plist VALUE, an encoder's input for MESSAGE-NAME, missing a FIELDS key.
FIELDS are the plist keywords of the message's REQUIRED fields, each named
on the wire by the keyword without its colon (`:workspace' is `workspace').
The first one VALUE lacks is refused before anything is built, so an
incomplete request errors before send, never on the wire.  A key that is
present counts, whatever its value: the field's own encoder judges that."
  (dolist (field fields)
    (unless (plist-member value field)
      (zettel-workspace-wire--fail message-name (intern (substring (symbol-name field) 1))
                             "required message field is absent"))))

(defun zettel-workspace-wire--require-string (message-name field value)
  "Return VALUE as MESSAGE-NAME's required non-empty string FIELD, or fail.
A non-string is unset, and an empty string is empty: both are breaches."
  (cond ((not (stringp value))
         (zettel-workspace-wire--fail message-name field "required field is unset"))
        ((string-empty-p value)
         (zettel-workspace-wire--fail message-name field "required string is empty"))
        (t value)))

(defun zettel-workspace-wire--decode-required-string (message-name field object)
  "Decode OBJECT's required string FIELD of MESSAGE-NAME; empty is a breach.
An absent field decodes empty, as protojson omits the proto3 default, so
it is refused as empty."
  (zettel-workspace-wire--require-string
   message-name field (zettel-workspace-wire--decode-string message-name field object)))

(defun zettel-workspace-wire--decode-optional-string (message-name field object)
  "Decode OBJECT's optional string FIELD of MESSAGE-NAME, nil when absent."
  (let ((raw (zettel-workspace-wire--raw object field)))
    (cond ((null raw) nil)
          ((stringp raw) raw)
          (t (zettel-workspace-wire--fail message-name field "expected a string")))))

(defun zettel-workspace-wire--decode-bool (message-name field object)
  "Decode OBJECT's non-optional bool FIELD of MESSAGE-NAME as t or nil."
  (let ((cell (assq field object)))
    (cond ((null cell) nil)
          ((eq (cdr cell) t) t)
          ((memq (cdr cell) '(:false :null)) nil)
          (t (zettel-workspace-wire--fail message-name field "expected a boolean")))))

(defun zettel-workspace-wire--parse-integer (message-name field raw)
  "Return RAW as an integer for MESSAGE-NAME's FIELD.
protojson EMITS int64 as a decimal string and ACCEPTS either spelling, so
both are honored here."
  (cond
   ((integerp raw) raw)
   ((and (stringp raw) (string-match-p "\\`-?[0-9]+\\'" raw))
    (string-to-number raw))
   (t (zettel-workspace-wire--fail message-name field "expected an integer"))))

(defun zettel-workspace-wire--decode-int64 (message-name field object)
  "Decode OBJECT's non-optional int64 FIELD of MESSAGE-NAME."
  (let ((raw (zettel-workspace-wire--raw object field)))
    (if (null raw) 0 (zettel-workspace-wire--parse-integer message-name field raw))))

(defun zettel-workspace-wire--decode-int32 (message-name field object)
  "Decode OBJECT's non-optional int32 FIELD of MESSAGE-NAME.
protojson spells int32 as a number, but the same decimal-string spelling
int64 uses is accepted rather than refused; an absent field is the proto3
default 0, which protojson omits."
  (let ((raw (zettel-workspace-wire--raw object field)))
    (if (null raw) 0 (zettel-workspace-wire--parse-integer message-name field raw))))

(defun zettel-workspace-wire--decode-uint32 (message-name field object)
  "Decode OBJECT's non-optional uint32 FIELD of MESSAGE-NAME.
An absent field is the proto3 default 0, which protojson omits; a
negative value is a contract breach for an unsigned field."
  (let ((raw (zettel-workspace-wire--raw object field)))
    (if (null raw)
        0
      (let ((n (zettel-workspace-wire--parse-integer message-name field raw)))
        (when (< n 0)
          (zettel-workspace-wire--fail message-name field "expected a non-negative integer"))
        n))))

(defun zettel-workspace-wire--decode-uint64 (message-name field object)
  "Decode OBJECT's non-optional uint64 FIELD of MESSAGE-NAME.
protojson EMITS a 64-bit integer as a decimal string; an absent field is
the proto3 default 0, and a negative value is a breach for an unsigned
field."
  (let ((raw (zettel-workspace-wire--raw object field)))
    (if (null raw)
        0
      (let ((n (zettel-workspace-wire--parse-integer message-name field raw)))
        (when (< n 0)
          (zettel-workspace-wire--fail message-name field "expected a non-negative integer"))
        n))))

(defun zettel-workspace-wire--decode-roster-revision-success (message-name value)
  "Decode VALUE as MESSAGE-NAME, a success holding a roster revision alone.
Answers `(:roster-revision N)', N the revision of a roster that carries
what was asked; a revision the wire omits is zero, as proto3 writes it."
  (let ((object (zettel-workspace-wire--object message-name value)))
    (zettel-workspace-wire--check-keys message-name object '(rosterRevision))
    (list :roster-revision
          (zettel-workspace-wire--decode-uint64 message-name 'rosterRevision object))))

(defun zettel-workspace-wire--decode-optional-unsigned (message-name field object)
  "Decode OBJECT's optional unsigned FIELD of MESSAGE-NAME, nil when absent.
The one body every optional unsigned width shares: protojson spells a
32-bit one as a number and a 64-bit one as a decimal string, and both
spellings are honored; a negative value is a contract breach."
  (let ((raw (zettel-workspace-wire--raw object field)))
    (when raw
      (let ((n (zettel-workspace-wire--parse-integer message-name field raw)))
        (when (< n 0)
          (zettel-workspace-wire--fail message-name field "expected a non-negative integer"))
        n))))

(defun zettel-workspace-wire--decode-optional-uint32 (message-name field object)
  "Decode OBJECT's optional uint32 FIELD of MESSAGE-NAME, nil when absent."
  (zettel-workspace-wire--decode-optional-unsigned message-name field object))

(defun zettel-workspace-wire--decode-optional-uint64 (message-name field object)
  "Decode OBJECT's optional uint64 FIELD of MESSAGE-NAME, nil when absent."
  (zettel-workspace-wire--decode-optional-unsigned message-name field object))

(defun zettel-workspace-wire--decode-optional-int64 (message-name field object)
  "Decode OBJECT's optional int64 FIELD of MESSAGE-NAME, nil when absent."
  (let ((raw (zettel-workspace-wire--raw object field)))
    (when raw
      (zettel-workspace-wire--parse-integer message-name field raw))))

(defun zettel-workspace-wire--parse-double (message-name field raw)
  "Return RAW, a present double, as a float for MESSAGE-NAME's FIELD.
protojson spells a double as a JSON number, but also ACCEPTS the decimal
string spelling, so both are honored here.  A non-finite spelling
\(\"NaN\"/\"Infinity\") is a contract breach and is refused rather than
silently coerced."
  (cond
   ((numberp raw) (float raw))
   ((and (stringp raw) (string-match-p "\\`-?[0-9]+\\(\\.[0-9]+\\)?\\([eE][-+]?[0-9]+\\)?\\'" raw))
    (float (string-to-number raw)))
   (t (zettel-workspace-wire--fail message-name field "expected a double"))))

(defun zettel-workspace-wire--decode-double (message-name field object)
  "Decode OBJECT's non-optional double FIELD of MESSAGE-NAME as a float.
An absent field is the proto3 default 0.0, which protojson omits; a
present one is read by `zettel-workspace-wire--parse-double'."
  (let ((raw (zettel-workspace-wire--raw object field)))
    (if (null raw) 0.0 (zettel-workspace-wire--parse-double message-name field raw))))

(defun zettel-workspace-wire--decode-optional-double (message-name field object)
  "Decode OBJECT's optional double FIELD of MESSAGE-NAME, nil when absent.
A present one is read by `zettel-workspace-wire--parse-double'."
  (let ((raw (zettel-workspace-wire--raw object field)))
    (when raw
      (zettel-workspace-wire--parse-double message-name field raw))))

(defun zettel-workspace-wire--decode-message (message-name field object decoder)
  "Decode OBJECT's REQUIRED message FIELD of MESSAGE-NAME with DECODER.
An absent non-optional message field is a contract breach: the validation
invariant says a push carrying one makes the consumer raise, loudly."
  (unless (zettel-workspace-wire--present-p object field)
    (zettel-workspace-wire--fail message-name field "required message field is absent"))
  (funcall decoder (zettel-workspace-wire--raw object field)))

(defun zettel-workspace-wire--decode-optional-message (message-name field object decoder)
  "Decode OBJECT's OPTIONAL message FIELD of MESSAGE-NAME with DECODER.
Returns nil when the field is absent — presence is the fact."
  (ignore message-name)
  (when (zettel-workspace-wire--present-p object field)
    (funcall decoder (zettel-workspace-wire--raw object field))))

(defun zettel-workspace-wire--decode-repeated (message-name field object decoder)
  "Decode OBJECT's repeated message FIELD of MESSAGE-NAME with DECODER."
  (let ((raw (zettel-workspace-wire--raw object field)))
    (cond ((null raw) nil)
          ((listp raw) (mapcar decoder raw))
          (t (zettel-workspace-wire--fail message-name field "expected an array")))))

(defun zettel-workspace-wire--decode-repeated-string (message-name field object)
  "Decode OBJECT's repeated string FIELD of MESSAGE-NAME as a list.
An absent field is the empty list; a non-string element is a breach."
  (zettel-workspace-wire--decode-repeated
   message-name field object
   (lambda (element)
     (if (stringp element)
         element
       (zettel-workspace-wire--fail message-name field "expected a string")))))

(defun zettel-workspace-wire--decode-oneof (message-name oneof object arms &optional unset-legal)
  "Decode the ONEOF of MESSAGE-NAME from OBJECT.
ARMS is a list of (WIRE-KEY ARM-KEYWORD DECODER).  Exactly one arm must be
set; zero is an error unless UNSET-LEGAL, and two is always an error.  An
unknown arm never reaches here — it is refused as an unknown field by the
message's own key check, which is the same breach seen from the key side."
  (let (set)
    (dolist (arm arms)
      (when (zettel-workspace-wire--present-p object (nth 0 arm))
        (push arm set)))
    (cond
     ((null set)
      (if unset-legal
          nil
        (zettel-workspace-wire--fail message-name oneof "oneof is unset")))
     ((cdr set)
      (zettel-workspace-wire--fail message-name oneof "oneof has more than one arm set"))
     (t
      (let ((arm (car set)))
        (list :arm (nth 1 arm)
              :value (funcall (nth 2 arm)
                              (zettel-workspace-wire--raw object (nth 0 arm)))))))))

(defun zettel-workspace-wire--decode-oneof-message (message-name oneof value arms &optional unset-legal)
  "Decode VALUE as MESSAGE-NAME, a message whose ONLY fields are ONEOF\='s ARMS.
ARMS is the oneof\='s (WIRE-KEY ARM-KEYWORD DECODER) table, and it is also
the message\='s whole key list, so the key check and the decode read ONE
table and can never disagree: an arm the decode knows is never refused as
an unknown field, and one it does not know always is.  UNSET-LEGAL is as
`zettel-workspace-wire--decode-oneof\=' takes it.  Returns the oneof plist."
  (let ((object (zettel-workspace-wire--object message-name value)))
    (zettel-workspace-wire--check-keys message-name object (mapcar #'car arms))
    (zettel-workspace-wire--decode-oneof message-name oneof object arms unset-legal)))

;;;; ---- Shared encode primitives ----

(defun zettel-workspace-wire--encode-string (message-name field value)
  "Return VALUE as an encodable string for MESSAGE-NAME's FIELD."
  (cond ((stringp value) value)
        (t (zettel-workspace-wire--fail message-name field "expected a string"))))

(defun zettel-workspace-wire--encode-repeated (message-name field values encoder)
  "Return VALUES encoded with ENCODER as a vector, for MESSAGE-NAME's FIELD."
  (unless (listp values)
    (zettel-workspace-wire--fail message-name field "expected a list"))
  (vconcat (mapcar encoder values)))

(defun zettel-workspace-wire--encode-oneof (message-name oneof value arms)
  "Encode the ONEOF VALUE of MESSAGE-NAME into a one-cell alist.
VALUE is `(:arm KEYWORD :value V)'.  ARMS is a list of (ARM-KEYWORD
WIRE-KEY ENCODER).  An unset oneof and an unknown arm are both refused: a
request is built only from complete values."
  (unless (and (listp value) (plist-member value :arm))
    (zettel-workspace-wire--fail message-name oneof "oneof is unset"))
  (let* ((keyword (plist-get value :arm))
         (arm (assq keyword arms)))
    (unless arm
      (zettel-workspace-wire--fail message-name oneof "unknown oneof arm"))
    (list (cons (nth 1 arm) (funcall (nth 2 arm) (plist-get value :value))))))

(defun zettel-workspace-wire--encode-empty (message-name value)
  "Encode VALUE as the empty message MESSAGE-NAME: nil, which is `{}'."
  (when value
    (zettel-workspace-wire--fail message-name '- "expected an empty message"))
  nil)

;;;; ---- zettel.v1.DaemonStreamEnding ----

;; The LAST frame of a standing stream whose daemon stands down in a PLANNED
;; exit (daemon_stream_ending.proto).  It rides the host, daemon and roster
;; streams alike, so its one decoder is shared here.
(defun zettel-workspace-wire-decode-daemon-stream-ending (value)
  "Decode VALUE as the empty `DaemonStreamEnding' -- presence is the fact.
The stream's clean end that follows it is PLANNED: the consumer logs it
at INFO and reattaches to the live daemon rather than calling it lost."
  (zettel-workspace-wire--decode-empty "DaemonStreamEnding" value))

;;;; ---- workspace.v1.WorkspaceRef ----

(defun zettel-workspace-wire-decode-workspace-ref (value)
  "Decode VALUE as a `workspace.v1.WorkspaceRef' plist `(:id :dir)'."
  (let ((object (zettel-workspace-wire--object "WorkspaceRef" value)))
    (zettel-workspace-wire--check-keys "WorkspaceRef" object '(id dir))
    (zettel-workspace-wire--decoded
     "WorkspaceRef"
     (list :id (zettel-workspace-wire--decode-string "WorkspaceRef" 'id object)
           :dir (zettel-workspace-wire--decode-string "WorkspaceRef" 'dir object)))))

;;;; ---- zettel.v1 family.proto ----
;;
;; THE TWO FAMILY REFUSALS, one decoder each, which every error that can
;; carry them (FinishWorkspace,
;; SetWorkspaceBacklogged, OpenWorkspace, CreateWorkspace, RegisterWorkspace)
;; decodes its arm through.

(defun zettel-workspace-wire-decode-workspace-has-open-children (value)
  "Decode VALUE as `WorkspaceHasOpenChildren'.
A plist `(:parent REF :children REFS :landing-into REFS)'.  PARENT is the
workspace the request would have taken out of the Open section, CHILDREN
every one of its open descendants, and LANDING-INTO every other open
workspace whose merge lands into it.  The contract says the two are never
both empty, so a refusal naming neither is refused as malformed."
  (let ((object (zettel-workspace-wire--object "WorkspaceHasOpenChildren" value)))
    (zettel-workspace-wire--check-keys "WorkspaceHasOpenChildren" object '(parent children landingInto))
    (let ((children (zettel-workspace-wire--decode-repeated
                     "WorkspaceHasOpenChildren" 'children object
                     #'zettel-workspace-wire-decode-workspace-ref))
          (landing-into (zettel-workspace-wire--decode-repeated
                         "WorkspaceHasOpenChildren" 'landingInto object
                         #'zettel-workspace-wire-decode-workspace-ref)))
      (unless (or children landing-into)
        (zettel-workspace-wire--fail "WorkspaceHasOpenChildren" 'children "names no child and no workspace landing into it"))
      (zettel-workspace-wire--decoded
       "WorkspaceHasOpenChildren"
       (list :parent (zettel-workspace-wire--decode-message
                      "WorkspaceHasOpenChildren" 'parent object
                      #'zettel-workspace-wire-decode-workspace-ref)
             :children children
             :landing-into landing-into)))))

(defun zettel-workspace-wire-decode-workspace-parent-not-open (value)
  "Decode VALUE as `WorkspaceParentNotOpen', a plist `(:parent REF :state ARM)'.
The arm is `:backlogged', `:finished' or `:finishing' (a queued merge
finishes the parent once it lands); it is never unset."
  (let ((object (zettel-workspace-wire--object "WorkspaceParentNotOpen" value)))
    (zettel-workspace-wire--check-keys "WorkspaceParentNotOpen" object '(parent backlogged finished finishing))
    (zettel-workspace-wire--decoded
     "WorkspaceParentNotOpen"
     (list :parent (zettel-workspace-wire--decode-message
                    "WorkspaceParentNotOpen" 'parent object
                    #'zettel-workspace-wire-decode-workspace-ref)
           :state (zettel-workspace-wire--decode-oneof
                   "WorkspaceParentNotOpen" 'state object
                   `((backlogged :backlogged ,(lambda (v) (zettel-workspace-wire--decode-empty "WorkspaceParentNotOpenBacklogged" v)))
                     (finished :finished ,(lambda (v) (zettel-workspace-wire--decode-empty "WorkspaceParentNotOpenFinished" v)))
                     (finishing :finishing ,(lambda (v) (zettel-workspace-wire--decode-empty "WorkspaceParentNotOpenFinishing" v)))))))))

(defun zettel-workspace-wire-encode-workspace-ref (value)
  "Encode the WorkspaceRef plist VALUE as a protojson alist.
The ref is a daemon-minted echo token: both halves travel back verbatim."
  (zettel-workspace-wire--encoded
   "WorkspaceRef"
   (list (cons 'id (zettel-workspace-wire--encode-string
                    "WorkspaceRef" 'id (plist-get value :id)))
         (cons 'dir (zettel-workspace-wire--encode-string
                     "WorkspaceRef" 'dir (plist-get value :dir))))))

;;;; ---- workspace.v1.RepositoryRef ----

(defun zettel-workspace-wire-decode-repository-ref (value)
  "Decode VALUE as a `workspace.v1.RepositoryRef' plist `(:id :dir)'."
  (let ((object (zettel-workspace-wire--object "RepositoryRef" value)))
    (zettel-workspace-wire--check-keys "RepositoryRef" object '(id dir))
    (zettel-workspace-wire--decoded
     "RepositoryRef"
     (list :id (zettel-workspace-wire--decode-string "RepositoryRef" 'id object)
           :dir (zettel-workspace-wire--decode-string "RepositoryRef" 'dir object)))))

(defun zettel-workspace-wire-encode-repository-ref (value)
  "Encode the RepositoryRef plist VALUE as a protojson alist."
  (zettel-workspace-wire--encoded
   "RepositoryRef"
   (list (cons 'id (zettel-workspace-wire--encode-string
                    "RepositoryRef" 'id (plist-get value :id)))
         (cons 'dir (zettel-workspace-wire--encode-string
                     "RepositoryRef" 'dir (plist-get value :dir))))))

;;;; ---- conversation.v1.TurnId ----

(defun zettel-workspace-wire-decode-turn-id (value)
  "Decode VALUE as a `conversation.v1.TurnId' plist `(:value)'."
  (let ((object (zettel-workspace-wire--object "TurnId" value)))
    (zettel-workspace-wire--check-keys "TurnId" object '(value))
    (zettel-workspace-wire--decoded
     "TurnId"
     (list :value (zettel-workspace-wire--decode-string "TurnId" 'value object)))))

(defun zettel-workspace-wire-encode-turn-id (value)
  "Encode the TurnId plist VALUE `(:value)' as a protojson alist.
The id is an ECHO TOKEN: the daemon-minted value travels back verbatim,
never one Emacs builds itself."
  (zettel-workspace-wire--encoded
   "TurnId"
   (list (cons 'value (zettel-workspace-wire--encode-string
                       "TurnId" 'value (plist-get value :value))))))

;;;; ---- frontend.v1.FeedId ----

(defun zettel-workspace-wire-decode-feed-id (value)
  "Decode VALUE as a `frontend.v1.FeedId' plist `(:value)'.
The daemon-minted opaque row identity: clients echo it (navigation,
parenting, a footer jump target, the reply-to-a-past-response cursor) and
never parse it, so the codec keeps the value verbatim."
  (let ((object (zettel-workspace-wire--object "FeedId" value)))
    (zettel-workspace-wire--check-keys "FeedId" object '(value))
    (zettel-workspace-wire--decoded
     "FeedId"
     (list :value (zettel-workspace-wire--decode-string "FeedId" 'value object)))))

(defun zettel-workspace-wire-encode-feed-id (value)
  "Encode the FeedId plist VALUE `(:value)' as a protojson alist.
The id is an ECHO TOKEN: the opaque value the daemon minted travels back
verbatim, never one Emacs builds itself.  A non-string value is refused
here rather than sent for the daemon to reject."
  (zettel-workspace-wire--encoded
   "FeedId"
   (list (cons 'value (zettel-workspace-wire--encode-string
                       "FeedId" 'value (plist-get value :value))))))

;;;; ---- conversation.v1 user content ----
;;
;; Emacs PRODUCES a user message, and consumes exactly one: the held prompt
;; the host view hands back while it is being edited
;; (`HostHeldPromptEdit.said'), which is put into the composer.  The feed is
;; the webview's surface, so that is the decode half's only reader.

(defun zettel-workspace-wire-encode-text-block (value)
  "Encode the TextBlock plist VALUE `(:text)' as a protojson alist."
  (zettel-workspace-wire--encoded
   "TextBlock"
   (list (cons 'text (zettel-workspace-wire--encode-string
                      "TextBlock" 'text (plist-get value :text))))))

(defun zettel-workspace-wire-encode-image-block-path (value)
  "Encode the ImageBlockPath plist VALUE `(:path)' as a protojson alist."
  (zettel-workspace-wire--encoded
   "ImageBlockPath"
   (list (cons 'path (zettel-workspace-wire--encode-string
                      "ImageBlockPath" 'path (plist-get value :path))))))

(defun zettel-workspace-wire-encode-image-block-url (value)
  "Encode the ImageBlockUrl plist VALUE `(:url)' as a protojson alist."
  (zettel-workspace-wire--encoded
   "ImageBlockUrl"
   (list (cons 'url (zettel-workspace-wire--encode-string
                     "ImageBlockUrl" 'url (plist-get value :url))))))

(defun zettel-workspace-wire-encode-image-block-location (value)
  "Encode ImageBlock's `location' oneof VALUE.
WHICH kind of reference an image is travels by ARM, never sniffed from a
string, so the arm is required."
  (zettel-workspace-wire--encode-oneof
   "ImageBlock" 'location value
   ;; `path' and `url' each name a message whose own base encoder carries
   ;; the identical use-site name, so the base IS the use site.
   '((:path path zettel-workspace-wire-encode-image-block-path)
     (:url url zettel-workspace-wire-encode-image-block-url))))

(defun zettel-workspace-wire-encode-image-block (value)
  "Encode the ImageBlock plist VALUE `(:location :media-type)'."
  (zettel-workspace-wire--encoded
   "ImageBlock"
   (append
    (zettel-workspace-wire-encode-image-block-location (plist-get value :location))
    (list (cons 'mediaType (zettel-workspace-wire--encode-string
                            "ImageBlock" 'media_type
                            (plist-get value :media-type)))))))

(defun zettel-workspace-wire-encode-user-content-block-text (value)
  "Encode a UserContentBlock `text' arm VALUE as a TextBlock."
  (zettel-workspace-wire-encode-text-block value))

(defun zettel-workspace-wire-encode-user-content-block-image (value)
  "Encode a UserContentBlock `image' arm VALUE as an ImageBlock."
  (zettel-workspace-wire-encode-image-block value))

(defun zettel-workspace-wire-encode-user-content-block-block (value)
  "Encode UserContentBlock's `block' oneof VALUE.
The `unsupported' arm has no encoder ON PURPOSE: it is not a fallback, and
Emacs — which knows exactly what it composed — can never legitimately
produce one.  Naming it is therefore an unknown arm."
  (zettel-workspace-wire--encode-oneof
   "UserContentBlock" 'block value
   '((:text text zettel-workspace-wire-encode-user-content-block-text)
     (:image image zettel-workspace-wire-encode-user-content-block-image))))

(defun zettel-workspace-wire-encode-user-content-block (value)
  "Encode the UserContentBlock plist VALUE `(:arm :value)'."
  (zettel-workspace-wire--encoded
   "UserContentBlock"
   (zettel-workspace-wire-encode-user-content-block-block value)))

(defun zettel-workspace-wire-encode-user-content-blocks (values)
  "Encode UserContent's repeated `blocks' field VALUES."
  (zettel-workspace-wire--encode-repeated
   "UserContent" 'blocks values #'zettel-workspace-wire-encode-user-content-block))

(defun zettel-workspace-wire-encode-user-content (value)
  "Encode the UserContent plist VALUE `(:blocks)'.
Blocks travel in the order the person composed them, which is the order
they are shown."
  (zettel-workspace-wire--encoded
   "UserContent"
   (list (cons 'blocks (zettel-workspace-wire-encode-user-content-blocks
                        (plist-get value :blocks))))))

(defun zettel-workspace-wire-encode-user-said-content (value)
  "Encode UserSaid's `content' field VALUE as a UserContent."
  (zettel-workspace-wire-encode-user-content value))

(defun zettel-workspace-wire-encode-user-said (value)
  "Encode the UserSaid plist VALUE `(:content)'.
`content' is not optional: what a person said is the whole message."
  (zettel-workspace-wire--require-fields "UserSaid" value '(:content))
  (zettel-workspace-wire--encoded
   "UserSaid"
   (list (cons 'content (zettel-workspace-wire-encode-user-said-content
                         (plist-get value :content))))))

;;;; ---- conversation.v1 user content (DECODE, for a held-prompt edit) ----

(defun zettel-workspace-wire-decode-text-block (value)
  "Decode VALUE as a `TextBlock' plist `(:text)'."
  (let ((object (zettel-workspace-wire--object "TextBlock" value)))
    (zettel-workspace-wire--check-keys "TextBlock" object '(text))
    (zettel-workspace-wire--decoded
     "TextBlock"
     (list :text (zettel-workspace-wire--decode-string "TextBlock" 'text object)))))

(defun zettel-workspace-wire-decode-image-block-path (value)
  "Decode VALUE as an `ImageBlockPath' plist `(:path)'."
  (let ((object (zettel-workspace-wire--object "ImageBlockPath" value)))
    (zettel-workspace-wire--check-keys "ImageBlockPath" object '(path))
    (zettel-workspace-wire--decoded
     "ImageBlockPath"
     (list :path (zettel-workspace-wire--decode-string "ImageBlockPath" 'path object)))))

(defun zettel-workspace-wire-decode-image-block-url (value)
  "Decode VALUE as an `ImageBlockUrl' plist `(:url)'."
  (let ((object (zettel-workspace-wire--object "ImageBlockUrl" value)))
    (zettel-workspace-wire--check-keys "ImageBlockUrl" object '(url))
    (zettel-workspace-wire--decoded
     "ImageBlockUrl"
     (list :url (zettel-workspace-wire--decode-string "ImageBlockUrl" 'url object)))))

(defun zettel-workspace-wire-decode-image-block-location (object)
  "Decode `ImageBlock''s `location' oneof from OBJECT.
WHICH kind of reference is stated by arm, so an unset location is a breach."
  (zettel-workspace-wire--decode-oneof
   "ImageBlock" 'location object
   '((path :path zettel-workspace-wire-decode-image-block-path)
     (url :url zettel-workspace-wire-decode-image-block-url))))

(defun zettel-workspace-wire-decode-image-block (value)
  "Decode VALUE as an `ImageBlock' plist `(:location :media-type)'."
  (let ((object (zettel-workspace-wire--object "ImageBlock" value)))
    (zettel-workspace-wire--check-keys "ImageBlock" object '(path url mediaType))
    (zettel-workspace-wire--decoded
     "ImageBlock"
     (list :location (zettel-workspace-wire-decode-image-block-location object)
           :media-type (zettel-workspace-wire--decode-string "ImageBlock" 'mediaType object)))))

(defun zettel-workspace-wire-decode-unsupported-block (value)
  "Decode VALUE as an `UnsupportedBlock' plist `(:kind :raw)'.
RAW is the untyped Struct, kept verbatim: nothing is drawn from it."
  (let ((object (zettel-workspace-wire--object "UnsupportedBlock" value)))
    (zettel-workspace-wire--check-keys "UnsupportedBlock" object '(kind raw))
    (zettel-workspace-wire--decoded
     "UnsupportedBlock"
     (list :kind (zettel-workspace-wire--decode-string "UnsupportedBlock" 'kind object)
           :raw (zettel-workspace-wire--raw object 'raw)))))

(defun zettel-workspace-wire-decode-user-quote-block (value)
  "Decode VALUE as a `UserQuoteBlock' plist `(:text :quoted-row)'.
The bubble a prompt replied to, quoted ahead of the person's words."
  (let ((object (zettel-workspace-wire--object "UserQuoteBlock" value)))
    (zettel-workspace-wire--check-keys "UserQuoteBlock" object '(text quotedRow))
    (zettel-workspace-wire--decoded
     "UserQuoteBlock"
     (list :text (zettel-workspace-wire--decode-string "UserQuoteBlock" 'text object)
           :quoted-row (zettel-workspace-wire--decode-string "UserQuoteBlock" 'quotedRow object)))))

(defun zettel-workspace-wire-decode-user-content-block (value)
  "Decode VALUE as a `UserContentBlock', the oneof `(:arm :value)'.
A `quote' is the daemon's, composed when a prompt replied to a bubble: it
cannot be put back in the composer, which counts it among what it drops."
  (let ((object (zettel-workspace-wire--object "UserContentBlock" value)))
    (zettel-workspace-wire--check-keys "UserContentBlock" object '(text image unsupported quote))
    (zettel-workspace-wire--decoded
     "UserContentBlock"
     (zettel-workspace-wire--decode-oneof
      "UserContentBlock" 'block object
      '((text :text zettel-workspace-wire-decode-text-block)
        (image :image zettel-workspace-wire-decode-image-block)
        (unsupported :unsupported zettel-workspace-wire-decode-unsupported-block)
        (quote :quote zettel-workspace-wire-decode-user-quote-block))))))

(defun zettel-workspace-wire-decode-user-content (value)
  "Decode VALUE as a `UserContent' plist `(:blocks)', blocks in order."
  (let ((object (zettel-workspace-wire--object "UserContent" value)))
    (zettel-workspace-wire--check-keys "UserContent" object '(blocks))
    (zettel-workspace-wire--decoded
     "UserContent"
     (list :blocks (zettel-workspace-wire--decode-repeated
                    "UserContent" 'blocks object
                    #'zettel-workspace-wire-decode-user-content-block)))))

(defun zettel-workspace-wire-decode-user-said-content (value)
  "Decode UserSaid's `content' field VALUE as a UserContent."
  (zettel-workspace-wire-decode-user-content value))

(defun zettel-workspace-wire-decode-user-said (value)
  "Decode VALUE as a `UserSaid' plist `(:content)'.
`content' is REQUIRED: what a person said is the whole message."
  (let ((object (zettel-workspace-wire--object "UserSaid" value)))
    (zettel-workspace-wire--check-keys "UserSaid" object '(content))
    (zettel-workspace-wire--decoded
     "UserSaid"
     (list :content (zettel-workspace-wire--decode-message
                     "UserSaid" 'content object
                     #'zettel-workspace-wire-decode-user-said-content)))))

;;;; ---- conversation.v1.PromptOrigin (ENCODE only) ----

(defconst zettel-workspace-wire-prompt-origins
  '((:user-sent . "PROMPT_ORIGIN_USER_SENT")
    (:user-sent-and-hide . "PROMPT_ORIGIN_USER_SENT_AND_HIDE")
    (:user-sent-with-metaprompt . "PROMPT_ORIGIN_USER_SENT_WITH_METAPROMPT")
    (:user-sent-with-postfix . "PROMPT_ORIGIN_USER_SENT_WITH_POSTFIX")
    (:user-sent-with-prefix . "PROMPT_ORIGIN_USER_SENT_WITH_PREFIX")
    (:metaprompt-read . "PROMPT_ORIGIN_METAPROMPT_READ")
    (:command-diff-analysis . "PROMPT_ORIGIN_COMMAND_DIFF_ANALYSIS")
    (:command-explain-context . "PROMPT_ORIGIN_COMMAND_EXPLAIN_CONTEXT")
    (:command-explain-prompt . "PROMPT_ORIGIN_COMMAND_EXPLAIN_PROMPT")
    (:command-update-pr . "PROMPT_ORIGIN_COMMAND_UPDATE_PR")
    (:command-rebase . "PROMPT_ORIGIN_COMMAND_REBASE")
    (:command-create-or-update-pr . "PROMPT_ORIGIN_COMMAND_CREATE_OR_UPDATE_PR")
    (:panel-selection . "PROMPT_ORIGIN_PANEL_SELECTION")
    (:deferred-prompt . "PROMPT_ORIGIN_DEFERRED_PROMPT")
    (:legacy-host-prompt . "PROMPT_ORIGIN_LEGACY_HOST_PROMPT")
    (:gns-sockets-close . "PROMPT_ORIGIN_GNS_SOCKETS_CLOSE")
    (:legacy-host-eval-result . "PROMPT_ORIGIN_LEGACY_HOST_EVAL_RESULT")
    (:explain-config . "PROMPT_ORIGIN_EXPLAIN_CONFIG")
    (:webapp-user-sent . "PROMPT_ORIGIN_WEBAPP_USER_SENT")
    (:webapp-card-action . "PROMPT_ORIGIN_WEBAPP_CARD_ACTION")
    (:workspace-created . "PROMPT_ORIGIN_WORKSPACE_CREATED")
    (:merge-conflict-repair . "PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR")
    (:merge-test-repair . "PROMPT_ORIGIN_MERGE_TEST_REPAIR")
    (:merge-before-action . "PROMPT_ORIGIN_MERGE_BEFORE_ACTION")
    (:merge-after-action . "PROMPT_ORIGIN_MERGE_AFTER_ACTION")
    (:merge-displaced-turn-resume . "PROMPT_ORIGIN_MERGE_DISPLACED_TURN_RESUME")
    (:resume-after-restart . "PROMPT_ORIGIN_RESUME_AFTER_RESTART")
    (:command-thread-background . "PROMPT_ORIGIN_COMMAND_THREAD_BACKGROUND")
    (:command-terminal-output . "PROMPT_ORIGIN_COMMAND_TERMINAL_OUTPUT"))
  "The whole `conversation.v1.PromptOrigin' vocabulary, keyword to wire name.
UNSPECIFIED is deliberately ABSENT: every send site must choose a real
value, so the zero value has no elisp spelling to reach for by accident.
A test pins this table against the checked-in Go bindings, minus the
shim-only values, so an enum value landed in the proto without a keyword
here fails loudly.
Values listed in `zettel-workspace-wire-shim-only-prompt-origins' are ABSENT
too:
no client ever sends them.")

(defconst zettel-workspace-wire-shim-only-prompt-origins
  '("PROMPT_ORIGIN_VENDOR_STARTED" "PROMPT_ORIGIN_LINK_UNRESOLVED"
    "PROMPT_ORIGIN_MERGE_HANDBACK" "PROMPT_ORIGIN_WORKSPACE_RETARGETED"
    "PROMPT_ORIGIN_MERGE_COMPACT_AFTER"
    "PROMPT_ORIGIN_WORKSPACE_CREATE_FAILED" "PROMPT_ORIGIN_MERGE_QUEUE_NOTICE"
    "PROMPT_ORIGIN_MERGE_REVERT" "PROMPT_ORIGIN_DERIVED_WORKSPACE_NOTICE"
    "PROMPT_ORIGIN_OWNER_NOTICE" "PROMPT_ORIGIN_WORKSPACE_NOTICE"
    "PROMPT_ORIGIN_AGENT_SENT" "PROMPT_ORIGIN_WORKSPACE_COMPACT"
    "PROMPT_ORIGIN_DEPLOY_HOOK" "PROMPT_ORIGIN_SUBSECTION_PLACEMENT"
    "PROMPT_ORIGIN_REMOTE_CONTROL" "PROMPT_ORIGIN_MAIN_SYNC_REPAIR"
    "PROMPT_ORIGIN_PULL_REQUEST_NOTICE" "PROMPT_ORIGIN_FINISH_HOOK"
    "PROMPT_ORIGIN_GITHUB_MERGE_QUEUE_NOTICE" "PROMPT_ORIGIN_DEPLOY_MEDIATION"
    "PROMPT_ORIGIN_GITHUB_WORKFLOW_RUN_NOTICE"
    "PROMPT_ORIGIN_SLACK_THREAD_NOTICE" "PROMPT_ORIGIN_PRODUCTION_MEDIATION"
    "PROMPT_ORIGIN_MERGE_ENQUEUE_COMPACTION"
    "PROMPT_ORIGIN_CONFIGURATION_NOTICE"
    "PROMPT_ORIGIN_MODEL_CHANGE_CONTINUE"
    "PROMPT_ORIGIN_MERGE_MODEL_SWITCH")
  "PromptOrigin values no client ever sends: only the shim or the daemon does.
VENDOR_STARTED names a turn the vendor began on its own, which the shim
adopts; an editor submit carrying it would claim the vendor started a
turn the user in fact sent.  LINK_UNRESOLVED is the daemon's own question
after a clicked feed link resolved to no file.  MERGE_HANDBACK is the
daemon's report of how a detached merge ended.  WORKSPACE_RETARGETED is
the daemon's notice that a workspace's merge target changed.
MERGE_COMPACT_AFTER is the daemon's /compact of a workspace whose landing
child landed and asked to compact it after.  WORKSPACE_CREATE_FAILED
is the daemon's request that a repository's main-worktree workspace analyze
why a workspace create in it failed.  MERGE_QUEUE_NOTICE is the daemon's
notice to a merge queue subscriber that the queue changed.  MERGE_REVERT
is the daemon's brief asking a reopened merged workspace to revert its
merge.  DERIVED_WORKSPACE_NOTICE, OWNER_NOTICE and WORKSPACE_NOTICE are the
daemon's notices to a workspace another was cut or forked from, to a
child's owner, and to a workspace subscriber.  AGENT_SENT is a prompt an
agent sent through the agent API, and WORKSPACE_COMPACT the compaction it
asked for.  DEPLOY_HOOK is a deploy's deploy-stage prompt hook.
SUBSECTION_PLACEMENT is the daemon's brief asking a workspace that left
its one-shot state to file itself into a sidebar subsection.
REMOTE_CONTROL is a prompt typed on claude.ai into a workspace whose
remote control is on, which the shim adopts as the turn's first row.
MAIN_SYNC_REPAIR is the daemon's brief asking a repository's main
workspace to repair a main checkout it could not fast-forward, and
PULL_REQUEST_NOTICE its notice of a followed pull request's activity.
GITHUB_MERGE_QUEUE_NOTICE is its notice of a followed GitHub merge queue's
movement, and GITHUB_WORKFLOW_RUN_NOTICE its one notice that a GitHub
Actions run a workspace waited on finished.  FINISH_HOOK is a
finish-stage prompt hook the daemon sends a finishing workspace before
its deploy is put in line.
SLACK_THREAD_NOTICE is its digest of a subscribed Slack thread's new
messages.  MERGE_ENQUEUE_COMPACTION is the daemon's /compact of a
workspace whose merge is about to enter the merge queue.
CONFIGURATION_NOTICE is the Configuration Monitor's notice that a
workspace met a feature the user has not configured.
MODEL_CHANGE_CONTINUE is the daemon's hidden continue after a held model
change the user forced through the held tray.  MERGE_MODEL_SWITCH is the
model switch a workspace's own merge submits as a session act.
None has an elisp spelling at all.")

(defun zettel-workspace-wire-encode-prompt-origin (value)
  "Encode the PromptOrigin keyword VALUE as its protojson enum name.
The vocabulary is CLOSED and durable — a stored turn is traced back to the
exact editor situation that caused it — so an unknown keyword, and
`:unspecified' in particular, is refused before the request is built."
  (let ((name (cdr (assq value zettel-workspace-wire-prompt-origins))))
    (unless name
      (zettel-workspace-wire--fail "PromptOrigin" 'origin "unknown prompt origin"))
    (zettel-workspace-wire--encoded "PromptOrigin" name)))

;;;; ---- zettel.v1.DrainReason ----

(defun zettel-workspace-wire-decode-drain-reason-deploy (value)
  "Decode VALUE as the empty message `DrainReasonDeploy'."
  (zettel-workspace-wire--decode-empty "DrainReasonDeploy" value))

(defun zettel-workspace-wire-decode-drain-reason-maintenance (value)
  "Decode VALUE as the empty message `DrainReasonMaintenance'."
  (zettel-workspace-wire--decode-empty "DrainReasonMaintenance" value))

(defun zettel-workspace-wire-decode-drain-reason-operator (value)
  "Decode VALUE as `DrainReasonOperator', a plist `(:note)'."
  (let ((object (zettel-workspace-wire--object "DrainReasonOperator" value)))
    (zettel-workspace-wire--check-keys "DrainReasonOperator" object '(note))
    (zettel-workspace-wire--decoded
     "DrainReasonOperator"
     (list :note (zettel-workspace-wire--decode-string
                  "DrainReasonOperator" 'note object)))))

(defun zettel-workspace-wire-decode-drain-reason-kind (value)
  "Decode DrainReason's `kind' oneof from VALUE.
THE ARM IS THE REASON — never a bare string; the detail lives inside the
one arm that owns it."
  (let ((object (zettel-workspace-wire--object "DrainReason" value)))
    (zettel-workspace-wire--check-keys "DrainReason" object '(deploy maintenance operator))
    (zettel-workspace-wire--decode-oneof
     "DrainReason" 'kind object
     '((deploy :deploy zettel-workspace-wire-decode-drain-reason-deploy)
       (maintenance :maintenance zettel-workspace-wire-decode-drain-reason-maintenance)
       (operator :operator zettel-workspace-wire-decode-drain-reason-operator)))))

(defun zettel-workspace-wire-decode-drain-reason (value)
  "Decode VALUE as a `DrainReason' oneof plist `(:arm :value)'."
  (zettel-workspace-wire--decoded
   "DrainReason" (zettel-workspace-wire-decode-drain-reason-kind value)))

(defun zettel-workspace-wire-encode-drain-reason-deploy (value)
  "Encode the empty message `DrainReasonDeploy' from VALUE."
  (zettel-workspace-wire--encode-empty "DrainReasonDeploy" value))

(defun zettel-workspace-wire-encode-drain-reason-maintenance (value)
  "Encode the empty message `DrainReasonMaintenance' from VALUE."
  (zettel-workspace-wire--encode-empty "DrainReasonMaintenance" value))

(defun zettel-workspace-wire-encode-drain-reason-operator (value)
  "Encode the DrainReasonOperator plist VALUE `(:note)'.
The note is REQUIRED non-blank; a blank note is refused at the request
rather than sent for the daemon to reject."
  (let ((note (zettel-workspace-wire--encode-string
               "DrainReasonOperator" 'note (plist-get value :note))))
    (when (string-blank-p note)
      (zettel-workspace-wire--fail "DrainReasonOperator" 'note "operator note is blank"))
    (zettel-workspace-wire--encoded "DrainReasonOperator" (list (cons 'note note)))))

(defun zettel-workspace-wire-encode-drain-reason-kind (value)
  "Encode DrainReason's `kind' oneof VALUE."
  (zettel-workspace-wire--encode-oneof
   "DrainReason" 'kind value
   '((:deploy deploy zettel-workspace-wire-encode-drain-reason-deploy)
     (:maintenance maintenance zettel-workspace-wire-encode-drain-reason-maintenance)
     (:operator operator zettel-workspace-wire-encode-drain-reason-operator))))

(defun zettel-workspace-wire-encode-drain-reason (value)
  "Encode the DrainReason oneof plist VALUE `(:arm :value)'."
  (zettel-workspace-wire--encoded
   "DrainReason" (zettel-workspace-wire-encode-drain-reason-kind value)))

;;;; ---- zettel.v1.WorkspacePriority (ENCODE only) ----

(defun zettel-workspace-wire-encode-workspace-priority-p05 (value)
  "Encode the empty message `WorkspacePriorityP05' from VALUE."
  (zettel-workspace-wire--encode-empty "WorkspacePriorityP05" value))

(defun zettel-workspace-wire-encode-workspace-priority-p1 (value)
  "Encode the empty message `WorkspacePriorityP1' from VALUE."
  (zettel-workspace-wire--encode-empty "WorkspacePriorityP1" value))

(defun zettel-workspace-wire-encode-workspace-priority-p2 (value)
  "Encode the empty message `WorkspacePriorityP2' from VALUE."
  (zettel-workspace-wire--encode-empty "WorkspacePriorityP2" value))

(defun zettel-workspace-wire-encode-workspace-priority-p3 (value)
  "Encode the empty message `WorkspacePriorityP3' from VALUE."
  (zettel-workspace-wire--encode-empty "WorkspacePriorityP3" value))

(defun zettel-workspace-wire-encode-workspace-priority-level (value)
  "Encode WorkspacePriority's `level' oneof VALUE — highest arm first."
  (zettel-workspace-wire--encode-oneof
   "WorkspacePriority" 'level value
   '((:p05 p05 zettel-workspace-wire-encode-workspace-priority-p05)
     (:p1 p1 zettel-workspace-wire-encode-workspace-priority-p1)
     (:p2 p2 zettel-workspace-wire-encode-workspace-priority-p2)
     (:p3 p3 zettel-workspace-wire-encode-workspace-priority-p3))))

(defun zettel-workspace-wire-encode-workspace-priority (value)
  "Encode the WorkspacePriority oneof plist VALUE `(:arm :value)'."
  (zettel-workspace-wire--encoded
   "WorkspacePriority" (zettel-workspace-wire-encode-workspace-priority-level value)))

;;;; ---- zettel.v1 SessionFault arm messages (shared leaf) ----
;;
;; The fault classes the session controller mints.  They are declared
;; once in the proto and carried by TWO parents — `SessionFault' on the
;; SessionHealth response (wire-verbs.el) and `HostFault' on the host stream
;; (wire-host.el) — because a session's fault classes do not change with the
;; stream that reports them.  Validation lives ONCE per message, so the base
;; decoders live here, in the leaf both files already lean on; each parent
;; keeps its own use-site wrappers and its own `kind' oneof decoder.

(defun zettel-workspace-wire-decode-session-fault-shim-start-failed (value)
  "Decode VALUE as `SessionFaultShimStartFailed', a plist (`:exit-code'
`:stderr-tail')."
  (let ((object (zettel-workspace-wire--object "SessionFaultShimStartFailed" value)))
    (zettel-workspace-wire--check-keys "SessionFaultShimStartFailed" object '(exitCode stderrTail))
    (zettel-workspace-wire--decoded
     "SessionFaultShimStartFailed"
     (list :exit-code (zettel-workspace-wire--decode-int32
                    "SessionFaultShimStartFailed" 'exitCode object)
           :stderr-tail (zettel-workspace-wire--decode-string
                    "SessionFaultShimStartFailed" 'stderrTail object)))))

(defun zettel-workspace-wire-decode-session-fault-shim-died (value)
  "Decode VALUE as `SessionFaultShimDied', a plist (`:exit-code')."
  (let ((object (zettel-workspace-wire--object "SessionFaultShimDied" value)))
    (zettel-workspace-wire--check-keys "SessionFaultShimDied" object '(exitCode))
    (zettel-workspace-wire--decoded
     "SessionFaultShimDied"
     (list :exit-code (zettel-workspace-wire--decode-int32
                    "SessionFaultShimDied" 'exitCode object)))))

(defun zettel-workspace-wire-decode-session-fault-link-severed (value)
  "Decode VALUE as the empty message `SessionFaultLinkSevered'."
  (zettel-workspace-wire--decode-empty "SessionFaultLinkSevered" value))

(defun zettel-workspace-wire-decode-session-fault-resume-failed (value)
  "Decode VALUE as `SessionFaultResumeFailed', a plist (`:cause')."
  (let ((object (zettel-workspace-wire--object "SessionFaultResumeFailed" value)))
    (zettel-workspace-wire--check-keys "SessionFaultResumeFailed" object '(cause))
    (zettel-workspace-wire--decoded
     "SessionFaultResumeFailed"
     (list :cause (zettel-workspace-wire--decode-string
                    "SessionFaultResumeFailed" 'cause object)))))

(defun zettel-workspace-wire-decode-session-fault-bounce-died (value)
  "Decode VALUE as the empty message `SessionFaultBounceDied'."
  (zettel-workspace-wire--decode-empty "SessionFaultBounceDied" value))

(defun zettel-workspace-wire-decode-session-fault-bounce-unknown (value)
  "Decode VALUE as the empty message `SessionFaultBounceUnknown'."
  (zettel-workspace-wire--decode-empty "SessionFaultBounceUnknown" value))

(defun zettel-workspace-wire-decode-session-fault-classifier-failed (value)
  "Decode VALUE as `SessionFaultClassifierFailed', a plist (`:detail')."
  (let ((object (zettel-workspace-wire--object "SessionFaultClassifierFailed" value)))
    (zettel-workspace-wire--check-keys "SessionFaultClassifierFailed" object '(detail))
    (zettel-workspace-wire--decoded
     "SessionFaultClassifierFailed"
     (list :detail (zettel-workspace-wire--decode-string
                    "SessionFaultClassifierFailed" 'detail object)))))

(defun zettel-workspace-wire-decode-session-fault-shim-reported (value)
  "Decode VALUE as `SessionFaultShimReported', a plist (`:component' `:kind')."
  (let ((object (zettel-workspace-wire--object "SessionFaultShimReported" value)))
    (zettel-workspace-wire--check-keys "SessionFaultShimReported" object '(component kind))
    (zettel-workspace-wire--decoded
     "SessionFaultShimReported"
     (list :component (zettel-workspace-wire--decode-string
                    "SessionFaultShimReported" 'component object)
           :kind (zettel-workspace-wire--decode-string
                    "SessionFaultShimReported" 'kind object)))))

(defun zettel-workspace-wire-decode-session-fault-conversation-abandoned (value)
  "Decode VALUE as `SessionFaultConversationAbandoned', a plist
(`:vendor-session-id').
A recorded conversation whose transcript was gone at bring-up: the session
came up FRESH and the old vendor session id was left behind.  NOT a failure
to serve — the workspace has a live session — it is the record of what was
abandoned, which is why it is its own arm and not a resume failure."
  (let ((object (zettel-workspace-wire--object "SessionFaultConversationAbandoned" value)))
    (zettel-workspace-wire--check-keys "SessionFaultConversationAbandoned" object '(vendorSessionId))
    (zettel-workspace-wire--decoded
     "SessionFaultConversationAbandoned"
     (list :vendor-session-id (zettel-workspace-wire--decode-string
                    "SessionFaultConversationAbandoned" 'vendorSessionId object)))))

(defun zettel-workspace-wire-decode-session-fault-session-absent (value)
  "Decode VALUE as the empty message `SessionFaultSessionAbsent'.
The LIVENESS PROBE'S OWN observation: this workspace has no live session at
all.  Nothing RAISED it — no shim reported it and no controller opened it, so
it is never a recorded fault — it is what the probe answers when there is
nothing there to answer for itself.  Empty: the arm is the whole fact."
  (zettel-workspace-wire--decode-empty "SessionFaultSessionAbsent" value))

(defun zettel-workspace-wire-decode-session-fault-watch-open-refused (value)
  "Decode VALUE as `SessionFaultWatchOpenRefused', a plist
(`:operation' `:handle').
A shim watch OPEN the shim REFUSED for a handle nothing announced: the
daemon and the shim disagree about what exists.  NOT a severed link — the
shim answered the open, so the hop is serving and a redial would change
nothing, which is why it is its own arm beside `link_severed'."
  (let ((object (zettel-workspace-wire--object "SessionFaultWatchOpenRefused" value)))
    (zettel-workspace-wire--check-keys "SessionFaultWatchOpenRefused" object '(operation handle))
    (zettel-workspace-wire--decoded
     "SessionFaultWatchOpenRefused"
     (list :operation (zettel-workspace-wire--decode-string
                    "SessionFaultWatchOpenRefused" 'operation object)
           :handle (zettel-workspace-wire--decode-string
                    "SessionFaultWatchOpenRefused" 'handle object)))))

(defun zettel-workspace-wire-decode-session-fault-daemon-state-unreadable (value)
  "Decode VALUE as `SessionFaultDaemonStateUnreadable', a plist (`:cause').
The health reporter's own fault: the daemon's state client would not answer,
so the workspace's recorded faults could not be read at all.  It says THE
ANSWER IS INCOMPLETE, not that the session is broken — every other arm here
is a condition of the session, and this one is a condition of the reporting."
  (let ((object (zettel-workspace-wire--object "SessionFaultDaemonStateUnreadable" value)))
    (zettel-workspace-wire--check-keys "SessionFaultDaemonStateUnreadable" object '(cause))
    (zettel-workspace-wire--decoded
     "SessionFaultDaemonStateUnreadable"
     (list :cause (zettel-workspace-wire--decode-string
                    "SessionFaultDaemonStateUnreadable" 'cause object)))))

(defun zettel-workspace-wire-decode-session-fault-adoption-window-expired (value)
  "Decode VALUE as `SessionFaultAdoptionWindowExpired', a plist
(`:adoption-window').
A handover whose adoption window ran out with this workspace unclaimed: the
successor never took it.  DaemonFault spells the DAEMON-scoped arm; this is
the WORKSPACE's own, because the rollout controller records the expiry
against the workspace it was handing over and the daemon-health filter
\(workspace-bound faults are SessionHealth's answer) passes it here."
  (let ((object (zettel-workspace-wire--object "SessionFaultAdoptionWindowExpired" value)))
    (zettel-workspace-wire--check-keys "SessionFaultAdoptionWindowExpired" object '(adoptionWindow))
    (zettel-workspace-wire--decoded
     "SessionFaultAdoptionWindowExpired"
     (list :adoption-window (zettel-workspace-wire--decode-string
                    "SessionFaultAdoptionWindowExpired" 'adoptionWindow object)))))

(defun zettel-workspace-wire-decode-session-fault-final-answer-unresolved (value)
  "Decode VALUE as `SessionFaultFinalAnswerUnresolved', a plist
(`:turn' `:unit' `:why').
A turn that concluded with NO GREEN ANSWER STANDING: the terminal named no
answering response while the turn drew prose, the answer it named resolves to
no drawn row, or an open response went silent.  NOT a failure to serve — the
session is healthy and the prose is on screen — so it never escalates the
footer's status; `why' is the substatus, and it is carried HERE rather than in
the status cell for exactly that reason."
  (let ((object (zettel-workspace-wire--object "SessionFaultFinalAnswerUnresolved" value)))
    (zettel-workspace-wire--check-keys "SessionFaultFinalAnswerUnresolved" object '(turn unit why))
    (zettel-workspace-wire--decoded
     "SessionFaultFinalAnswerUnresolved"
     (list :turn (zettel-workspace-wire--decode-string
                    "SessionFaultFinalAnswerUnresolved" 'turn object)
           :unit (zettel-workspace-wire--decode-string
                    "SessionFaultFinalAnswerUnresolved" 'unit object)
           :why (zettel-workspace-wire--decode-string
                    "SessionFaultFinalAnswerUnresolved" 'why object)))))

(defun zettel-workspace-wire-decode-session-fault-vendor-start-retrying (value)
  "Decode VALUE as `SessionFaultVendorStartRetrying', a plist
(`:failed-attempts' `:cause' `:failing-since-ms').
The vendor did not start and the daemon is retrying on its capped backoff;
`failing-since-ms' anchors the retry window and is epoch milliseconds."
  (let ((object (zettel-workspace-wire--object "SessionFaultVendorStartRetrying" value)))
    (zettel-workspace-wire--check-keys "SessionFaultVendorStartRetrying" object
                                 '(failedAttempts cause failingSinceMs))
    (zettel-workspace-wire--decoded
     "SessionFaultVendorStartRetrying"
     (list :failed-attempts (zettel-workspace-wire--decode-uint32
                             "SessionFaultVendorStartRetrying" 'failedAttempts object)
           :cause (zettel-workspace-wire--decode-string
                   "SessionFaultVendorStartRetrying" 'cause object)
           :failing-since-ms (zettel-workspace-wire--decode-int64
                              "SessionFaultVendorStartRetrying" 'failingSinceMs object)))))

(defun zettel-workspace-wire-decode-session-fault-vendor-start-rejected (value)
  "Decode VALUE as `SessionFaultVendorStartRejected', a plist (`:cause').
The vendor refused the start for a reason retrying cannot change."
  (let ((object (zettel-workspace-wire--object "SessionFaultVendorStartRejected" value)))
    (zettel-workspace-wire--check-keys "SessionFaultVendorStartRejected" object '(cause))
    (zettel-workspace-wire--decoded
     "SessionFaultVendorStartRejected"
     (list :cause (zettel-workspace-wire--decode-string
                   "SessionFaultVendorStartRejected" 'cause object)))))

(defun zettel-workspace-wire-decode-session-fault-vendor-start-failed (value)
  "Decode VALUE as `SessionFaultVendorStartFailed', a plist
(`:failed-attempts' `:last-cause' `:failing-since-ms').
The vendor failed every attempt for the whole retry window; the daemon gave up."
  (let ((object (zettel-workspace-wire--object "SessionFaultVendorStartFailed" value)))
    (zettel-workspace-wire--check-keys "SessionFaultVendorStartFailed" object
                                 '(failedAttempts lastCause failingSinceMs))
    (zettel-workspace-wire--decoded
     "SessionFaultVendorStartFailed"
     (list :failed-attempts (zettel-workspace-wire--decode-uint32
                             "SessionFaultVendorStartFailed" 'failedAttempts object)
           :last-cause (zettel-workspace-wire--decode-string
                        "SessionFaultVendorStartFailed" 'lastCause object)
           :failing-since-ms (zettel-workspace-wire--decode-int64
                              "SessionFaultVendorStartFailed" 'failingSinceMs object)))))

(defun zettel-workspace-wire-decode-session-fault-keepalive-undelivered (value)
  "Decode VALUE as `SessionFaultKeepaliveUndelivered', a plist
(`:cause' `:due-at-ms').
A keep-alive the cache keeper owed the workspace and did not deliver: it
could not be armed or sent, or the cache lapsed after it came due.
`:due-at-ms' is 0 when the keeper could not time it."
  (let ((object (zettel-workspace-wire--object "SessionFaultKeepaliveUndelivered" value)))
    (zettel-workspace-wire--check-keys "SessionFaultKeepaliveUndelivered" object '(cause dueAtMs))
    (zettel-workspace-wire--decoded
     "SessionFaultKeepaliveUndelivered"
     (list :cause (zettel-workspace-wire--decode-string
                   "SessionFaultKeepaliveUndelivered" 'cause object)
           :due-at-ms (zettel-workspace-wire--decode-int64
                       "SessionFaultKeepaliveUndelivered" 'dueAtMs object)))))

;;;; ---- conversation.v1.LockHolderFailure ----

(defun zettel-workspace-wire-decode-lock-holder-spawn-failed (value)
  "Decode VALUE as `LockHolderSpawnFailed', a plist (`:os-error').
The shim's lock holder could not be spawned at all."
  (let ((object (zettel-workspace-wire--object "LockHolderSpawnFailed" value)))
    (zettel-workspace-wire--check-keys "LockHolderSpawnFailed" object '(osError))
    (zettel-workspace-wire--decoded
     "LockHolderSpawnFailed"
     (list :os-error (zettel-workspace-wire--decode-string "LockHolderSpawnFailed" 'osError object)))))

(defun zettel-workspace-wire-decode-lock-holder-exited (value)
  "Decode VALUE as `LockHolderExited', a plist (`:code' `:stderr').
The holder exited before it held the lock, with a code other than 3."
  (let ((object (zettel-workspace-wire--object "LockHolderExited" value)))
    (zettel-workspace-wire--check-keys "LockHolderExited" object '(code stderr))
    (zettel-workspace-wire--decoded
     "LockHolderExited"
     (list :code (zettel-workspace-wire--decode-int32 "LockHolderExited" 'code object)
           :stderr (zettel-workspace-wire--decode-string "LockHolderExited" 'stderr object)))))

(defun zettel-workspace-wire-decode-lock-holder-signaled (value)
  "Decode VALUE as `LockHolderSignaled', a plist (`:signal' `:stderr').
A signal killed the holder before it held the lock."
  (let ((object (zettel-workspace-wire--object "LockHolderSignaled" value)))
    (zettel-workspace-wire--check-keys "LockHolderSignaled" object '(signal stderr))
    (zettel-workspace-wire--decoded
     "LockHolderSignaled"
     (list :signal (zettel-workspace-wire--decode-string "LockHolderSignaled" 'signal object)
           :stderr (zettel-workspace-wire--decode-string "LockHolderSignaled" 'stderr object)))))

(defun zettel-workspace-wire-decode-lock-holder-misanswered (value)
  "Decode VALUE as `LockHolderMisanswered', a plist (`:line').
The holder's first line was not `locked'."
  (let ((object (zettel-workspace-wire--object "LockHolderMisanswered" value)))
    (zettel-workspace-wire--check-keys "LockHolderMisanswered" object '(line))
    (zettel-workspace-wire--decoded
     "LockHolderMisanswered"
     (list :line (zettel-workspace-wire--decode-string "LockHolderMisanswered" 'line object)))))

(defun zettel-workspace-wire-decode-lock-holder-silent (value)
  "Decode VALUE as `LockHolderSilent', a plist (`:timeout-ms').
The holder neither answered nor exited inside the shim's bound."
  (let ((object (zettel-workspace-wire--object "LockHolderSilent" value)))
    (zettel-workspace-wire--check-keys "LockHolderSilent" object '(timeoutMs))
    (zettel-workspace-wire--decoded
     "LockHolderSilent"
     (list :timeout-ms (zettel-workspace-wire--decode-uint32 "LockHolderSilent" 'timeoutMs object)))))

(defun zettel-workspace-wire-decode-lock-holder-failure (value)
  "Decode VALUE as `conversation.v1.LockHolderFailure', a plist
\(`:binary' `:how'), `:how' being (:arm ARM :value V).
How the shim's own kernel-lock holder failed.  The arm is the account, so
an unset `how' is a contract breach."
  (let ((object (zettel-workspace-wire--object "LockHolderFailure" value)))
    (zettel-workspace-wire--check-keys "LockHolderFailure" object
                                 '(binary spawnFailed exited signaled misanswered silent))
    (zettel-workspace-wire--decoded
     "LockHolderFailure"
     (list :binary (zettel-workspace-wire--decode-string "LockHolderFailure" 'binary object)
           :how (zettel-workspace-wire--decode-oneof
                 "LockHolderFailure" "how" object
                 (list (list 'spawnFailed :spawn-failed #'zettel-workspace-wire-decode-lock-holder-spawn-failed)
                       (list 'exited :exited #'zettel-workspace-wire-decode-lock-holder-exited)
                       (list 'signaled :signaled #'zettel-workspace-wire-decode-lock-holder-signaled)
                       (list 'misanswered :misanswered #'zettel-workspace-wire-decode-lock-holder-misanswered)
                       (list 'silent :silent #'zettel-workspace-wire-decode-lock-holder-silent)))))))

;;;; ---- Shared refusal arms ----

(defun zettel-workspace-wire-decode-inside-temporary-directory (message-name value)
  "Decode VALUE as MESSAGE-NAME, an `inside_temporary_directory' refusal arm.
RegisterWorkspaceError, RegisterRepositoryError and CreateWorkspaceError
each declare their own `<Rpc>InsideTemporaryDirectory' message, and all
three are the SAME two fields: the refused directory and the temporary
root it lies inside, both canonical (owner ruling, 2026-10-06: Zettel
does not register temporary folders).  One decoder serves the three so
their shape cannot drift.  Answers the plist (:dir DIR :temporary-root ROOT)."
  (let ((object (zettel-workspace-wire--object message-name value)))
    (zettel-workspace-wire--check-keys message-name object '(dir temporaryRoot))
    (zettel-workspace-wire--decoded
     message-name
     (list :dir (zettel-workspace-wire--decode-string message-name 'dir object)
           :temporary-root (zettel-workspace-wire--decode-string message-name 'temporaryRoot object)))))

(provide 'wire-common)

;;; wire-common.el ends here
