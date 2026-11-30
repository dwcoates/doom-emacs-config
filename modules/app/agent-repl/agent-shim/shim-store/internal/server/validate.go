package server

import (
	"fmt"

	"agentrepl/protohelpers/storewrite"

	"agentrepl/shim-store/internal/db"

	conversationv1 "agentrepl/proto/conversation/v1"
	storev1 "agentrepl/proto/store/v1"
)

// The refusal sites. THESE ARE THE VOCABULARY the failure `kind` arms are
// derived from later, so each names one real place the store says no — never a
// grab-bag "invalid request".
//
// THE VALIDATION INVARIANT: an unset non-optional field is illegal, and
// absence is spelled with optional presence, never with "" or 0. Every site
// below is one field that must be there and is not, or one identity the store
// does not recognize.
const (
	SiteProducerEmpty       = storewrite.SiteProducerEmpty
	SiteBatchMissing        = storewrite.SiteBatchMissing
	SiteBatchEmpty          = storewrite.SiteBatchEmpty
	SiteEntryPlaneUnset     = storewrite.SiteEntryPlaneUnset
	SiteEntryWriteIDEmpty   = storewrite.SiteEntryWriteIDEmpty
	SiteEntryUpsertKeyEmpty = storewrite.SiteEntryUpsertKeyEmpty
	SiteEntryArmUnset       = storewrite.SiteEntryArmUnset
	SiteCursorFileIDEmpty   = storewrite.SiteCursorFileIDEmpty
	SiteAgentIDEmpty        = "agent_id_empty"
	SitePointerEmpty        = "pointer_empty"
	SiteTokenEmpty          = "token_empty"
	SiteUnknownWatchToken   = "unknown_watch_token"
	// SiteWatchTokenPreviousLife is a watch token minted by a previous life of
	// the store, which has since restarted: a designed case, recorded at INFO.
	SiteWatchTokenPreviousLife = "watch_token_previous_life"
	SiteFileIDEmpty            = "file_id_empty"
	SiteShapeHashEmpty         = storewrite.SiteShapeHashEmpty
	SiteShapeKindEmpty         = storewrite.SiteShapeKindEmpty
	SiteShapeStructureEmpty    = storewrite.SiteShapeStructureEmpty
	SiteShapeSeenMsUnset       = storewrite.SiteShapeSeenMsUnset
	SiteShapeUnset             = storewrite.SiteShapeUnset
	SiteShapeKindFilterEmpty   = "shape_kind_filter_empty"
	SiteDatabaseFailure        = "database_failure"
	SiteWorkflowNotImplemented = "workflow_not_implemented"
	SiteStreamNotFlushable     = "stream_not_flushable"
	SiteRunEmpty               = "run_empty"
	SiteVendorTaskEmpty        = "vendor_task_empty"
	SiteRunIDEmpty             = "run_id_empty"
	SiteAnnouncedBeforeInvalid = "announced_before_invalid"
	SiteUnitEmpty              = "unit_empty"
	SiteDeliveryEmpty          = "delivery_empty"
	SiteUnknownBashRun         = "unknown_bash_run"
	SiteWatchBufferOverflow    = "watch_buffer_overflow"
	// SiteStoreShuttingDown is a run's watch the store's shutdown ended
	// before the run's terminal: Unavailable, so the caller re-opens.
	SiteStoreShuttingDown = "store_shutting_down"
	// SitePositionUnset is a ReadAgentPage that names no position arm: the
	// verb has no newest-page arm, so an unset position asks for nothing.
	SitePositionUnset = "position_unset"
)

// The sites internal/db decides, ALIASED rather than restated.
//
// The storage layer owns every refusal about what is INSIDE a frame, because
// this layer opens only the envelope. Spelling the strings twice would let the
// site a record is logged under drift from the site the layer that raised it
// meant, so there is exactly one definition and this is a reference to it.
const (
	SiteStoreRefusedRequest   = db.SiteStoreRefusedRequest
	SiteStalePointer          = db.SiteStalePointer
	SiteUpsertChangesIdentity = db.SiteUpsertChangesIdentity
	SitePageBookMismatch      = db.SitePageBookMismatch
	SiteResidueRawUnset       = db.SiteResidueRawUnset
	SiteBashTailOverCap       = db.SiteBashTailOverCap
	SiteKeepaliveRetired      = db.SiteKeepaliveRetired
	SiteUnknownAgent          = db.SiteUnknownAgent
	SiteSessionEmpty          = db.SiteSessionEmpty
	SiteWriteClassUnset       = db.SiteWriteClassUnset
	// The conversion heal's sites, decided inside the batch by internal/db.
	SiteConversionVersionPlane = db.SiteConversionVersionPlane
	SiteCursorConversionUnset  = db.SiteCursorConversionUnset
	SiteRetirementInvalid      = db.SiteRetirementInvalid
	// The conversation place's sites: a stated place and a `through` bound
	// must each name a positive instant.
	SitePlaceNotPositive   = db.SitePlaceNotPositive
	SiteThroughNotPositive = db.SiteThroughNotPositive
	// A file-plane LOST terminal over a run the record holds as ended.
	SiteLostOverSettled = db.SiteLostOverSettled
)

// refusalClass is WHICH FAILURE ARM a refusal becomes.
//
// It is not the same thing as the site. A site says which of the store's many
// checks said no — the vocabulary an operator counts by — while the class says
// which typed arm the caller receives, and several sites map to one arm. Keeping
// them apart is what lets a new site be added without inventing a wire arm for
// it.
type refusalClass int

const (
	// classInvalid is a request the caller must FIX; retrying the same bytes
	// cannot help.
	classInvalid refusalClass = iota
	// classStalePointer is a well-formed pointer naming no row of its book —
	// an ordinary race the caller recovers from by re-opening.
	classStalePointer
	// classStorage is the database failing; a retry may succeed.
	classStorage
	// classNotImplemented is a verb this wave does not answer.
	classNotImplemented
	// classUnknownAgent is a well-formed agent id naming no book of this store.
	// It is neither a request to fix nor a race to repaint: the target does not
	// exist, and the shim maps it to NotFound.
	classUnknownAgent
	// classUnknownRun is a well-formed run id naming no row of this store yet.
	// WatchBashRun answers it with a transport NotFound (it has no failure
	// arm), and the caller that announced the run re-asks until the rows land.
	classUnknownRun
)

// armName is the WIRE ARM this class becomes, spelled as the proto spells it.
//
// It is what `refusal_kind` carries, so a log reader counts refusals by the
// answer the caller actually received rather than by re-deriving it from the
// site. A class with no arm would be a refusal the store could not answer, so
// the default is deliberately unreachable rather than an empty string quietly
// dropped from the record.
func (c refusalClass) armName() string {
	switch c {
	case classInvalid:
		return "invalid_request"
	case classStalePointer:
		return "stale_pointer"
	case classStorage:
		return "storage_failure"
	case classNotImplemented:
		return "not_implemented"
	case classUnknownAgent:
		return "unknown_agent"
	case classUnknownRun:
		// NO PROTO ARM: WatchBashRun refuses at the transport, so the kind
		// is the Connect code the caller receives.
		return "not_found"
	default:
		panic(fmt.Sprintf("shim-store server: refusal class %d has no wire arm", int(c)))
	}
}

// logLevel is the SEVERITY the one normal-level record of a refusal of this
// class is written at.
//
// THE LEVEL IS A PROPERTY OF THE CLASS, never of the call site and never of the
// message text. A refusal's severity is a claim about whether something is
// WRONG, and only the class knows: switching on a site would give one arm two
// severities depending on which check happened to fire, and switching on the
// detail string would make the log level depend on prose.
//
// EVERY CLASS IS LOUD EXCEPT classUnknownAgent, and that one is not an
// exemption granted to make a log quiet — it is the one class whose refusal is
// the verb's ORDINARY ANSWER rather than a report of a fault:
//
//   - classInvalid is a caller that sent something illegal, classStalePointer a
//     caller that must repaint, classStorage the database failing,
//     classNotImplemented a verb this wave cannot answer. Each is a warn (the
//     storage failure's own error record is written by internal/db) because
//     each says something is wrong somewhere.
//   - classUnknownAgent answers an EXISTENCE QUESTION with "no". OpenAgentSession
//     is the only verb that asks it, and both of the populations that reach it —
//     a consumer opening a page against an agent whose first row has not landed
//     yet, and a consumer holding a stale or mistyped target — send byte-identical
//     requests. The store cannot tell them apart, because the expectation lives
//     in the CALLER: only the caller knows whether it vouches for the agent. The
//     caller is also where the distinction is already acted on — a shim that
//     vouches opens `vouched` and is served the empty book, never refused, and
//     one that does not surfaces the refusal as a typed error. A warn here
//     asserted "something is wrong" on every cold bring-up, which is a severity
//     the store is not in a position to claim.
//
// classUnknownRun is the same answer to the same question about a SHELL RUN:
// WatchBashRun for a run whose first row the sidecar has not written yet. The
// shim that announced the run re-asks on its recheck cadence until the rows
// land, so every detached shell made a WARN of every ask -- eighteen in one
// e2e test -- for a race the caller already waits out by design.
//
// It is `info` and not verbose: the record is still written at the default
// threshold, carrying `refusal_site` and `refusal_kind` like every other, so an
// operator counting refusals loses nothing. Only the severity claim changes.
//
// A class with no level would be a refusal recorded at the logger's default
// rather than at a level anybody chose, so the default is deliberately
// unreachable rather than an empty string quietly filled in.
func (c refusalClass) logLevel() string {
	switch c {
	case classUnknownAgent, classUnknownRun:
		return "info"
	case classInvalid, classStalePointer, classStorage, classNotImplemented:
		return "warn"
	default:
		panic(fmt.Sprintf("shim-store server: refusal class %d has no log level", int(c)))
	}
}

// refusal is one typed refusal: the site the server logs, the store's own name
// for the field at fault, the class that selects the wire arm, and the human
// detail. `detail` is for humans and logs and is NEVER switched on by a caller;
// `field` is machine-readable and is what a producer's own logs quote.
type refusal struct {
	site   string
	field  string
	detail string
	class  refusalClass
}

func (r *refusal) Error() string { return r.detail }

// logLevel is the level this refusal is recorded at: its class's, except for
// two sites. A refusal that can only mean one of the system's own invariants
// broke is recorded at ERROR rather than as an ordinary malformed request: a
// LOST terminal over a run the record holds as ended is one, since the sidecar
// asks GetRunSettlements before it tracks a run, so no correct producer can
// send it. A watch token from a previous life of the store is recorded at
// INFO: the store's restart ended its callers' watches, and a caller that
// re-opened on the old process just before it exited presents that token to
// the new one, a case the design expects.
func (r *refusal) logLevel() string {
	switch r.site {
	case SiteLostOverSettled:
		return "error"
	case SiteWatchTokenPreviousLife:
		return "info"
	}
	return r.class.logLevel()
}

// refuse builds a VALIDATION refusal. Every call names the field, because the
// failure arm carries it and an unnamed invalid_request tells the producer
// nothing it can act on.
func refuse(site, field, format string, args ...any) *refusal {
	return &refusal{site: site, field: field, detail: fmt.Sprintf(format, args...), class: classInvalid}
}

// refuseClass builds a refusal of a class other than validation.
func refuseClass(class refusalClass, site, field, detail string) *refusal {
	return &refusal{site: site, field: field, detail: detail, class: class}
}

// ---- base functions: one per message, its validation lives here once ----

// validateAgentID is the base validation of conversation.v1.AgentId: the
// message must be present and its opaque value non-empty. `what` names the
// field for the human detail, because a request may carry more than one.
func validateAgentID(id *conversationv1.AgentId, what string) *refusal {
	if id == nil || id.GetValue() == "" {
		return refuse(SiteAgentIDEmpty, what, "%s: an AgentId with no value is not an agent", what)
	}
	return nil
}

// validateStoreItemPointer is the base validation of a pointer: present with a
// non-empty opaque value. Whether the position it names still exists in the
// book is the storage layer's answer (SiteStalePointer), not this one.
func validateStoreItemPointer(p *storev1.StoreItemPointer, what string) *refusal {
	if p == nil || p.GetValue() == "" {
		return refuse(SitePointerEmpty, what, "%s: a StoreItemPointer with no value names no position", what)
	}
	return nil
}

// validateAgentSessionToken is the base validation of a watch token: present
// with a non-empty opaque value. Whether the token was ever minted, and
// whether it has already been consumed, is the registry's answer.
func validateAgentSessionToken(t *storev1.AgentSessionToken) *refusal {
	if t == nil || t.GetValue() == "" {
		return refuse(SiteTokenEmpty, "watch", "watch: an AgentSessionToken with no value addresses no session")
	}
	return nil
}

// validatePlane is storewrite.ValidatePlane (the one copy of the rule).
func validatePlane(p *storev1.Plane, what string) *refusal {
	return fromStorewrite(storewrite.ValidatePlane(p, what))
}

// validateCursorState is storewrite.ValidateCursorState.
func validateCursorState(c *storev1.CursorState, what string) *refusal {
	return fromStorewrite(storewrite.ValidateCursorState(c, what))
}

// validateStoreEntry is storewrite.ValidateStoreEntry.
func validateStoreEntry(e *storev1.StoreEntry, index int) *refusal {
	return fromStorewrite(storewrite.ValidateStoreEntry(e, index))
}

// validateEntryBatch is storewrite.ValidateEntryBatch.
func validateEntryBatch(b *storev1.EntryBatch, carriesShapes bool) *refusal {
	return fromStorewrite(storewrite.ValidateEntryBatch(b, carriesShapes))
}

// ---- use sites: one per request, each delegating to the child's base ----

// validateWriteBatchRequest is storewrite.ValidateWriteBatchRequest: the rules
// live in agentrepl/protohelpers/storewrite, once, so every fake store a
// producer's suite runs against validates exactly as this server does.
func validateWriteBatchRequest(req *storev1.WriteBatchRequest) *refusal {
	return fromStorewrite(storewrite.ValidateWriteBatchRequest(req))
}

// fromStorewrite is a shared validation refusal as this server's own: always
// the invalid-request class.
func fromStorewrite(r *storewrite.Refusal) *refusal {
	if r == nil {
		return nil
	}
	return &refusal{site: r.Site, field: r.Field, detail: r.Detail, class: classInvalid}
}

// validateShapeObservation is storewrite.ValidateShapeObservation.
func validateShapeObservation(sh *storev1.ShapeObservation, index int) *refusal {
	return fromStorewrite(storewrite.ValidateShapeObservation(sh, index))
}

// validateListResidueShapesRequest refuses a catalog listing whose kind filter
// is an empty string standing in for absence.
func validateListResidueShapesRequest(req *storev1.ListResidueShapesRequest) *refusal {
	if req.Kind != nil && req.GetKind() == "" {
		return refuse(SiteShapeKindFilterEmpty, "kind", "kind: present but empty; omit the field to ask for every kind")
	}
	return nil
}

func validateOpenAgentSessionRequest(req *storev1.OpenAgentSessionRequest) *refusal {
	if ref := validateAgentID(req.GetAgent(), "agent"); ref != nil {
		return ref
	}
	// THE OPENING IS OPTIONAL: unset means repaint, and tail_only carries
	// nothing to check. A known_through that is present but empty is a sentinel
	// pretending to be absence, which is the one thing it may not be.
	if through, ok := req.GetOpening().(*storev1.OpenAgentSessionRequest_KnownThrough); ok {
		return validateStoreItemPointer(through.KnownThrough, "known_through")
	}
	return nil
}

func validateReadAgentPageRequest(req *storev1.ReadAgentPageRequest) *refusal {
	if ref := validateAgentID(req.GetBook(), "book"); ref != nil {
		return ref
	}
	// THE POSITION IS REQUIRED and THE ARM IS THE POSITION: there is no
	// newest-page arm, because the newest page is OpenAgentSession's answer.
	switch position := req.GetPosition().(type) {
	case *storev1.ReadAgentPageRequest_After:
		return validateStoreItemPointer(position.After, "after")
	case *storev1.ReadAgentPageRequest_Through:
		if position.Through.GetAtMs() <= 0 {
			return refuse(SiteThroughNotPositive, "through.at_ms",
				"through.at_ms: %d names no instant — a bound on conversation places is positive", position.Through.GetAtMs())
		}
		return nil
	default:
		return refuse(SitePositionUnset, "position", "position: neither `after` nor `through` is set, and this verb has no newest-page arm")
	}
}

func validateWatchAgentSessionRequest(req *storev1.WatchAgentSessionRequest) *refusal {
	return validateAgentSessionToken(req.GetWatch())
}

// validateWatchBashRunRequest is the use site for WatchBashRun: the run's unit
// identity is the whole address, so an empty one names no run.
func validateWatchBashRunRequest(req *storev1.WatchBashRunRequest) *refusal {
	if req.GetRun() == nil || req.GetRun().GetValue() == "" {
		return refuse(SiteRunEmpty, "run", "run: an AgentActivityId with no value addresses no run")
	}
	return nil
}

// validateGetLiveWorkRequest is the use site for GetLiveWork: `session` is
// REQUIRED. The store is shared by every session on the host, and the shim
// closes every obligation its own vendor does not hold, so an unscoped answer
// would make one session's start close another session's running work.
func validateGetLiveWorkRequest(req *storev1.GetLiveWorkRequest) *refusal {
	if req.GetSession() == nil || req.GetSession().GetValue() == "" {
		return refuse(SiteSessionEmpty, "session", "session: GetLiveWork names no session, and the store never answers it unscoped")
	}
	return nil
}

// validateGetAgentByVendorTaskRequest is the use site for GetAgentByVendorTask:
// `session` is REQUIRED for the same reason GetLiveWork's is — an unscoped
// answer could name another session's agent — and the locator is what the
// lookup resolves.
func validateGetAgentByVendorTaskRequest(req *storev1.GetAgentByVendorTaskRequest) *refusal {
	if req.GetSession() == nil || req.GetSession().GetValue() == "" {
		return refuse(SiteSessionEmpty, "session", "session: GetAgentByVendorTask names no session, and the store never answers it unscoped")
	}
	if req.GetVendorTaskId() == "" {
		return refuse(SiteVendorTaskEmpty, "vendor_task_id", "vendor_task_id: the lookup names no vendor task locator")
	}
	return nil
}

// validateAwaitAgentByVendorTaskRequest is the use site for
// AwaitAgentByVendorTask: the same two fields as GetAgentByVendorTask's.
func validateAwaitAgentByVendorTaskRequest(req *storev1.AwaitAgentByVendorTaskRequest) *refusal {
	if req.GetSession() == nil || req.GetSession().GetValue() == "" {
		return refuse(SiteSessionEmpty, "session", "session: AwaitAgentByVendorTask names no session, and the store never answers it unscoped")
	}
	if req.GetVendorTaskId() == "" {
		return refuse(SiteVendorTaskEmpty, "vendor_task_id", "vendor_task_id: the wait names no vendor task locator")
	}
	return nil
}

// validateGetPeerDeliveryRequest is the use site for GetPeerDelivery: the
// delivery id, set and non-empty. Unscoped on purpose: the answer is always
// another session.
func validateGetPeerDeliveryRequest(req *storev1.GetPeerDeliveryRequest) *refusal {
	if req.GetDeliveryId().GetValue() == "" {
		return refuse(SiteDeliveryEmpty, "delivery_id", "delivery_id: the lookup names no delivery")
	}
	return nil
}

// validateGetDetachedWorkRequest is the use site for GetDetachedWork: the unit
// the work detached from, set and non-empty. Unscoped on purpose, exactly as
// GetRunSettlements is.
func validateGetDetachedWorkRequest(req *storev1.GetDetachedWorkRequest) *refusal {
	if req.GetUnit().GetValue() == "" {
		return refuse(SiteUnitEmpty, "unit", "unit: the lookup names no unit the work detached from")
	}
	return nil
}

// validateGetShellRunClaimsRequest is the use site for GetShellRunClaims: at
// least one task id, and every one non-empty. The lookup is unscoped on
// purpose (the sidecar reads every session on the host), so the ids are the
// whole request.
func validateGetShellRunClaimsRequest(req *storev1.GetShellRunClaimsRequest) *refusal {
	return validateIDList(req.GetVendorTaskIds(), SiteVendorTaskEmpty, "vendor_task_ids",
		"vendor_task_ids: the lookup names no spool's task id", "vendor_task_ids: an asked task id is empty")
}

// validateGetRunSettlementsRequest is the use site for GetRunSettlements: at
// least one run id, and every one non-empty. Unscoped on purpose, exactly as
// GetShellRunClaims is.
func validateGetRunSettlementsRequest(req *storev1.GetRunSettlementsRequest) *refusal {
	return validateIDList(req.GetRunIds(), SiteRunIDEmpty, "run_ids",
		"run_ids: the lookup names no run", "run_ids: an asked run id is empty")
}

// validateGetLiveShellRunsAnnouncedBeforeRequest is the use site for
// GetLiveShellRunsAnnouncedBefore: a positive instant. Unscoped on purpose,
// exactly as GetRunSettlements is.
func validateGetLiveShellRunsAnnouncedBeforeRequest(req *storev1.GetLiveShellRunsAnnouncedBeforeRequest) *refusal {
	if req.GetAnnouncedBeforeMs() <= 0 {
		return refuse(SiteAnnouncedBeforeInvalid, "announced_before_ms", "announced_before_ms: %d is not an instant", req.GetAnnouncedBeforeMs())
	}
	return nil
}

// validateIDList is the one shape of an unscoped id-set lookup's request: at
// least one id, and every one non-empty. An empty list is refused naming
// `field`; an empty id is refused naming `field[i]`. Both refusals carry `site`.
func validateIDList(ids []string, site, field, noneDetail, emptyDetail string) *refusal {
	if len(ids) == 0 {
		return refuse(site, field, "%s", noneDetail)
	}
	for i, id := range ids {
		if id == "" {
			return refuse(site, fmt.Sprintf("%s[%d]", field, i), "%s", emptyDetail)
		}
	}
	return nil
}

func validateGetSidecarCursorsRequest(req *storev1.GetSidecarCursorsRequest) *refusal {
	// file_id is OPTIONAL: absent asks for every cursor. Present but empty is
	// again a sentinel standing in for absence.
	if req.FileId != nil && req.GetFileId() == "" {
		return refuse(SiteFileIDEmpty, "file_id", "file_id: present but empty; omit the field to ask for every cursor")
	}
	return nil
}
