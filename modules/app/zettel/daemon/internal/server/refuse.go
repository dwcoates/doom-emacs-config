package server

import (
	"context"
	"errors"
	"fmt"
	"sync"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"

	"zettel/logging/logsite"
	conversationv1 "zettel/proto/conversation/v1"
	workspacev1 "zettel/proto/workspace/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/chat"
	"zettel/daemon/internal/classifierupdate"
	"zettel/daemon/internal/ctxend"
	"zettel/daemon/internal/daemonaddr"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/drain"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/merge"
	"zettel/daemon/internal/prompthandler"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/refusalarm"
	"zettel/daemon/internal/resolve/feed"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/workspace"
	"zettel/daemon/internal/wsm"
)

// THE ONE REFUSAL PATH. Every component states its refusal as an ARM NAME —
// workspace.Refusal.Arm, merge.RefusalError.Arm, or a documented sentinel — and
// the contract spells the same condition with the same arm name under every rpc
// that can raise it. So the mapping from a component's refusal onto an rpc's
// `<Rpc>Error` arm is ONE function driven by that name, rather than forty
// hand-written switches that would drift from the protos.
//
// An arm the rpc's error message does not carry is not a bug in the mapping: it
// is a refusal the CONTRACT has no arm for yet, and it answers through
// UnlandedArm with a row in daemon/ERROR-ARMS.md.

// refusal is one component refusal, normalized: which arm the contract owes it,
// why, whether it is an unknown-id refusal, and the values the arm's own fields
// take.
type refusal struct {
	// Arm is the intended `<Rpc>Error` arm name.
	Arm string
	// Reason is the sentence the refusal carries as evidence.
	Reason string
	// NotFound marks an unknown-id refusal, which answers CodeNotFound rather
	// than CodeFailedPrecondition when no arm exists.
	NotFound bool
	// Fields are the arm message's own field values, keyed by proto field name.
	Fields map[string]any
	// Info marks a refusal that is an ORDINARY answer rather than a warning —
	// AdoptWebWorkspace's no_transfer_announced on every non-handover page
	// boot. It is logged at INFO and never as a fault.
	Info bool
	// Op is the operation the record is filed under, empty to file it under
	// the rpc's own name (which is what every refusal did before SubmitPrompt
	// needed its refusals findable beside the prompt handler's own records).
	Op string
}

// asRefusal normalizes a component error into a refusal, reporting false for an
// ordinary failure that must surface as an error rather than an answer.
func (s *server) asRefusal(err error) (refusal, bool) {
	// A FAILED ADOPTION ATTEMPT IS not_yet_adopted WHATEVER IT FAILED OF, so it
	// is read before any arm its cause could spell: the daemon retries it.
	var attempt *rollout.AttemptFailedError
	if errors.As(err, &attempt) {
		return s.fill(refusal{Arm: workspace.ArmNotYetAdopted, Reason: err.Error()}), true
	}
	// A FAMILY RULE REFUSING (wsm/family.go) is spelled with the same arm
	// under every rpc that can raise it, so it is mapped here once, whichever
	// verb carried it up.
	if family, ok := familyRefusal(err); ok {
		return s.fill(family), true
	}
	if wsRefusal, ok := workspace.AsRefusal(err); ok {
		return s.fill(refusal{
			Arm:      wsRefusal.Arm,
			Reason:   wsRefusal.Reason,
			NotFound: wsRefusal.NotFound,
			// The verb's own arm-field values travel with the refusal: an arm
			// that carries evidence (base_ref_unresolved's `ref`) is set from
			// what the verb stated, never left empty beside a prose sentence.
			Fields: wsRefusal.Fields,
		}), true
	}
	if mergeRefusal, ok := merge.Refused(err); ok {
		return s.fill(refusal{Arm: mergeRefusal.Arm, Reason: mergeRefusal.Reason, Fields: mergeRefusal.Fields}), true
	}
	var confirm *workspace.ConfirmRequired
	if errors.As(err, &confirm) {
		return s.fill(refusal{
			Arm:    "confirm_required",
			Reason: fmt.Sprintf("%d detached agents are live", confirm.LiveAgentCount),
			Fields: map[string]any{"live_agent_count": int64(confirm.LiveAgentCount)},
		}), true
	}
	if updateRefusal, ok := classifierupdate.AsRefusal(err); ok {
		return s.fill(refusal{Arm: updateRefusal.Arm, Reason: updateRefusal.Reason, Fields: updateRefusal.Fields}), true
	}
	var shimRefusal *workspace.ShimRefusal
	if errors.As(err, &shimRefusal) {
		return s.fill(refusal{Arm: shimRefusal.Arm, Reason: shimRefusal.Detail}), true
	}
	// THE STANDING EDIT'S OWN TURN rides the being_edited arm, so the refusal
	// names the prompt that is being edited rather than only saying one is.
	var beingEdited *promptqueue.BeingEditedError
	if errors.As(err, &beingEdited) {
		return s.fill(refusal{
			Arm:    "being_edited",
			Reason: err.Error(),
			Fields: map[string]any{"editing_turn": &conversationv1.TurnId{Value: string(beingEdited.Turn)}},
		}), true
	}
	// A REFUSED RELEASE RIDES ITS CAUSE, the nested arm of release_refused,
	// so the card says why rather than one sentence for every cause.
	var releaseRefused *promptqueue.ReleaseRefusedError
	if errors.As(err, &releaseRefused) {
		return s.fill(refusal{
			Arm:    "release_refused",
			Reason: err.Error(),
			Fields: map[string]any{"cause": refusalarm.Nested(releaseRefused.Cause)},
		}), true
	}
	// THE ENTRY THAT IS AHEAD NOW rides the above_moved arm, so the refusal
	// names it; nothing ahead leaves the optional field unset.
	var aboveMoved *promptqueue.AboveMovedError
	if errors.As(err, &aboveMoved) {
		fields := map[string]any{}
		if aboveMoved.Current != "" {
			fields["current_above"] = &conversationv1.TurnId{Value: string(aboveMoved.Current)}
		}
		return s.fill(refusal{Arm: "above_moved", Reason: err.Error(), Fields: fields}), true
	}
	// THE COLD GATE'S OWN SENTENCE, not this package's error string: the arm's
	// `detail` is what a client shows the user, and it must read the way the
	// gate card and the footer's cold-gate line read.
	var coldGate *promptqueue.ColdGateRefusal
	if errors.As(err, &coldGate) {
		return s.fill(refusal{Arm: "cold_gate", Reason: coldGate.Detail}), true
	}

	switch {
	// The prompt handler's own refusals.
	case errors.Is(err, prompthandler.ErrFeedNotInWorkspace):
		return s.fill(refusal{Arm: "feed_not_in_workspace", Reason: err.Error()}), true
	case errors.Is(err, prompthandler.ErrDuplicateSubmission):
		return s.fill(refusal{Arm: "duplicate_submission", Reason: err.Error()}), true

	// The prompt queue's refusals, as promptqueue/api.go maps them.
	case errors.Is(err, promptqueue.ErrMerging):
		return s.fill(refusal{Arm: "merging", Reason: err.Error()}), true
	case errors.Is(err, promptqueue.ErrNoSession):
		// THE DAEMON'S ACCOUNT RIDES THE ARM'S detail, so the composer says
		// why nothing was sent. Every queue refusal is a *NoSessionError
		// (promptqueue TestEveryNoSessionRefusalStatesItsCause).
		var cause *promptqueue.NoSessionError
		if !errors.As(err, &cause) {
			panic(fmt.Sprintf("server: a no_session refusal carries no account (%v)", err))
		}
		return s.fill(refusal{Arm: "no_session", Reason: err.Error(), Fields: map[string]any{"detail": cause.Cause}}), true
	case errors.Is(err, promptqueue.ErrNoSuchHold):
		return s.fill(refusal{Arm: "no_such_hold", Reason: err.Error(), NotFound: true}), true
	case errors.Is(err, promptqueue.ErrBeingDelivered):
		return s.fill(refusal{Arm: "being_delivered", Reason: err.Error()}), true
	case errors.Is(err, promptqueue.ErrAlreadyDelivered):
		return s.fill(refusal{Arm: "already_delivered", Reason: err.Error()}), true
	case errors.Is(err, promptqueue.ErrNotHeld):
		return s.fill(refusal{Arm: "not_held", Reason: err.Error()}), true
	case errors.Is(err, promptqueue.ErrNotEditing):
		return s.fill(refusal{Arm: "not_editing", Reason: err.Error()}), true
	case errors.Is(err, promptqueue.ErrNoEditor):
		return s.fill(refusal{Arm: "no_editor", Reason: err.Error()}), true
	case errors.Is(err, promptqueue.ErrNotAPrompt):
		return s.fill(refusal{Arm: "not_a_prompt", Reason: err.Error()}), true
	case errors.Is(err, promptqueue.ErrAboveNotAPrompt):
		return s.fill(refusal{Arm: "above_not_a_prompt", Reason: err.Error()}), true
	case errors.Is(err, promptqueue.ErrAboveOtherAuthor):
		return s.fill(refusal{Arm: "above_other_author", Reason: err.Error()}), true
	case errors.Is(err, promptqueue.ErrThreadQuestion):
		return s.fill(refusal{Arm: "thread_question", Reason: err.Error()}), true

	// The chat service's refusals.
	case errors.Is(err, chat.ErrUnknownNode):
		return s.fill(refusal{Arm: "unknown_node", Reason: err.Error(), NotFound: true}), true
	case errors.Is(err, chat.ErrAwaitingFirstAnswer):
		return s.fill(refusal{Arm: "thread_awaiting_first_answer", Reason: err.Error()}), true

	// The feed resolver's page-walk refusals.
	case errors.Is(err, feed.ErrUnknownFeed):
		return s.fill(refusal{Arm: "feed_not_in_workspace", Reason: err.Error()}), true

	// The drain controller's one refusal.
	case errors.Is(err, drain.ErrNothingScheduled):
		return s.fill(refusal{Arm: "nothing_scheduled", Reason: err.Error()}), true

	// The rollout controller's three, per ERROR-ARMS "Drain and rollout
	// refusal arms".
	case errors.Is(err, rollout.ErrNoTransferAnnounced):
		return s.fill(refusal{Arm: "no_transfer_announced", Reason: err.Error()}), true
	case errors.Is(err, rollout.ErrNotNewest):
		return s.fill(refusal{Arm: "not_newest", Reason: err.Error()}), true
	// BEFORE not_yet_adopted, which it wraps: a refused mid-work adoption is
	// not a rendezvous still under way, and a caller that retries it as one
	// only flips its webview between the two daemons until the incumbent's
	// next transfer. A workspace the incumbent took back is the same answer: the
	// incumbent serves it, and its next transfer says when to adopt.
	case errors.Is(err, rollout.ErrMidWorkRefused), errors.Is(err, rollout.ErrReclaimed):
		return s.fill(refusal{Arm: "transfer_deferred", Reason: err.Error()}), true
	case errors.Is(err, rollout.ErrNotYetAdopted):
		return s.fill(refusal{Arm: "not_yet_adopted", Reason: err.Error()}), true
	case errors.Is(err, rollout.ErrJoining):
		return s.fill(refusal{Arm: "joining", Reason: err.Error()}), true
	case errors.Is(err, rollout.ErrTransferredAway):
		return s.fill(refusal{Arm: workspace.ArmTransferringAway, Reason: err.Error()}), true
	case errors.Is(err, rollout.ErrParticipantNotExpected):
		return s.fill(refusal{Arm: "participant_not_expected", Reason: err.Error()}), true

	// A HANDOVER'S MOVE HAS SEALED what it carries to the successor: the
	// request is the successor's to take, and the arm names its address.
	case errors.Is(err, bounce.ErrMovedAway):
		return s.fill(refusal{Arm: workspace.ArmTransferringAway, Reason: err.Error()}), true
	}
	return refusal{}, false
}

// fill supplies the arm-field values every refusal shares: the successor
// address a transferring_away arm carries, and the sentence the text- or
// detail-bearing arms carry.
func (s *server) fill(r refusal) refusal {
	// The map is COPIED rather than filled in place: it may be the component's
	// own, and the shared text/detail values below are the transport's
	// business, not the verb's.
	fields := make(map[string]any, len(r.Fields)+3)
	for name, value := range r.Fields {
		fields[name] = value
	}
	r.Fields = fields
	if _, ok := r.Fields["address"]; !ok && r.Arm == workspace.ArmTransferringAway {
		r.Fields["address"] = daemonaddr.ClientAddress(s.deps.SharedAddress(), s.deps.SuccessorAddress())
	}
	// THE DAEMON THAT SERVES THE WORKSPACE MEANWHILE rides not_yet_adopted, so
	// a client views and acts on it there rather than waiting out the
	// handover. The field is optional: with no live incumbent it stays unset,
	// and the client waits for the adoption.
	if _, ok := r.Fields["address"]; !ok && r.Arm == workspace.ArmNotYetAdopted {
		if incumbent := s.deps.IncumbentAddress(); incumbent != "" {
			r.Fields["address"] = daemonaddr.ClientAddress(s.deps.SharedAddress(), incumbent)
		}
	}
	if _, ok := r.Fields["text"]; !ok {
		r.Fields["text"] = r.Reason
	}
	if _, ok := r.Fields["detail"]; !ok {
		r.Fields["detail"] = r.Reason
	}
	return r
}

// refuse answers one refusal on resp, or hands back the Connect error for an
// arm the contract does not carry yet. resp is mutated in place; a nil return
// means the refusal is now the response's `error` arm.
func (s *server) refuse(log dlog.Logger, rpc string, resp proto.Message, r refusal) *connect.Error {
	if setResponseError(resp, r.Arm, r.Fields) {
		op := rpc
		if r.Op != "" {
			op = r.Op
		}
		level := dlog.LevelDebug
		if r.Info {
			level = dlog.LevelInfo
		}
		log.Log(level, op, logsite.Msg("answered a typed refusal"), dlog.Context{"arm": r.Arm, "reason": r.Reason})
		return nil
	}
	err := UnlandedArm(log, rpc, r.Arm, r.Reason, r.NotFound)
	// A HANDOVER REFUSAL NAMES ITS SUCCESSOR WHATEVER ITS SHAPE: a verb whose
	// contract carries no typed transferring_away arm answers it as an error,
	// and the error's metadata carries the address its arm would have, so a
	// client follows the handover the same way for every verb.
	if address, ok := r.Fields["address"].(string); ok && address != "" && r.Arm == workspace.ArmTransferringAway {
		err.Meta().Set(SuccessorHeader, address)
	}
	return err
}

// SuccessorHeader is the error metadata a transferring_away refusal answered
// as an error names its successor's address under.
const SuccessorHeader = "Zettel-Successor"

// WithheldHeader is the error metadata a stream's not_visible refusal carries
// (any value; presence is the fact): the daemon serves no page of a workspace
// that is not visible, which the editor is releasing, so a page reads it as
// planned rather than as an outage (zettel.v1.PageSubscriptionWithheld).
const WithheldHeader = "Zettel-Withheld"

// armNotVisible is the refusal arm of a page stream opened for a workspace
// that is not visible (watchWebWorkspace).
const armNotVisible = "not_visible"

// setResponseError populates resp's `result.error` arm with the named
// `<Rpc>Error` arm, reporting false when this rpc's error message carries no
// such arm.
func setResponseError(resp proto.Message, arm string, fields map[string]any) bool {
	if resp == nil || arm == "" {
		return false
	}
	message := resp.ProtoReflect()
	errField := message.Descriptor().Fields().ByName("error")
	if errField == nil || errField.Kind() != protoreflect.MessageKind {
		return false
	}
	errMessage := message.NewField(errField).Message()
	if !setArm(errMessage, arm, fields) {
		return false
	}
	message.Set(errField, protoreflect.ValueOfMessage(errMessage))
	return true
}

// setArm populates one `<Rpc>Error` arm by name, filling whichever of the arm
// message's own fields the refusal supplied.
func setArm(errMessage protoreflect.Message, arm string, fields map[string]any) bool {
	armField := errMessage.Descriptor().Fields().ByName(protoreflect.Name(arm))
	if armField == nil || armField.Kind() != protoreflect.MessageKind || armField.ContainingOneof() == nil {
		return false
	}
	armMessage := errMessage.NewField(armField).Message()
	if !setNestedArms(armMessage, fields) {
		return false
	}
	setArmFields(armMessage, fields)
	errMessage.Set(armField, protoreflect.ValueOfMessage(armMessage))
	return true
}

// setArmFields fills whichever of ARMMESSAGE's own fields the refusal
// supplied, keyed by their proto names: the one filler a
// refusal's arm and the nested arm its cause selects (setNestedArms) share.
func setArmFields(armMessage protoreflect.Message, fields map[string]any) {
	for i := 0; i < armMessage.Descriptor().Fields().Len(); i++ {
		field := armMessage.Descriptor().Fields().Get(i)
		value, ok := fields[string(field.Name())]
		if !ok {
			continue
		}
		// A REPEATED FIELD IS SET BEFORE THE SCALAR SWITCH, because a repeated
		// string's Kind() is StringKind too: falling through would try a
		// `value.(string)` on a slice, fail it, and leave the arm's evidence
		// EMPTY beside a prose sentence that says it has some.
		// ForgetWorkspaceHasChildren.children is the first such arm.
		if field.IsList() {
			setListField(armMessage, field, value)
			continue
		}
		// A MESSAGE-KIND FIELD IS SET BEFORE THE SCALAR SWITCH TOO, for the
		// same reason a repeated one is: an arm whose evidence is itself a
		// message — BindWorkspaceSessionTranscriptHeld's `workspace` — would
		// otherwise fall through every scalar case and leave the arm naming
		// nothing beside a sentence that names a workspace.
		if field.Kind() == protoreflect.MessageKind {
			if message, ok := value.(proto.Message); ok && message != nil {
				armMessage.Set(field, protoreflect.ValueOfMessage(message.ProtoReflect()))
			}
			continue
		}
		switch field.Kind() {
		case protoreflect.StringKind:
			if text, ok := value.(string); ok {
				armMessage.Set(field, protoreflect.ValueOfString(text))
			}
		case protoreflect.Int64Kind:
			if number, ok := value.(int64); ok {
				armMessage.Set(field, protoreflect.ValueOfInt64(number))
			}
		case protoreflect.Int32Kind:
			if number, ok := value.(int32); ok {
				armMessage.Set(field, protoreflect.ValueOfInt32(number))
			}
		case protoreflect.Uint32Kind:
			if number, ok := value.(uint32); ok {
				armMessage.Set(field, protoreflect.ValueOfUint32(number))
			}
		case protoreflect.BoolKind:
			if flag, ok := value.(bool); ok {
				armMessage.Set(field, protoreflect.ValueOfBool(flag))
			}
		}
	}
}

// setListField fills one REPEATED arm field from the refusal's value. Only the
// string element kind is supported, which is every repeated arm field the
// contract spells today; an element kind or value type it cannot convert
// leaves the field unset rather than writing a wrong value, and the refusal's
// prose still states the evidence.
func setListField(armMessage protoreflect.Message, field protoreflect.FieldDescriptor, value any) {
	// A REPEATED MESSAGE (WorkspaceHasOpenChildren.children) arrives as the
	// messages themselves.
	if field.Kind() == protoreflect.MessageKind {
		messages, ok := value.([]proto.Message)
		if !ok {
			return
		}
		list := armMessage.NewField(field).List()
		for _, message := range messages {
			list.Append(protoreflect.ValueOfMessage(message.ProtoReflect()))
		}
		armMessage.Set(field, protoreflect.ValueOfList(list))
		return
	}
	if field.Kind() != protoreflect.StringKind {
		return
	}
	items, ok := value.([]string)
	if !ok {
		return
	}
	list := armMessage.NewField(field).List()
	for _, item := range items {
		list.Append(protoreflect.ValueOfString(item))
	}
	armMessage.Set(field, protoreflect.ValueOfList(list))
}

// familyRefusal maps a family rule's refusal (wsm.HasOpenChildrenError,
// wsm.ParentNotOpenError, wsm.ErrRepositoryLeadStaysOpen) onto its shared arm (zettel.v1 family.proto),
// reporting false for any other error.
func familyRefusal(err error) (refusal, bool) {
	var children *wsm.HasOpenChildrenError
	if errors.As(err, &children) {
		return refusal{Arm: "has_open_children", Reason: err.Error(), Fields: map[string]any{
			"parent": children.Parent.Ref(), "children": familyRefs(children.Children), "landing_into": familyRefs(children.LandingInto),
		}}, true
	}
	var parent *wsm.ParentNotOpenError
	if errors.As(err, &parent) {
		return refusal{Arm: "parent_not_open", Reason: err.Error(), Fields: map[string]any{
			"parent": parent.Parent.Ref(), "state": refusalarm.Nested(parent.State.String()),
		}}, true
	}
	if errors.Is(err, wsm.ErrRepositoryLeadStaysOpen) {
		return refusal{Arm: "repository_lead", Reason: err.Error()}, true
	}
	return refusal{}, false
}

// familyRefs is a family refusal's members as the repeated arm field carries
// them (setListField).
func familyRefs(members []wsm.FamilyRef) []proto.Message {
	refs := make([]proto.Message, len(members))
	for i, member := range members {
		refs[i] = member.Ref()
	}
	return refs
}

// setNestedArms selects the arm of every NESTED oneof the refusal named,
// reporting false when it named one this message does not carry — an arm the
// contract does not spell is answered as an unlanded arm, never silently
// dropped beside a bare sentence.
func setNestedArms(armMessage protoreflect.Message, fields map[string]any) bool {
	oneofs := armMessage.Descriptor().Oneofs()
	for i := 0; i < oneofs.Len(); i++ {
		oneof := oneofs.Get(i)
		value, ok := fields[string(oneof.Name())]
		if !ok {
			continue
		}
		name, ok := value.(refusalarm.Nested)
		if !ok {
			return false
		}
		nested := oneof.Fields().ByName(protoreflect.Name(name))
		if nested == nil || nested.Kind() != protoreflect.MessageKind {
			return false
		}
		// THE NESTED ARM CARRIES ITS OWN EVIDENCE from the same fields, so a
		// cause such as UpdateMergeQueueMoveBlockedByAdmitted names the entry
		// it is about rather than standing empty beside a sentence that does.
		nestedMessage := armMessage.NewField(nested).Message()
		setArmFields(nestedMessage, fields)
		armMessage.Set(nested, protoreflect.ValueOfMessage(nestedMessage))
	}
	return true
}

// resolved is a per-workspace rpc's resolved subject: the workspace's head as
// the registry holds it (wsm.WorkspaceHead; a handler that needs a fact the
// full row derives reads the row itself) and the workspace's own log sink.
type resolved struct {
	Record wsm.WorkspaceHead
	Log    dlog.Logger
}

// resolveRef keys a client's echoed WorkspaceRef on `id`, REFUSES a ref whose
// `dir` disagrees with the registry, and then refuses a workspace this daemon
// does not serve. Every per-workspace rpc goes through here BEFORE it
// delegates: the verbs repeat the check for their own callers, but the rpcs
// that do not route through the verbs would otherwise have none.
//
// A STANDING REFUSAL IS RECORDED BY WHOEVER ANSWERS IT, NOT HERE. It is the
// ordinary answer to a client that reached the wrong side of a handover, so
// it is marked Info: a unary's refuse records it at INFO when the rpc's error
// carries the arm and WARNs it as unlanded only when it does not, and a
// stream's TransportClosed records it at INFO. Warning it here as well called
// every typed transferring_away an unlanded arm (OpenFeed, 2026-11-14).
func (s *server) resolveRef(ctx context.Context, rpc string, ref *workspacev1.WorkspaceRef) (resolved, *refusal, error) {
	id := ids.WorkspaceID(ref.GetId())

	// THE SERVING STANDING IS DECIDED FIRST, BEFORE ANY STATE IS TOUCHED. A
	// workspace this daemon transferred away is answered `transferring_away`
	// no matter what shape the outgoing daemon's shared state is in: the
	// handover's exit closes the state client while requests for the
	// transferred workspace are still arriving, and reading the registry
	// first turned the standing answer the contract owes into
	// "sql: database is closed". The standing is held in memory by the
	// rollout controller, so it costs no read.
	standing, err := s.deps.Ownership.Standing(ctx, id)
	if err != nil {
		if ctxend.Is(err) {
			s.log.Info(rpc, "the serving standing was not determined; the request's context was cancelled",
				dlog.Context{"stream": rpc, "workspace": string(id), "cause": err.Error()})
		} else {
			s.log.Error(rpc, "could not determine the serving standing",
				dlog.Context{"workspace": string(id), "cause": err.Error()})
		}
		return resolved{}, nil, fmt.Errorf("%s: serving standing %q: %w", rpc, id, err)
	}
	switch standing {
	case workspace.StandingOwned:
	case workspace.StandingTransferringAway:
		r := s.fill(refusal{
			Arm:    workspace.ArmTransferringAway,
			Reason: fmt.Sprintf("workspace %q has been handed to a successor daemon", id),
			Info:   true,
		})
		return resolved{}, &r, nil
	case workspace.StandingNotYetAdopted:
		r := s.fill(refusal{
			Arm:    workspace.ArmNotYetAdopted,
			Reason: fmt.Sprintf("workspace %q has not been adopted by this daemon yet", id),
			Info:   true,
		})
		return resolved{}, &r, nil
	default:
		return resolved{}, nil, fmt.Errorf("%s: workspace %q: unknown serving standing %d", rpc, id, standing)
	}
	return s.resolveRegistered(ctx, rpc, ref)
}

// resolveRegistered resolves a workspace ref against the registry ALONE,
// without the serving-standing gate resolveRef puts in front of it.
//
// It exists for the refs whose answer must not depend on which daemon serves
// the workspace: ClientLog's subject (see subjectForClientLog), and
// SetWorkspaceParent's new PARENT, which is named as a merge target rather
// than acted on. Every rpc's subject is INTAKE and goes through the standing
// gate first.
func (s *server) resolveRegistered(ctx context.Context, rpc string, ref *workspacev1.WorkspaceRef) (resolved, *refusal, error) {
	id := ids.WorkspaceID(ref.GetId())

	// THE SHARED STATE IS NOT READ ONCE IT IS BEING TORN DOWN. Close() ends
	// the server's lifetime BEFORE the state client is closed underneath it,
	// and an h2c connection the client already holds can still carry a new
	// rpc through the shutdown grace. Such a request is the daemon going
	// away, and it says so as UNAVAILABLE rather than surfacing whatever the
	// half-closed state client happens to return.
	//
	// ORDERED, NOT CHECKED. A lifetime check followed by the read left a
	// window in which Close and the state client's close both ran between the
	// two, and the read met "sql: database is closed" at ERROR — the webapp
	// layer's roster area lost a run to a ClientLog landing in it during the
	// drain's exit. readRegistry holds Close off for the read's duration.
	record, ended, err := s.resolutionHead(ctx, id)
	if ended {
		s.log.Info(rpc, "refused a request that arrived while the daemon was shutting down",
			dlog.Context{"workspace": string(id)})
		return resolved{}, nil, connect.NewError(connect.CodeUnavailable,
			fmt.Errorf("%s: workspace %q: %w", rpc, id, errServingEnded))
	}
	if err != nil {
		if errors.Is(err, wsm.ErrNotFound) {
			r := s.fill(refusal{
				Arm:      workspace.ArmUnknownWorkspace,
				Reason:   fmt.Sprintf("no workspace %q is registered", id),
				NotFound: true,
			})
			return resolved{}, &r, nil
		}
		if ctxend.Is(err) {
			s.log.Info(rpc, "the workspace record was not read; the request's context was cancelled",
				dlog.Context{"stream": rpc, "workspace": string(id), "cause": err.Error()})
		} else {
			s.log.Error(rpc, "could not read the workspace record",
				dlog.Context{"workspace": string(id), "cause": err.Error()})
		}
		return resolved{}, nil, fmt.Errorf("%s: workspace %q: %w", rpc, id, err)
	}
	if dir := ref.GetDir(); dir != "" && dir != record.Dir {
		r := s.fill(refusal{
			Arm: workspace.ArmWorkspaceRefMismatch,
			Reason: fmt.Sprintf("the echoed ref names dir %q; the registry holds %q",
				dir, record.Dir),
			Fields: map[string]any{"registry_dir": record.Dir},
		})
		return resolved{}, &r, nil
	}
	// A REGISTERED WORKSPACE ALWAYS RESOLVES TO A SINK. When its directory
	// cannot host one — a scratch path, a worktree that has been deleted — the
	// records go centrally with the workspace named on them, and the rpc still
	// reaches its handler: refusing here turned every per-workspace verb on
	// such a workspace into an internal error raised by logging, in place of
	// the handler's own typed answer.
	log := s.deps.Log.WorkspaceOrCentral(record.Dir).With(dlog.Context{"workspace": string(id)})
	return resolved{Record: record, Log: log}, nil, nil
}

// errServingEnded is the shutdown refusal a resolution answers once the
// surface's lifetime has ended. It is recorded at INFO where it is decided,
// and failResolution recognises it so it is not restated as a failure.
var errServingEnded = errors.New("the daemon is shutting down")

// readRegistry runs one registry read of a request's resolution, unless the
// surface has closed. `ended` reports that Close has begun, in which case the
// read was never made: the state client may already be closed beneath it.
//
// The read holds the registry gate shared, so Close -- which takes it
// exclusively -- cannot complete while a read is in flight, and the daemon
// closes the state client only after Close has returned.
func (s *server) readRegistry(read func() error) (ended bool, err error) {
	s.registry.RLock()
	defer s.registry.RUnlock()
	if s.registryClosed {
		return true, nil
	}
	return false, read()
}

// registryWorkspace is the ONE registry read a request's resolution makes --
// the boundary's and resolveRegistered's alike -- run under readRegistry, so
// neither can read a state client the exit has closed.
func (s *server) registryWorkspace(ctx context.Context, id ids.WorkspaceID) (wsm.Workspace, bool, error) {
	return readRegistryValue(s, func() (wsm.Workspace, error) { return s.deps.DB.Workspace(ctx, id) })
}

// registryHead is registryWorkspace for the workspace's head alone
// (wsm.WorkspaceHead): the read a request's resolution makes.
func (s *server) registryHead(ctx context.Context, id ids.WorkspaceID) (wsm.WorkspaceHead, bool, error) {
	return readRegistryValue(s, func() (wsm.WorkspaceHead, error) { return s.deps.DB.WorkspaceHead(ctx, id) })
}

// readRegistryValue runs READ under readRegistry and answers its value: the
// one shape every registry read of a request takes.
func readRegistryValue[T any](s *server, read func() (T, error)) (T, bool, error) {
	var out T
	ended, err := s.readRegistry(func() error {
		var readErr error
		out, readErr = read()
		return readErr
	})
	return out, ended, err
}

// wholeRow reads SUBJECT's whole row (wsm.Workspace), for a handler that
// needs a fact the head does not carry: one the row derives from other tables,
// or a column only that handler reads. A read the daemon's shutdown ended is
// errServingEnded.
func (s *server) wholeRow(ctx context.Context, subject resolved) (wsm.Workspace, error) {
	record, ended, err := s.registryWorkspace(ctx, subject.Record.ID)
	if ended {
		return wsm.Workspace{}, connect.NewError(connect.CodeUnavailable, fmt.Errorf("workspace %q: %w", subject.Record.ID, errServingEnded))
	}
	if err != nil {
		return wsm.Workspace{}, fmt.Errorf("read workspace %q: %w", subject.Record.ID, err)
	}
	return record, nil
}

// resolutionHead is the head a request's resolution resolves ID by: the one
// its boundary read and handed over (handedHead), else a fresh read.
func (s *server) resolutionHead(ctx context.Context, id ids.WorkspaceID) (wsm.WorkspaceHead, bool, error) {
	if head, ok := takeHandedHead(ctx, id); ok {
		return head, false, nil
	}
	return s.registryHead(ctx, id)
}

// handedHead is the workspace head a request's boundary read, handed to the
// request's resolution through its context so the request reads it ONCE.
//
// IT IS TAKEN ONCE. The boundary's read is the request's: the resolution
// that follows it at once takes it, and any later resolution in the same
// request (a stream re-resolving its workspace long after it opened) reads
// the registry afresh, so no resolution acts on a head older than its own
// request's start.
type handedHead struct {
	mu    sync.Mutex
	head  wsm.WorkspaceHead
	taken bool
}

// handedHeadKey carries a request's handedHead.
type handedHeadKey struct{}

// handOver puts the head the boundary read on CTX for the request's
// resolution; with none read, CTX is returned as it is.
func (b requestBoundary) handOver(ctx context.Context) context.Context {
	if b.head == nil {
		return ctx
	}
	return context.WithValue(ctx, handedHeadKey{}, b.head)
}

// takeHandedHead answers the head CTX's boundary handed over for workspace
// ID, once; false when none was handed, it names another workspace, or it was
// taken already.
func takeHandedHead(ctx context.Context, id ids.WorkspaceID) (wsm.WorkspaceHead, bool) {
	handed, ok := ctx.Value(handedHeadKey{}).(*handedHead)
	if !ok {
		return wsm.WorkspaceHead{}, false
	}
	handed.mu.Lock()
	defer handed.mu.Unlock()
	if handed.taken || handed.head.ID != id {
		return wsm.WorkspaceHead{}, false
	}
	handed.taken = true
	return handed.head, true
}

// failResolution renders a failed workspace RESOLUTION, or a health report the
// caller withdrew. The two endings that are not failures -- the daemon
// shutting down under the request, and the request's own context ending --
// were already recorded where they were decided, so they keep their Connect
// code and add no ERROR. Everything else is a failure and goes through fail.
func failResolution(log dlog.Logger, rpc string, err error) *connect.Error {
	if errors.Is(err, errServingEnded) || ctxend.Is(err) {
		var coded *connect.Error
		if errors.As(err, &coded) {
			return coded
		}
		return connect.NewError(connect.CodeCanceled, err)
	}
	return fail(log, rpc, err)
}

// fail renders an ordinary (non-refusal) failure as a Connect internal error,
// logged at ERROR so nothing is swallowed. A failure that is the request's own
// context ending is the caller leaving, never the daemon failing: it is
// recorded once at INFO and answered canceled (ReportLatencies cancelled at
// the 2026-11-18 handover).
func fail(log dlog.Logger, rpc string, err error) *connect.Error {
	if ctxend.Is(err) {
		log.Info(rpc, "the caller ended the request before it was answered", dlog.Context{"cause": err.Error()})
		return connect.NewError(connect.CodeCanceled, err)
	}
	// A failure that already NAMED its Connect code keeps it: the shutdown
	// refusal is UNAVAILABLE, and restamping it internal would tell the client
	// the daemon broke rather than that it went away.
	var coded *connect.Error
	isCoded := errors.As(err, &coded)
	fields := dlog.Context{"cause": err.Error()}
	if isCoded {
		fields["code"] = coded.Code().String()
	}
	log.Error(rpc, "the rpc failed", fields)
	if isCoded {
		return coded
	}
	return connect.NewError(connect.CodeInternal, err)
}

// endStream renders a STANDING STREAM's failure. A cancelled request context is
// the client leaving: the stream ends quietly, recorded once at INFO naming the
// stream, and the handler returns no error. Every other failure keeps fail's
// ERROR record and its internal Connect error.
//
// It returns `error` rather than *connect.Error precisely so a quiet ending is
// an untyped nil, never the typed-nil trap a *connect.Error return would carry.
func endStream(log dlog.Logger, rpc string, err error) error {
	if ctxend.Is(err) {
		log.Info(rpc, "the standing stream ended when its client's context was cancelled",
			dlog.Context{"stream": rpc, "cause": err.Error()})
		return nil
	}
	return fail(log, rpc, err)
}

// answer renders a handler's finished response. A refusal is already ENCODED
// into resp, so a nil Connect error means the response — refusal or success —
// is what the caller gets; a non-nil one is the unlanded-arm error, which
// travels as a Connect error instead. It exists so no handler writes the
// typed-nil trap of returning a nil *connect.Error as a non-nil error.
func answer[R any](resp *R, cerr *connect.Error) (*connect.Response[R], error) {
	if cerr != nil {
		return nil, cerr
	}
	return connect.NewResponse(resp), nil
}

// workspaceLog answers a workspace's own log sink.
//
// RESOLVING A NAMED WORKSPACE'S SINK IS A TOTAL FUNCTION. Only the WORKSPACE
// READ can fail here: a workspace the state store will not name has no records
// to attribute. Once it is named, a directory that cannot host a durable sink
// -- a scratch path, a deleted worktree, a directory that does not exist yet --
// is an ORDINARY outcome, and the records go to the central sink carrying
// `unroutable_workspace' so the line still says which workspace it is about.
// Serving a workspace must never fail, or withhold what it was going to
// publish, over WHERE its narration is written.
func (s *server) workspaceLog(ctx context.Context, rpc string, ws ids.WorkspaceID) (dlog.Logger, error) {
	record, err := s.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return nil, fmt.Errorf("%s: workspace %q: %w", rpc, ws, err)
	}
	return s.deps.Log.WorkspaceOrCentral(record.Dir).With(dlog.Context{"workspace": string(ws)}), nil
}

// answerRefusal renders a verb's error onto resp, RENAMING the arm where one
// rpc spells a shared condition differently from the verb that raised it. The
// rename table is per-rpc and explicit, so no arm is silently reinterpreted.
func (s *server) answerRefusal(
	log dlog.Logger,
	rpc string,
	resp proto.Message,
	err error,
	rename map[string]string,
) *connect.Error {
	refused, ok := s.asRefusal(err)
	if !ok {
		return fail(log, rpc, err)
	}
	if to, renamed := rename[refused.Arm]; renamed {
		refused.Arm = to
	}
	return s.refuse(log, rpc, resp, refused)
}

// refuseOnto sets ERR on RESP's error arm exactly as the synchronous rpc would
// answer it, and reports whether it did: false for an error that is not a
// typed refusal, or whose arm RESP does not declare. It is how a detached
// mutation's terminal failure carries the same typed refusal the rpc's own
// `error` would have.
func (s *server) refuseOnto(log dlog.Logger, rpc string, resp proto.Message, err error) bool {
	refused, ok := s.asRefusal(err)
	if !ok {
		return false
	}
	return s.refuse(log, rpc, resp, refused) == nil
}
