package workspace

import (
	"context"
	"errors"
	"fmt"
	"strings"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"google.golang.org/protobuf/proto"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/wsm"
)

const opStandingFinish = "daemon.workspace.standing_finish"

// FinishWaits is everything that blocks a delivered or abandoned finish: the
// quietness blockers (blockedClose) and, for a user's or an agent's finish,
// the family rule (wsm.HasOpenChildrenError). Each clears on its own, which is
// what lets a finish stand (agentrepl.v1.FinishWorkspaceDelivered.stand).
type FinishWaits struct {
	// Blocked is the quietness evidence, nil while the workspace is quiet.
	Blocked *footer.FinishBlocked
	// Family is the open children and workspaces landing into it, nil while
	// it has none.
	Family *wsm.HasOpenChildrenError
}

// None reports whether nothing blocks the finish.
func (w FinishWaits) None() bool { return w.Blocked == nil && w.Family == nil }

// standing is the footer's standing finish state over W: the quietness
// evidence, marked standing, with one composed sentence over every blocker.
// Nil when nothing blocks.
func (w FinishWaits) standing() *footer.FinishBlocked {
	if w.None() {
		return nil
	}
	out := footer.FinishBlocked{Reason: "open_children", Standing: true}
	var parts []string
	if w.Blocked != nil {
		out = *w.Blocked
		out.Standing = true
		parts = append(parts, w.Blocked.Detail)
	}
	if w.Family != nil {
		if len(w.Family.Children) > 0 {
			parts = append(parts, "its open children have not finished: "+familyNames(w.Family.Children))
		}
		if len(w.Family.LandingInto) > 0 {
			parts = append(parts, "the workspaces landing into it have not finished: "+familyNames(w.Family.LandingInto))
		}
	}
	out.Detail = "waiting to finish: " + strings.Join(parts, "; ")
	return &out
}

// Proto is W on the wire (agentrepl.v1.WorkspaceFinishWaits): the quietness
// evidence with its composed sentence, and the family refusal's members.
func (w FinishWaits) Proto() *agentreplv1.WorkspaceFinishWaits {
	out := &agentreplv1.WorkspaceFinishWaits{}
	if w.Blocked != nil {
		out.Blocked = finishBlockedProto(w.Blocked)
	}
	if f := w.Family; f != nil {
		out.OpenChildren = &agentreplv1.WorkspaceHasOpenChildren{
			Parent: f.Parent.Ref(), Children: familyRefs(f.Children), LandingInto: familyRefs(f.LandingInto),
		}
	}
	return out
}

// finishBlockedProto is BLOCKED on the wire
// (agentrepl.v1.WorkspaceFinishBlocked): THE ONE MAPPING of the quietness
// evidence, which the `blocked` refusal (refuseBlockedFinish) and a standing
// finish's waits (FinishWaits.Proto) both carry, so the two can never say it
// differently.
func finishBlockedProto(b *footer.FinishBlocked) *agentreplv1.WorkspaceFinishBlocked {
	return &agentreplv1.WorkspaceFinishBlocked{
		TurnInFlight: b.TurnInFlight, LiveWork: b.LiveWork,
		MergeQueued: b.MergeQueued, Summary: b.Detail,
	}
}

// messageFields is every scalar field of M keyed by its proto name, its
// default included: a wire message as a Refusal's Fields carry it, so an arm
// built from a message states every field the message does. A message, list
// or map field is a caller's defect, since Fields carries scalars alone.
func messageFields(m proto.Message) map[string]any {
	r := m.ProtoReflect()
	fields := r.Descriptor().Fields()
	out := make(map[string]any, fields.Len())
	for i := 0; i < fields.Len(); i++ {
		fd := fields.Get(i)
		if fd.IsList() || fd.IsMap() || fd.Message() != nil {
			panic(fmt.Sprintf("workspace: %s.%s is no scalar field, which a refusal's fields cannot carry", r.Descriptor().FullName(), fd.Name()))
		}
		out[string(fd.Name())] = r.Get(fd).Interface()
	}
	return out
}

// familyRefs is MEMBERS as workspace refs, in their order.
func familyRefs(members []wsm.FamilyRef) []*workspacev1.WorkspaceRef {
	refs := make([]*workspacev1.WorkspaceRef, len(members))
	for i, member := range members {
		refs[i] = member.Ref()
	}
	return refs
}

// familyNames is MEMBERS' names, comma-separated, in their order.
func familyNames(members []wsm.FamilyRef) string {
	names := make([]string, len(members))
	for i, member := range members {
		names[i] = member.Name
	}
	return strings.Join(names, ", ")
}

// finishWaits judges every rule a finish of RECORD by BY under CHILDREN
// applies, answering what blocks it, or a read that failed (recorded at
// ERROR). OWNTURN discounts the turn in flight (blockedClose). The family rule
// (wsm.RefuseFamilyFinish) is read only for a user's or an agent's finish of an
// open row, as the finish's own write applies it.
func (v *verbs) finishWaits(ctx context.Context, log dlog.Logger, record wsm.Workspace, by wsm.FinishCause, children wsm.ChildrenPolicy, ownTurn bool) (FinishWaits, error) {
	blocked, err := v.blockedClose(ctx, record.ID, ownTurn)
	if err != nil {
		log.Error(opFinish, "could not judge whether the workspace is quiet", dlog.Context{"cause": err.Error()})
		return FinishWaits{}, fmt.Errorf("finish %q: %w", record.ID, err)
	}
	waits := FinishWaits{Blocked: blocked}
	if record.Finished || !by.IsGesture() {
		return waits, nil
	}
	err = v.deps.DB.RefuseFamilyFinish(ctx, record.ID, children)
	var family *wsm.HasOpenChildrenError
	switch {
	case err == nil:
	case errors.As(err, &family):
		waits.Family = family
	default:
		log.Error(opFinish, "could not read whether the workspace has open children", dlog.Context{"children": children.String(), "cause": err.Error()})
		return FinishWaits{}, fmt.Errorf("finish %q: read its open children: %w", record.ID, err)
	}
	return waits, nil
}

// FinishStanding is a delivered or abandoned finish, as OUTCOME, that STANDS
// when something that clears on its own blocks it
// (agentrepl.v1.FinishWorkspaceDelivered.stand): a workspace whose running
// turn is all the finish waits on, or that is quiet with no open children,
// finishes now through Finish, which interrupts that turn (answering nil),
// and any other is registered as the workspace's standing finish request by
// BY, its turn left running, answering what it waits on.
//
// THE TURN IS INTERRUPTED ONCE, BY Finish ITSELF, under the finish's lease.
// Interrupted here as well, ahead of Finish, the turn was killed twice: the
// second kill named the turn the first had already stopped, whose joined
// prompt the shim had since opened as its own turn, so the shim refused it as
// not_the_open_turn and the finish was refused with nothing changed
// (2026-12-17 22:45:17, summarize-gmail-document).
//
// UNCOMMITTED CHANGES NEVER STAND: they do not clear on their own, so a
// delivered finish of a dirty worktree is refused at once
// (refuseUncommitted), as the finish itself would refuse it.
func (v *verbs) FinishStanding(ctx context.Context, ws ids.WorkspaceID, by wsm.FinishCause, outcome wsm.FinishOutcome, children wsm.ChildrenPolicy) (*FinishWaits, error) {
	record, log, err := v.owned(ctx, "FinishWorkspace", ws)
	if err != nil {
		return nil, err
	}
	if err := refuseRepositoryLead(log, opStandingFinish, record); err != nil {
		return nil, err
	}
	if err := v.refuseUncommitted(ctx, log, record, outcome); err != nil {
		return nil, err
	}
	beside, err := v.finishWaits(ctx, log, record, by, children, true)
	if err != nil {
		return nil, err
	}
	if beside.None() {
		return nil, v.Finish(ctx, ws, by, outcome, children)
	}
	v.spareTurn(log, ws, beside)
	waits, err := v.finishWaits(ctx, log, record, by, children, false)
	if err != nil {
		return nil, err
	}
	if err := v.standFinish(ctx, log, ws, by, outcome, children, waits); err != nil {
		return nil, err
	}
	return &waits, nil
}

// standFinish registers WS's standing finish request by BY, recording
// OUTCOME and CHILDREN, stands what it waits on in the footer, and reports the workspace to
// the standing finishes, so a blocker that cleared between the judgment and
// the write is judged again rather than missed.
func (v *verbs) standFinish(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, by wsm.FinishCause, outcome wsm.FinishOutcome, children wsm.ChildrenPolicy, waits FinishWaits) error {
	if err := v.deps.DB.RequestFinish(ctx, ws, wsm.FinishRequest{At: v.now(), By: by, Outcome: outcome, Children: children}); err != nil {
		log.Error(opStandingFinish, "could not register the standing finish request", dlog.Context{"by": string(by), "outcome": outcome.String(), "children": children.String(), "cause": err.Error()})
		return fmt.Errorf("finish %q: register the standing finish request: %w", ws, err)
	}
	v.deps.Footer.SetFinishing(ws, waits.standing())
	log.Info(opStandingFinish, "the finish stands; the daemon finishes the workspace once nothing blocks it", dlog.Context{
		"by": string(by), "outcome": outcome.String(), "children": children.String(), "waits_on": waitsOn(waits)})
	v.deps.StandingFinishes.Reconsider(ws)
	return nil
}

// waitsOn is W's composed sentence for a record, "nothing" when it is empty.
func waitsOn(w FinishWaits) string {
	if s := w.standing(); s != nil {
		return s.Detail
	}
	return "nothing"
}

// FinishDue reports whether WS has a standing finish request nothing blocks,
// so the standing finishes are about to carry it out (promptqueue.Deps.
// Finishes). A delivered finish of a dirty tree is never due: it is withdrawn
// instead, and the workspace goes on being served.
func (v *verbs) FinishDue(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	record, log, standing, err := v.judgeableRequest(ctx, ws)
	if err != nil || !standing {
		return false, err
	}
	request := record.FinishRequest
	waits, err := v.finishWaits(ctx, log, record, request.By, request.Children, false)
	if err != nil || !waits.None() {
		return false, err
	}
	err = v.refuseUncommitted(ctx, log, record, request.Outcome)
	if refused, ok := AsRefusal(err); ok && refused.Arm == ArmUncommittedChanges {
		return false, nil
	}
	return err == nil, err
}

// judgeableRequest answers WS's record and logger when it has a standing
// finish request this daemon is to judge: none for a workspace another daemon
// serves (owned), a finished one, or one with no request.
func (v *verbs) judgeableRequest(ctx context.Context, ws ids.WorkspaceID) (wsm.Workspace, dlog.Logger, bool, error) {
	record, log, err := v.owned(ctx, opStandingFinish, ws)
	if err != nil {
		if _, refused := AsRefusal(err); refused {
			return wsm.Workspace{}, nil, false, nil
		}
		return wsm.Workspace{}, nil, false, err
	}
	if record.Finished || record.FinishRequest == nil {
		log.Debug(opStandingFinish, "no finish request stands, so there is nothing to judge", dlog.Context{"finished": record.Finished})
		return record, log, false, nil
	}
	return record, log, true, nil
}

// ReconsiderFinishRequest judges WS's standing finish request again: a
// finished workspace or one with no request is left alone; one something still
// blocks keeps waiting, its footer state brought up to date; a quiet one with
// no open children is finished through the ordinary finish, as the request's
// asker and with its outcome, with no turn interrupted. A workspace this
// daemon does not serve (handed away, not yet adopted) is left to the daemon
// that does, whose own edges judge it.
//
// A DELIVERED REQUEST WHOSE WORKTREE GAINED UNCOMMITTED CHANGES since it was
// registered is withdrawn: they never clear on their own, and the finish would
// only be refused on every edge.
func (v *verbs) ReconsiderFinishRequest(ctx context.Context, ws ids.WorkspaceID) error {
	record, log, standing, err := v.judgeableRequest(ctx, ws)
	if err != nil || !standing {
		return err
	}
	by, outcome, children := record.FinishRequest.By, record.FinishRequest.Outcome, record.FinishRequest.Children
	waits, err := v.finishWaits(ctx, log, record, by, children, false)
	if err != nil {
		return err
	}
	if !waits.None() {
		v.deps.Footer.SetFinishing(ws, waits.standing())
		log.Info(opStandingFinish, "the standing finish still waits", dlog.Context{"waits_on": waitsOn(waits)})
		return nil
	}
	// RECORDED BEFORE THE FINISH: the finish evicts the workspace's log sinks,
	// and records its own success as its last line.
	log.Info(opStandingFinish, "nothing blocks the standing finish any more; it is carried out", dlog.Context{"by": string(by), "outcome": outcome.String(), "children": children.String()})
	err = v.finishQuietly(ctx, ws, by, outcome, children)
	if r, refused := AsRefusal(err); refused && r.Arm == ArmUncommittedChanges {
		log.Info(opStandingFinish, "the standing finish found uncommitted changes in the worktree, which never clear on their own; the request is withdrawn", dlog.Context{"outcome": outcome.String()})
		_, err := v.WithdrawFinishRequest(ctx, ws, WithdrawnByUncommittedChanges)
		return err
	}
	if !isFinishRefusal(err) {
		return err
	}
	// SOMETHING BLOCKED AGAIN between the judgment and the finish (a turn
	// started, a child opened): the request keeps standing, the footer draws
	// what it waits on again over the one-time refusal the finish stood, and
	// the edge that clears that blocker judges it again.
	log.Info(opStandingFinish, "the standing finish was blocked again as it was carried out; it keeps waiting", dlog.Context{"cause": err.Error()})
	waits, err = v.finishWaits(ctx, log, record, by, children, false)
	if err != nil {
		return err
	}
	v.deps.Footer.SetFinishing(ws, waits.standing())
	return nil
}

// ReconsiderFinishRequests judges every standing finish request again
// (ReconsiderFinishRequest), for an edge that may clear a blocker of any
// workspace: a workspace finishing or retargeted leaves its ancestors' and
// its landing target's families. Every request is judged; the failures are
// answered together.
func (v *verbs) ReconsiderFinishRequests(ctx context.Context) error {
	standing, err := v.deps.DB.FinishRequests(ctx)
	if err != nil {
		v.deps.Log.Global().Error(opStandingFinish, "could not read the standing finish requests", dlog.WithCause(nil, err))
		return fmt.Errorf("reconsider the standing finish requests: %w", err)
	}
	var errs []error
	for _, ws := range standing {
		errs = append(errs, v.ReconsiderFinishRequest(ctx, ws))
	}
	return errors.Join(errs...)
}

// FinishWithdrawal names what withdrew a standing finish request.
type FinishWithdrawal string

// What withdraws a standing finish request. A finish clears it too, in the
// registry's own MarkFinished.
const (
	// WithdrawnByRequest is WithdrawWorkspaceFinish: the workspace's agent, the
	// user, or another workspace's agent asked.
	WithdrawnByRequest FinishWithdrawal = "request"
	// WithdrawnByUserPrompt is a prompt the user sent the workspace: the user
	// works with it again, so it is never finished under them.
	WithdrawnByUserPrompt FinishWithdrawal = "user_prompt"
	// WithdrawnByHeldPromptRelease is the user releasing a held prompt to the
	// workspace's session, which delivers the user's own intent.
	WithdrawnByHeldPromptRelease FinishWithdrawal = "held_prompt_released"
	// WithdrawnByUncommittedChanges is a delivered request whose worktree
	// gained uncommitted changes, which never clear on their own.
	WithdrawnByUncommittedChanges FinishWithdrawal = "uncommitted_changes"
)

// WithdrawFinishRequest withdraws WS's standing finish request, as BY says,
// answering whether one stood; the footer's waiting state goes with it.
func (v *verbs) WithdrawFinishRequest(ctx context.Context, ws ids.WorkspaceID, by FinishWithdrawal) (bool, error) {
	_, log, err := v.owned(ctx, "WithdrawWorkspaceFinish", ws)
	if err != nil {
		return false, err
	}
	withdrawn, err := v.deps.DB.WithdrawFinishRequest(ctx, ws)
	if err != nil {
		log.Error(opStandingFinish, "could not withdraw the standing finish request", dlog.Context{"withdrawn_by": string(by), "cause": err.Error()})
		return false, fmt.Errorf("withdraw the finish request of %q: %w", ws, err)
	}
	if !withdrawn {
		log.Debug(opStandingFinish, "no finish request stood to withdraw", dlog.Context{"withdrawn_by": string(by)})
		return false, nil
	}
	v.deps.Footer.SetFinishing(ws, nil)
	log.Info(opStandingFinish, "withdrew the standing finish request; the workspace stays open", dlog.Context{"withdrawn_by": string(by)})
	return true, nil
}
