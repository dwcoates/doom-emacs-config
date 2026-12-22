package footer

import (
	"time"

	"google.golang.org/protobuf/encoding/prototext"
	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/resolve/ladder"
)

// THE ACTIVITY CELL is the strip's finest cell, and every status arm ALWAYS
// sets it. EACH STATUS SHOWS EXACTLY ONE SOURCE, which its activity message
// can alone carry (owner ruling, 2026-12-22; agent-repl AGENTS.md "Each footer
// status shows exactly one activity source"):
//
//	idle, interrupted, merged, background   the workspace's activity sentence,
//	                                        or the account's usage while none
//	                                        is set (settled);
//	working, permission, question,          the account's usage (usage.go); a
//	starting, updating, loading             stalled response its vendor silence;
//	waiting                                 the wakeup, or the interrupt landing;
//	merging, finishing                      the current step, or what blocks;
//	every fault status                      one fixed plain English cause.
//
// NOTHING IS RANKED HERE. A deploy's progress is the strip's own field
// (update.go), and an event that takes no line is recorded (event.go).

// stamp renders an activity's standing instant.
func stamp(t time.Time) *frontendv1.FooterStatusActivityAt {
	return &frontendv1.FooterStatusActivityAt{AtMs: epochMs(t)}
}

// settled is the cell of a status with nothing in flight: what the workspace's
// last turn did, in its agent's own words, or the account's usage while the
// agent has set none.
func (r *resolver) settled(s *wsState) *frontendv1.FooterActivitySettled {
	if s.sentence != "" {
		return &frontendv1.FooterActivitySettled{Source: &frontendv1.FooterActivitySettled_Sentence{
			Sentence: &frontendv1.FooterActivitySentence{Text: s.sentence}}}
	}
	return &frontendv1.FooterActivitySettled{Source: &frontendv1.FooterActivitySettled_Usage{Usage: r.usage(s)}}
}

// workingActivity resolves the cell under STEP, the working status's step
// already resolved. THE STEP AND THE LINE THAT EXPLAINS IT ARE ONE DECISION:
// under a stalled wait the cell is the vendor-silence line, always, so the
// step can never stand without it. Otherwise it is the account's usage.
func (r *resolver) workingActivity(s *wsState, step *frontendv1.FooterStatusWorking) *frontendv1.FooterStatusWorkingActivity {
	if ladder.VendorWaitBlue(step) {
		return silenceActivity(s)
	}
	return &frontendv1.FooterStatusWorkingActivity{Line: &frontendv1.FooterStatusWorkingActivity_Usage{Usage: r.usage(s)}}
}

// mergingActivity resolves the cell while a merge is in flight: the step's own
// line, which the orchestrator composes and clears when its step ends, or the
// account's usage for a step with none.
func (r *resolver) mergingActivity(s *wsState) *frontendv1.FooterStatusMergingActivity {
	if s.merge.Line == nil {
		return &frontendv1.FooterStatusMergingActivity{Line: &frontendv1.FooterStatusMergingActivity_Usage{Usage: r.usage(s)}}
	}
	return mergingStep(&frontendv1.FooterStatusMergingLine{
		At:   stamp(s.merge.LineAt),
		Line: &frontendv1.FooterStatusMergingLine_MergeStep{MergeStep: s.merge.Line},
	})
}

// mergingStep is the merging cell standing on LINE.
func mergingStep(line *frontendv1.FooterStatusMergingLine) *frontendv1.FooterStatusMergingActivity {
	return &frontendv1.FooterStatusMergingActivity{Line: &frontendv1.FooterStatusMergingActivity_Step{Step: line}}
}

// finishingActivity resolves the cell while a finish is blocked: what blocks
// it, standing since it was stated.
func finishingActivity(s *wsState) *frontendv1.FooterStatusFinishingActivity {
	return &frontendv1.FooterStatusFinishingActivity{
		At:       stamp(s.closingAt),
		Blockers: &frontendv1.FooterStatusFinishingBlockers{Text: s.closing.Detail},
	}
}

// messageArm answers the message set in the named oneof, if any.
func messageArm(m protoreflect.Message, oneof string) (protoreflect.Message, bool) {
	o := m.Descriptor().Oneofs().ByName(protoreflect.Name(oneof))
	if o == nil {
		return nil, false
	}
	field := m.WhichOneof(o)
	if field == nil || field.Kind() != protoreflect.MessageKind {
		return nil, false
	}
	return m.Get(field).Message(), true
}

// activityLine is the published activity cell as the log states it: the arm
// that stands and what it says. The zero value is no line.
type activityLine struct {
	kind string
	text string
}

// name is the arm for the record ("usage", "sentence", "deploy", "cause"),
// "none" when no line stands.
func (l activityLine) name() string {
	if l.kind == "" {
		return "none"
	}
	return l.kind
}

// deployLineKind names a deploy's progress, which stands over the status's own
// line.
const deployLineKind = "deploy"

// activityLineOf reads the one activity line a strip carries: a deploy's
// progress when one stands, else whichever line its status arm's `activity`
// carries.
//
// AN INSTANT AND THE USAGE'S FIGURES ARE NOT PART OF THE LINE: the line is
// what KIND of thing the reader sees and what it says, and a re-stamp or a
// moved percentage is not a change to it.
func activityLineOf(strip *frontendv1.FooterStrip) activityLine {
	if deploy := strip.GetDeploy(); deploy != nil {
		return activityLine{kind: deployLineKind, text: whole(deploy)}
	}
	arm, ok := messageArm(strip.GetStatus().ProtoReflect(), "status")
	if !ok {
		return activityLine{}
	}
	field := arm.Descriptor().Fields().ByName("activity")
	if field == nil || field.Kind() != protoreflect.MessageKind || !arm.Has(field) {
		return activityLine{}
	}
	return lineOfActivity(arm.Get(field).Message().Interface())
}

// usageLine is the account's usage as the log states it: its figures are no
// part of the line.
var usageLine = activityLine{kind: "usage"}

// lineOfActivity reads one status arm's activity message. A message it does
// not know is recorded under its own name and whole content, so a line added
// to the contract is never missing from the record;
// TestEveryStatusActivityIsNamedInTheRecord names each one here.
func lineOfActivity(activity proto.Message) activityLine {
	switch a := activity.(type) {
	case *frontendv1.FooterActivityUsage:
		return usageLine
	case *frontendv1.FooterActivitySettled:
		if sentence := a.GetSentence(); sentence != nil {
			return activityLine{kind: "sentence", text: sentence.GetText()}
		}
		return usageLine
	case *frontendv1.FooterActivityCause:
		return causeLine(a)
	case *frontendv1.FooterStatusVendorFaultActivity:
		if retrying := a.GetRetrying(); retrying != nil {
			return activityLine{kind: "retrying", text: whole(retrying)}
		}
		return causeLine(a.GetCause().GetCause())
	case *frontendv1.FooterStatusNetworkFaultActivity:
		return causeLine(a.GetCause())
	case *frontendv1.FooterStatusWorkingActivity:
		if silence := a.GetVendorSilence(); silence != nil {
			heard := silence.GetNotStarted().GetLastHeard()
			if stalled := silence.GetStalled(); stalled != nil {
				heard = stalled.GetLastHeard()
			}
			return activityLine{kind: "vendor_silence", text: heard.GetText()}
		}
		return usageLine
	case *frontendv1.FooterStatusWaitingActivity:
		switch {
		case a.GetWakeup() != nil:
			return activityLine{kind: "wakeup", text: whole(a.GetWakeup())}
		case a.GetInterrupting() != nil:
			return activityLine{kind: "interrupting"}
		default:
			return usageLine
		}
	case *frontendv1.FooterStatusMergingActivity:
		step := a.GetStep()
		switch {
		case step.GetGatedCall() != nil:
			return activityLine{kind: "gated_call", text: step.GetGatedCall().GetText()}
		case step.GetQuestionLead() != nil:
			return activityLine{kind: "question_lead", text: step.GetQuestionLead().GetText()}
		case step.GetMergeStep() != nil:
			return activityLine{kind: "merge_step", text: whole(step.GetMergeStep())}
		default:
			return usageLine
		}
	case *frontendv1.FooterStatusFinishingActivity:
		return activityLine{kind: "blockers", text: a.GetBlockers().GetText()}
	default:
		return activityLine{kind: string(activity.ProtoReflect().Descriptor().Name()), text: whole(activity)}
	}
}

// causeLine is a fault's cause as the log states it.
func causeLine(cause *frontendv1.FooterActivityCause) activityLine {
	return activityLine{kind: "cause", text: cause.GetText()}
}

// whole is a line's whole content, for a line with no one sentence.
func whole(line proto.Message) string {
	return prototext.MarshalOptions{}.Format(line)
}
