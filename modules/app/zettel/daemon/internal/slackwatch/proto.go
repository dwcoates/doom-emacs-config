package slackwatch

import (
	"fmt"

	"google.golang.org/protobuf/types/known/timestamppb"

	watcherv1 "zettel/proto/watcher/v1"

	"zettel/daemon/internal/watcherstore"
	"zettel/daemon/internal/watchkeys"
)

// The contract's spellings of the watcher's facts (watcher.v1
// slack_thread.proto and slack_reactions.proto), each one mapping, here.

// ModeOf reads a contract mode, false for one with no arm set.
func ModeOf(m *watcherv1.SlackThreadMode) (watcherstore.SlackThreadMode, bool) {
	switch m.GetMode().(type) {
	case *watcherv1.SlackThreadMode_Listen:
		return watcherstore.SlackThreadModeListen, true
	case *watcherv1.SlackThreadMode_Respond:
		return watcherstore.SlackThreadModeRespond, true
	case *watcherv1.SlackThreadMode_Interact:
		return watcherstore.SlackThreadModeInteract, true
	}
	return "", false
}

// ModeProto spells MODE.
func ModeProto(mode watcherstore.SlackThreadMode) *watcherv1.SlackThreadMode {
	switch mode {
	case watcherstore.SlackThreadModeListen:
		return &watcherv1.SlackThreadMode{Mode: &watcherv1.SlackThreadMode_Listen{Listen: &watcherv1.SlackThreadModeListen{}}}
	case watcherstore.SlackThreadModeRespond:
		return &watcherv1.SlackThreadMode{Mode: &watcherv1.SlackThreadMode_Respond{Respond: &watcherv1.SlackThreadModeRespond{}}}
	case watcherstore.SlackThreadModeInteract:
		return &watcherv1.SlackThreadMode{Mode: &watcherv1.SlackThreadMode_Interact{Interact: &watcherv1.SlackThreadModeInteract{}}}
	}
	panic(fmt.Sprintf("slackwatch: no mode %q", mode))
}

// ParseMode reads a mode as the command line spells it.
func ParseMode(text string) (watcherstore.SlackThreadMode, bool) {
	mode := watcherstore.SlackThreadMode(text)
	return mode, mode.Valid()
}

// PostsProto spells P.
func PostsProto(p Posts) *watcherv1.SlackThreadPosts {
	return &watcherv1.SlackThreadPosts{Made: uint32(p.Made), Limit: uint32(p.Limit)}
}

// ThreadProto spells the thread KEY as URL named it.
func ThreadProto(key watcherstore.SlackThreadKey, url string) *watcherv1.SlackThreadRef {
	return &watcherv1.SlackThreadRef{Channel: key.Channel, ThreadTs: key.ThreadTS, Url: url}
}

// SubscriptionProto spells SUB; the daemon adds its subscriber's directory.
func SubscriptionProto(sub watcherstore.SlackThreadSubscription) *watcherv1.SlackThreadSubscription {
	out := &watcherv1.SlackThreadSubscription{
		Subscriber:      &watcherv1.Workspace{Id: string(sub.Subscriber)},
		Thread:          ThreadProto(sub.Thread, sub.URL),
		Mode:            ModeProto(sub.Mode),
		Origin:          &watcherv1.SlackThreadSubscriptionOrigin{Origin: &watcherv1.SlackThreadSubscriptionOrigin_Requested{Requested: &watcherv1.SlackThreadSubscriptionOriginRequested{}}},
		SubscribedAt:    timestamppb.New(sub.SubscribedAt),
		Posts:           PostsProto(PostsOf(sub)),
		Health:          &watcherv1.SlackThreadSubscriptionHealth{Health: &watcherv1.SlackThreadSubscriptionHealth_Healthy{Healthy: &watcherv1.SlackThreadSubscriptionHealthy{}}},
		PendingMessages: uint32(sub.Pending),
	}
	if sub.Origin == watcherstore.SlackThreadOriginCreation {
		out.Origin.Origin = &watcherv1.SlackThreadSubscriptionOrigin_Creation{Creation: &watcherv1.SlackThreadSubscriptionOriginCreation{}}
	}
	if sub.FailingSince != nil {
		out.Health.Health = &watcherv1.SlackThreadSubscriptionHealth_Failing{Failing: &watcherv1.SlackThreadSubscriptionFailing{
			Since: timestamppb.New(*sub.FailingSince), Detail: sub.FailureDetail}}
	}
	return out
}

// optionalPriority reads a contract priority, nil for none.
func optionalPriority(p *watcherv1.WorkspacePriority) *watcherstore.Priority {
	var level watcherstore.Priority
	switch p.GetLevel().(type) {
	case *watcherv1.WorkspacePriority_P05:
		level = watchkeys.PriorityP05
	case *watcherv1.WorkspacePriority_P1:
		level = watchkeys.PriorityP1
	case *watcherv1.WorkspacePriority_P2:
		level = watchkeys.PriorityP2
	case *watcherv1.WorkspacePriority_P3:
		level = watchkeys.PriorityP3
	default:
		return nil
	}
	return &level
}

// priorityProto spells P. A level no one declares is a defect, and panics.
func priorityProto(p watcherstore.Priority) *watcherv1.WorkspacePriority {
	switch p {
	case watchkeys.PriorityP05:
		return &watcherv1.WorkspacePriority{Level: &watcherv1.WorkspacePriority_P05{P05: &watcherv1.WorkspacePriorityP05{}}}
	case watchkeys.PriorityP1:
		return &watcherv1.WorkspacePriority{Level: &watcherv1.WorkspacePriority_P1{P1: &watcherv1.WorkspacePriorityP1{}}}
	case watchkeys.PriorityP2:
		return &watcherv1.WorkspacePriority{Level: &watcherv1.WorkspacePriority_P2{P2: &watcherv1.WorkspacePriorityP2{}}}
	case watchkeys.PriorityP3:
		return &watcherv1.WorkspacePriority{Level: &watcherv1.WorkspacePriority_P3{P3: &watcherv1.WorkspacePriorityP3{}}}
	}
	panic(fmt.Sprintf("slackwatch: no priority %d", int(p)))
}

// BindingOf reads a contract binding, false when its thread arm or its
// subscription's mode is unset.
func BindingOf(b *watcherv1.SlackReactionBinding) (watcherstore.SlackReactionBinding, bool) {
	out := watcherstore.SlackReactionBinding{Emoji: b.GetEmoji(), OneShot: b.GetAction().GetOneShot(), Priority: optionalPriority(b.GetAction().GetPriority())}
	switch arm := b.GetAction().GetThread().(type) {
	case *watcherv1.SlackReactionAction_Announced:
		out.Thread = watcherstore.SlackReactionAnnounced
	case *watcherv1.SlackReactionAction_Subscribed:
		mode, ok := ModeOf(arm.Subscribed.GetMode())
		if !ok {
			return watcherstore.SlackReactionBinding{}, false
		}
		out.Thread, out.Mode = watcherstore.SlackReactionSubscribed, mode
	default:
		return watcherstore.SlackReactionBinding{}, false
	}
	return out, true
}

// BindingProto spells B.
func BindingProto(b watcherstore.SlackReactionBinding) *watcherv1.SlackReactionBinding {
	action := &watcherv1.SlackReactionAction{OneShot: b.OneShot}
	switch b.Thread {
	case watcherstore.SlackReactionAnnounced:
		action.Thread = &watcherv1.SlackReactionAction_Announced{Announced: &watcherv1.SlackReactionActionAnnounced{}}
	case watcherstore.SlackReactionSubscribed:
		action.Thread = &watcherv1.SlackReactionAction_Subscribed{Subscribed: &watcherv1.SlackReactionActionSubscribed{Mode: ModeProto(b.Mode)}}
	default:
		panic(fmt.Sprintf("slackwatch: a binding of %q relates to its thread as %q", b.Emoji, b.Thread))
	}
	if b.Priority != nil {
		action.Priority = priorityProto(*b.Priority)
	}
	return &watcherv1.SlackReactionBinding{Emoji: b.Emoji, Action: action}
}

// SettingsProto spells S; the daemon adds its repository's directory.
func SettingsProto(s watcherstore.SlackReactionSettings) *watcherv1.SlackReactionSettings {
	out := &watcherv1.SlackReactionSettings{Baseline: &watcherv1.SlackReactionSettings_Pending{Pending: &watcherv1.SlackReactionBaselinePending{}}}
	if s.WatchUser != "" {
		out.WatchUser = &watcherv1.SlackReactionWatchUser{UserId: s.WatchUser}
	}
	if s.RepoID != "" {
		out.Repository = &watcherv1.Repository{Id: s.RepoID}
	}
	for _, b := range s.Bindings {
		out.Bindings = append(out.Bindings, BindingProto(b))
	}
	if s.BaselinedAt != nil {
		out.Baseline = &watcherv1.SlackReactionSettings_Recorded{Recorded: &watcherv1.SlackReactionBaselineRecorded{At: timestamppb.New(*s.BaselinedAt)}}
	}
	return out
}

// PollsProto spells P.
func PollsProto(p PollState) *watcherv1.GetSlackStatusReactionPolls {
	switch {
	case len(p.Missing) > 0:
		return &watcherv1.GetSlackStatusReactionPolls{Polls: &watcherv1.GetSlackStatusReactionPolls_Inactive{Inactive: &watcherv1.GetSlackStatusReactionPollsInactive{Missing: p.Missing}}}
	case !p.Polled:
		return &watcherv1.GetSlackStatusReactionPolls{Polls: &watcherv1.GetSlackStatusReactionPolls_Starting{Starting: &watcherv1.GetSlackStatusReactionPollsStarting{}}}
	case p.Failure != "":
		return &watcherv1.GetSlackStatusReactionPolls{Polls: &watcherv1.GetSlackStatusReactionPolls_Failed{Failed: &watcherv1.GetSlackStatusReactionPollsFailed{At: timestamppb.New(p.At), Detail: p.Failure}}}
	}
	return &watcherv1.GetSlackStatusReactionPolls{Polls: &watcherv1.GetSlackStatusReactionPolls_Succeeded{Succeeded: &watcherv1.GetSlackStatusReactionPollsSucceeded{At: timestamppb.New(p.At), Fired: uint32(p.Fired)}}}
}

// LoginProto spells L.
func LoginProto(l Login) *watcherv1.GetSlackStatusLogin {
	if l.Username != "" {
		return &watcherv1.GetSlackStatusLogin{Login: &watcherv1.GetSlackStatusLogin_Known{Known: &watcherv1.GetSlackStatusLoginKnown{Username: l.Username}}}
	}
	return &watcherv1.GetSlackStatusLogin{Login: &watcherv1.GetSlackStatusLogin_Failed{Failed: &watcherv1.GetSlackStatusLoginFailed{Detail: l.Failure}}}
}

// MessageProto spells M.
func MessageProto(m Message) *watcherv1.SlackThreadMessage {
	return &watcherv1.SlackThreadMessage{Ts: m.TS, Author: m.Author, Text: m.Text, OwnPost: m.OwnPost}
}
