// Package workspacesubs tells each WORKSPACE SUBSCRIBER's agent about the
// edges of the workspaces it follows (agentrepl.v1.SubscribeWorkspace).
//
// It observes the lifecycle edges (wsedges.Observer). Each edge is kept in
// order in memory, and one loop delivers it: it reads the followed
// workspace's subscribers at delivery time, and submits ONE notice to each
// whose subscription asks for that event, carrying the followed workspace's
// status as it then stands (agentrepl.v1.WorkspaceStatus), so a notice can
// never describe a workspace differently from a read.
//
// THE NOTICE TAKES THE PATH EVERY UNDER-THE-HOOD REPORT TO AN AGENT TAKES: a
// deferred prompt submitted through the prompt handler, under its own origin
// (PROMPT_ORIGIN_WORKSPACE_NOTICE), which the feed draws as the Workspace
// Monitor's notice (feed.DaemonSubsystem). It is
// delivered on arrival: it joins a running turn after its current tool call
// and wakes an idle agent.
//
// A SUBSCRIBER IS NEVER TOLD A WORKSPACE THAT NO LONGER STANDS, AND ITS
// NOTICES NEVER PILE UP: each subscriber holds at most one untold notice per
// followed workspace, recorded durably (wsm UntoldWorkspaceNotice), and the
// next edge supersedes it and says its changes again first
// (internal/untoldnotice, the supersession the merge queue notifier shares).
// A busy subscriber was otherwise told each edge as its own turn, frozen at
// its submission, long after the workspace moved on (2026-10-22: nine
// standing for one subscriber, one telling a closed workspace "open, running
// a turn").
//
// NOTHING THAT REPORTS EVER WAITS ON A DELIVERY: an edge only appends, and the
// loop delivers everything pending before it ends.
package workspacesubs

import (
	"context"
	"errors"
	"fmt"
	"strings"
	"time"

	"agentrepl/logging/logsite"
	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/briefprompt"
	"agent-repld/internal/dlog"
	"agent-repld/internal/ghrefs"
	"agent-repld/internal/ids"
	"agent-repld/internal/merge"
	"agent-repld/internal/noticeloop"
	"agent-repld/internal/prompthandler"
	"agent-repld/internal/untoldnotice"
	"agent-repld/internal/wsm"
)

// op is the operation every record of this package carries.
const op = "daemon.workspacesubs"

// BriefNotice is the brief a notice is composed from. Its first line is the
// notice's headline.
const BriefNotice = "workspace-notice"

// BriefChildLanded is the brief a one-shot child's landing is told its parent
// by, at the landing, or at the deploy mediator's approval of its deploy when
// the repository's deploys are checked (DeployJudged): ONE LINE (owner ruling, 2026-11-26: landing reports are brief), as the
// child's own feed and its bubble in the parent's feed say the rest.
const BriefChildLanded = "workspace-child-landed"

// Origin is every notice's prompt origin.
const Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_NOTICE

// Subscribers reads a followed workspace's subscriptions.
type Subscribers interface {
	WorkspaceSubscribers(ctx context.Context, followed wsm.WorkspaceID) ([]wsm.WorkspaceSubscription, error)
	// MarkParentUpdated records a child's one update to its parent told, so
	// the parent follows nothing of it after (wsm.ParentFollowedEvents).
	MarkParentUpdated(ctx context.Context, child wsm.WorkspaceID, at time.Time) error
}

// Untold reads and records each subscriber's untold notice per followed
// workspace (wsm UntoldWorkspaceNotice), the durable half of the supersession.
type Untold interface {
	UntoldWorkspaceNotice(ctx context.Context, subscriber, followed ids.WorkspaceID) (wsm.UntoldWorkspaceNotice, bool, error)
	RecordUntoldWorkspaceNotice(ctx context.Context, n wsm.UntoldWorkspaceNotice) error
}

// Records reads a followed workspace's registry record: a landed one-shot's
// landing effects (wsm.LandingEffects).
type Records interface {
	Workspace(ctx context.Context, id wsm.WorkspaceID) (wsm.Workspace, error)
}

// Judging answers whether a workspace's landing waits for its deploy's
// verdict (merge.Orchestrator.LandingAwaitsJudgment).
type Judging interface {
	LandingAwaitsJudgment(ctx context.Context, ws ids.WorkspaceID) (bool, error)
}

// Deps are the service's collaborators: everything but the prompt handler,
// which is handed to Run.
type Deps struct {
	Subscribers Subscribers
	// Records reads the landed workspace's record, for the compaction its
	// requester asked for.
	Records Records
	// Holds retires a notice a newer one supersedes.
	Holds untoldnotice.Holds
	// Untold keeps each subscriber's untold notice across restarts.
	Untold Untold
	// Status answers a workspace's status as an agent reads it
	// (workspace.Verbs.Status).
	Status func(ctx context.Context, ws ids.WorkspaceID) (*agentreplv1.WorkspaceStatus, error)
	// Judging says which landings a parent's one update waits on the deploy
	// mediator's verdict for.
	Judging Judging
	// Briefs loads and splices a brief at use time.
	Briefs merge.BriefLoader
	// Notices measures every notice this service submits
	// (briefprompt.Composer.Meter). REQUIRED.
	Notices briefprompt.Meter
	// MintKey mints an idempotency key for one submission.
	MintKey func(prefix string) (string, error)
	// Now stamps a parent's one update told.
	Now func() time.Time
	Log dlog.Surfaces
}

// edge is one lifecycle edge of a followed workspace.
type edge struct {
	ws    ids.WorkspaceID
	event wsm.WorkspaceEvent
	// pr is the pull request a WorkspaceEventPullRequest edge names; zero for
	// every other event.
	pr wsm.PullRequestKey
	// detail is what the edge says beyond its kind: how a close ended
	// (closed, killed or nuked), why a merge was evicted, why a deploy failed
	// (empty for a build that is running). Empty for every other event.
	detail string
	// judged marks an edge that is a deploy check's verdict on a landing
	// (DeployJudged): it is told only to a parent whose one update is still
	// unspent, the landing's own edge having withheld it.
	judged bool
}

// Service is the notifier. It implements wsedges.Observer.
type Service struct {
	deps Deps
	loop *noticeloop.Loop[edge]
}

// New builds the service.
func New(deps Deps) *Service {
	s := &Service{deps: deps}
	s.loop = noticeloop.New(func(e edge) {
		deps.Log.Global().Info(op, "a workspace's edge came after the notifier stopped, as the daemon stood down; its subscribers are not told, and the next notice carries its effect", edgeFields(e))
	})
	return s
}

// TurnStarted implements wsedges.Observer.
func (s *Service) TurnStarted(ws ids.WorkspaceID) {
	s.loop.Report(edge{ws: ws, event: wsm.WorkspaceEventTurnStarted})
}

// TurnEnded implements wsedges.Observer.
func (s *Service) TurnEnded(ws ids.WorkspaceID) {
	s.loop.Report(edge{ws: ws, event: wsm.WorkspaceEventTurnEnded})
}

// TurnEndedUnobserved implements wsedges.Observer: an end no daemon watched
// is never told as news.
func (s *Service) TurnEndedUnobserved(ids.WorkspaceID) {}

// NeedsInput implements wsedges.Observer.
func (s *Service) NeedsInput(ws ids.WorkspaceID) {
	s.loop.Report(edge{ws: ws, event: wsm.WorkspaceEventNeedsInput})
}

// Landed implements wsedges.Observer.
func (s *Service) Landed(ws ids.WorkspaceID) {
	s.loop.Report(edge{ws: ws, event: wsm.WorkspaceEventLanded})
}

// DeployJudged implements merge.DeployJudgments: a parent's one update about
// each landing the check covers is told now, the landing's own edge having
// withheld it for this verdict. An approved deploy tells it as a landing,
// and a deploy the mediator never approved as a failed deploy.
func (s *Service) DeployJudged(j merge.DeployJudgment) {
	for _, ws := range j.Landed {
		e := edge{ws: ws, event: wsm.WorkspaceEventLanded, judged: true}
		if !j.Approved {
			e = edge{ws: ws, event: wsm.WorkspaceEventDeployed, judged: true,
				detail: "the deploy mediator did not approve the deploy that carries its landing (" + strings.ReplaceAll(j.Outcome, "_", " ") + ")"}
		}
		s.loop.Report(e)
	}
}

// Closed implements wsedges.Observer.
func (s *Service) Closed(before wsm.Workspace, how wsm.CloseHow) {
	s.loop.Report(edge{ws: before.ID, event: wsm.WorkspaceEventClosed, detail: how.String()})
}

// Deployed implements wsedges.Observer.
func (s *Service) Deployed(ws ids.WorkspaceID, failure string) {
	s.loop.Report(edge{ws: ws, event: wsm.WorkspaceEventDeployed, detail: failure})
}

// Evicted implements wsedges.Observer.
func (s *Service) Evicted(ws ids.WorkspaceID, reason string) {
	s.loop.Report(edge{ws: ws, event: wsm.WorkspaceEventEvicted, detail: reason})
}

// ColdGated implements wsedges.Observer.
func (s *Service) ColdGated(ws ids.WorkspaceID) {
	s.loop.Report(edge{ws: ws, event: wsm.WorkspaceEventColdGated})
}

// Retargeted implements wsedges.Observer: no subscription follows a retarget.
func (s *Service) Retargeted(wsm.ParentChange) {}

// PullRequestOwned implements wsedges.Observer.
func (s *Service) PullRequestOwned(ws ids.WorkspaceID, pr wsm.PullRequestKey) {
	s.loop.Report(edge{ws: ws, event: wsm.WorkspaceEventPullRequest, pr: pr})
}

// Run delivers every reported edge, in order, through PROMPTS until ctx ends,
// then delivers every edge still pending before it returns.
func (s *Service) Run(ctx context.Context, prompts prompthandler.Submitter) {
	s.loop.Run(ctx, func(ctx context.Context, e edge) { s.deliver(ctx, prompts, e) })
}

// deliver tells E to every subscriber of its workspace that asked for it, and
// then, for a landing, compacts the requester that asked for it
// (compactRequester): behind any notice the landing gave it.
//
// A LANDING THE DEPLOY MEDIATOR JUDGES waits for the verdict (awaitsVerdict):
// its parent's one update and the requester's compaction both follow it, so
// the compaction still comes behind the notice. The verdict's own edge (E.judged)
// then tells the parent and compacts.
func (s *Service) deliver(ctx context.Context, prompts prompthandler.Submitter, e edge) {
	waits := false
	if e.event == wsm.WorkspaceEventLanded && !e.judged {
		waits = s.awaitsVerdict(ctx, e)
	}
	s.tell(ctx, prompts, e, waits)
	if (e.event == wsm.WorkspaceEventLanded && !waits) || e.judged {
		s.compactRequester(ctx, prompts, e.ws)
	}
}

// awaitsVerdict reports whether landing edge E waits for its deploy's verdict.
// A landing whose wait cannot be read waits too, recorded at ERROR: the
// verdict covers it if one comes.
func (s *Service) awaitsVerdict(ctx context.Context, e edge) bool {
	log := s.deps.Log.Global()
	fields := edgeFields(e)
	awaits, err := s.deps.Judging.LandingAwaitsJudgment(ctx, e.ws)
	switch {
	case err != nil:
		log.Error(op, "could not read whether the landing awaits its deploy's verdict; its parent is not told and its requester not compacted at the landing, and the verdict tells them if one comes", dlog.WithCause(fields, err))
		return true
	case awaits:
		log.Info(op, "the landing's parent update and requester compaction wait for the deploy mediator's verdict on its deploy", fields)
	}
	return awaits
}

// tell tells E to every subscriber of its workspace that asked for it, except
// a parent's one update when WITHHOLDPARENT: it waits for the verdict.
func (s *Service) tell(ctx context.Context, prompts prompthandler.Submitter, e edge, withholdParent bool) {
	log := s.deps.Log.Global()
	fields := edgeFields(e)
	subs, err := s.deps.Subscribers.WorkspaceSubscribers(ctx, e.ws)
	if err != nil {
		log.Error(op, "could not read the workspace's subscribers; nobody is told of the edge", dlog.WithCause(fields, err))
		return
	}
	var told []wsm.WorkspaceSubscription
	for _, sub := range subs {
		if asked(sub, e, withholdParent) {
			told = append(told, sub)
		}
	}
	if len(told) == 0 {
		return
	}
	status, err := s.deps.Status(ctx, e.ws)
	if err != nil {
		log.Error(op, "could not read the followed workspace's status; its subscribers are not told of the edge", dlog.WithCause(fields, err))
		return
	}
	for _, sub := range told {
		s.notify(ctx, prompts, sub, e, status, fields)
	}
}

// asked reports whether SUB is told edge E.
//
// A PARENT'S ONE UPDATE ABOUT A LANDING THE DEPLOY MEDIATOR JUDGES IS TOLD AT
// THE VERDICT, never at the landing: the deploy may be held and remediated
// (2026-12-01: a parent was told its child landed while the mediator was still
// remediating that deploy). The update stays unspent until then
// (WITHHOLDPARENT), and a verdict edge (E.judged) is told only to a parent
// whose update is. An explicit subscriber hears every landing at once, as it
// asked.
func asked(sub wsm.WorkspaceSubscription, e edge, withholdParent bool) bool {
	switch {
	case e.judged:
		return sub.ParentFollows && sub.Events.Has(wsm.WorkspaceEventLanded)
	case sub.ParentFollows && withholdParent:
		return false
	}
	return sub.Events.Has(e.event)
}

// notify composes and submits one notice of edge E to SUBSCRIBER, saying first
// every change of the subscriber's untold notice it supersedes, and records it
// as the subscriber's untold notice about the workspace.
func (s *Service) notify(ctx context.Context, prompts prompthandler.Submitter, sub wsm.WorkspaceSubscription, e edge, status *agentreplv1.WorkspaceStatus, edgeFields dlog.Context) {
	log := s.deps.Log.Global()
	subscriber := sub.Subscriber
	fields := dlog.Merge(edgeFields, dlog.Context{"subscriber": string(subscriber), "parent_follows": sub.ParentFollows})
	sentences := append(s.carried(ctx, subscriber, e.ws), EventSentence(status.GetName(), e.event, e.pr, e.detail))
	fields["changes"] = len(sentences)
	turn, failure, err := s.submit(ctx, prompts, sub, e, sentences, status)
	if err != nil {
		log.Log(dlog.LevelError, op, failure, dlog.WithCause(fields, err))
	} else {
		log.Info(op, "told a subscriber about the followed workspace's edge", dlog.Merge(fields, dlog.Context{"turn": string(turn)}))
		// A PARENT'S ONE UPDATE IS SPENT ONCE TOLD: it follows nothing of the
		// child after this. A notice that failed is not spent, so the next
		// conclusion is told instead.
		if sub.ParentFollows {
			if err := s.deps.Subscribers.MarkParentUpdated(ctx, e.ws, s.deps.Now()); err != nil {
				log.Error(op, "the parent was told its child's one update but it could not be recorded as spent; the child's next conclusion is told too", dlog.WithCause(fields, err))
			}
		}
	}
	untold := wsm.UntoldWorkspaceNotice{Subscriber: subscriber, Followed: e.ws, Turn: turn, Sentences: sentences}
	if err := s.deps.Untold.RecordUntoldWorkspaceNotice(ctx, untold); err != nil {
		log.Error(op, "could not record the subscriber's untold notice; the next notice cannot supersede it", dlog.WithCause(fields, err))
	}
}

// submit composes the notice of SENTENCES, the latest being E's, about the
// workspace standing STATUS, and submits it to SUBSCRIBER, answering the turn
// it was submitted as, or the record a failure is written with and why.
func (s *Service) submit(ctx context.Context, prompts prompthandler.Submitter, sub wsm.WorkspaceSubscription, e edge, sentences []string, status *agentreplv1.WorkspaceStatus) (ids.TurnID, logsite.Message, error) {
	brief, values := BriefNotice, NoticeValues(e.event, e.detail, sentences, status, sub.ParentFollows)
	if sub.ParentFollows && e.event == wsm.WorkspaceEventLanded {
		brief, values = BriefChildLanded, map[string]string{"child": status.GetName()}
	}
	turn, err := briefprompt.Composer{Briefs: s.deps.Briefs, MintKey: s.deps.MintKey, Meter: s.deps.Notices}.
		Submit(ctx, prompts, sub.Subscriber, brief, values, "workspace-notice", Origin)
	switch briefprompt.StepOf(err) {
	case briefprompt.StepCompose:
		return "", logsite.Msg("could not compose a workspace notice; the subscriber is not told of the edge"), err
	case briefprompt.StepMint:
		return "", logsite.Msg("could not mint a workspace notice's idempotency key; the subscriber is not told"), err
	case briefprompt.StepSubmit:
		return "", logsite.Msg("could not submit a workspace notice to its subscriber"), err
	}
	return turn, logsite.Message{}, nil
}

// carried answers the sentences SUBSCRIBER's untold notice about FOLLOWED said
// that the next notice must say again (untoldnotice.Carried). A notice that
// could not be read stands and is told, so nothing it said is carried.
func (s *Service) carried(ctx context.Context, subscriber, followed ids.WorkspaceID) []string {
	log := s.deps.Log.Global()
	fields := dlog.Context{"subscriber": string(subscriber), "workspace": string(followed)}
	prev, found, err := s.deps.Untold.UntoldWorkspaceNotice(ctx, subscriber, followed)
	if err != nil {
		log.Error(op, "could not read the subscriber's untold notice; the next one says only the new change", dlog.WithCause(fields, err))
		return nil
	}
	return untoldnotice.Carried(ctx, s.deps.Holds, log, op, subscriber, untoldnotice.Notice{Turn: prev.Turn, Sentences: prev.Sentences}, found, fields)
}

// NoticeValues are the brief's placeholders for a notice of SENTENCES, oldest
// first, the last being EVENT's, about the workspace standing STATUS.
//
// A PARENT IS TOLD AS THE PARENT (PARENTFOLLOWS): it follows its child without
// subscribing, coordinates the child's work, and cannot unsubscribe from it --
// the notices end when the child closes or stops being its child.
func NoticeValues(event wsm.WorkspaceEvent, detail string, sentences []string, status *agentreplv1.WorkspaceStatus, parentFollows bool) map[string]string {
	name := status.GetName()
	why := "A workspace you subscribed to changed."
	stop := "Act on it only as far as the work you subscribed for calls for, and otherwise carry on with whatever you were doing. To stop these notices, unsubscribe through `agent-repld workspace unsubscribe`."
	if parentFollows {
		why = "This is your child workspace `" + name + "`'s one update to you, its conclusion; its later turns, questions and answers are not reported to you."
		stop = "Act on the conclusion as your own work calls for, and otherwise carry on with whatever you were doing. Only if you drive the child's work turn by turn, follow it continually with `agent-repld workspace subscribe " + name + " -events turn_ended,needs_input`."
	}
	return map[string]string{
		"label":  "workspace `" + name + "`: " + labelWords(event, detail),
		"why":    why,
		"event":  untoldnotice.Sentences(sentences),
		"status": StatusWords(status),
		"stop":   stop,
	}
}

// labelWords is the notice's headline words for EVENT: its name, except that a
// close says how it ended (closed, killed or nuked) and a deploy says whether
// it failed.
func labelWords(event wsm.WorkspaceEvent, detail string) string {
	switch {
	case event == wsm.WorkspaceEventClosed:
		return detail
	case event == wsm.WorkspaceEventDeployed && detail != "":
		return "deploy failed"
	}
	return strings.ReplaceAll(event.String(), "_", " ")
}

// EventSentence states EVENT of the workspace named NAME as a sentence that
// stands alone in a list of changes. PR is the pull request a
// WorkspaceEventPullRequest names, and zero for every other event. DETAIL is
// what the event says beyond its kind: how a close ended (closed, killed or
// nuked), why a merge was evicted, and why a deploy failed (empty for a build
// that is running); it is empty for every other event.
//
// A PULL REQUEST IS TOLD WITH HOW TO FOLLOW IT. The follower is usually in
// another repository, waiting on the followed workspace's change to merge
// there, and this sentence is the first it hears of the pull request.
func EventSentence(name string, event wsm.WorkspaceEvent, pr wsm.PullRequestKey, detail string) string {
	if (event == wsm.WorkspaceEventPullRequest) != pr.Valid() {
		panic(fmt.Sprintf("workspacesubs: event %s told with pull request %q", event, pr))
	}
	carriesDetail := event == wsm.WorkspaceEventClosed || event == wsm.WorkspaceEventEvicted || event == wsm.WorkspaceEventDeployed
	if !carriesDetail && detail != "" {
		panic(fmt.Sprintf("workspacesubs: event %s told with detail %q", event, detail))
	}
	if (event == wsm.WorkspaceEventClosed || event == wsm.WorkspaceEventEvicted) && detail == "" {
		panic(fmt.Sprintf("workspacesubs: event %s told with no detail", event))
	}
	subject := "`" + name + "` "
	switch event {
	case wsm.WorkspaceEventTurnStarted:
		return subject + "started a turn."
	case wsm.WorkspaceEventTurnEnded:
		return subject + "ended a turn."
	case wsm.WorkspaceEventNeedsInput:
		return subject + "is waiting on the user: a question or a permission is open."
	case wsm.WorkspaceEventLanded:
		return subject + "landed its branch."
	case wsm.WorkspaceEventClosed:
		switch detail {
		case wsm.HowClosed.String():
			return subject + "closed."
		case wsm.HowKilled.String():
			return subject + "was killed: its session was force-stopped, and its worktree, branch and records are kept."
		case wsm.HowNuked.String():
			return subject + "was nuked: its worktree, branch and record are destroyed, so it can no longer be read."
		}
		panic(fmt.Sprintf("workspacesubs: a close told with how %q", detail))
	case wsm.WorkspaceEventDeployed:
		if detail != "" {
			return subject + "landed, but its deploy failed (" + detail + "): master holds the change and the running build does not carry it."
		}
		return subject + "deployed: the running build carries its landing."
	case wsm.WorkspaceEventEvicted:
		return subject + "had its merge leave the queue without landing (" + detail + ")."
	case wsm.WorkspaceEventColdGated:
		return subject + "parked at its cold gate: nothing runs there until the gate is answered."
	case wsm.WorkspaceEventPullRequest:
		url := ghrefs.URLOf(pr)
		return subject + "owns pull request " + url + "; to be told when it merges, follow it with `agent-repld workspace pr-subscribe here -pr " + url + "`."
	}
	panic(fmt.Sprintf("workspacesubs: undeclared event %d", int(event)))
}

// StatusWords states a workspace's status in plain words, the sentence a
// notice carries.
func StatusWords(status *agentreplv1.WorkspaceStatus) string {
	var b strings.Builder
	b.WriteString(fmt.Sprintf("Its status now: `%s`, on branch `%s`, ", status.GetName(), status.GetBranch()))
	if into := status.GetMergeTarget().GetWorkspace(); into != nil {
		b.WriteString(fmt.Sprintf("lands into the workspace at `%s`", into.GetWorkspace().GetDir()))
	} else {
		b.WriteString("lands on the primary branch")
	}
	b.WriteString("; ")
	if status.GetStanding().GetClosed() != nil {
		b.WriteString("closed")
	} else {
		b.WriteString("open, " + activityWords(status.GetStanding().GetOpen().GetActivity()))
	}
	if status.GetBacklogged() {
		b.WriteString(", backlogged")
	}
	b.WriteString(".")
	return b.String()
}

func activityWords(a *agentreplv1.WorkspaceStatusActivity) string {
	switch arm := a.GetActivity().(type) {
	case *agentreplv1.WorkspaceStatusActivity_Starting:
		return "starting"
	case *agentreplv1.WorkspaceStatusActivity_Idle:
		return "idle"
	case *agentreplv1.WorkspaceStatusActivity_TurnRunning:
		return "running a turn"
	case *agentreplv1.WorkspaceStatusActivity_NeedsInput:
		if arm.NeedsInput.GetPermission() != nil {
			return "waiting on the user's permission"
		}
		return "waiting on the user's answer to a question"
	case *agentreplv1.WorkspaceStatusActivity_Merging:
		return "merging"
	case *agentreplv1.WorkspaceStatusActivity_ColdGate:
		return "parked at its cold gate"
	case *agentreplv1.WorkspaceStatusActivity_Fault:
		return "faulted (" + arm.Fault.GetDescription() + ")"
	}
	panic(fmt.Sprintf("workspacesubs: undeclared activity %T", a.GetActivity()))
}

func edgeFields(e edge) dlog.Context {
	fields := dlog.Context{"workspace": string(e.ws), "event": e.event.String()}
	if e.pr.Valid() {
		fields["pull_request"] = e.pr.String()
	}
	if e.detail != "" {
		fields["detail"] = e.detail
	}
	return fields
}

// EventProto is E's contract spelling (agentrepl.v1.WorkspaceNoticeEvent).
// An event with none is a store event added without its contract arm, and
// fails hard.
func EventProto(e wsm.WorkspaceEvent) agentreplv1.WorkspaceNoticeEvent {
	switch e {
	case wsm.WorkspaceEventTurnStarted:
		return agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_TURN_STARTED
	case wsm.WorkspaceEventTurnEnded:
		return agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_TURN_ENDED
	case wsm.WorkspaceEventNeedsInput:
		return agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_NEEDS_INPUT
	case wsm.WorkspaceEventLanded:
		return agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_LANDED
	case wsm.WorkspaceEventClosed:
		return agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_CLOSED
	case wsm.WorkspaceEventPullRequest:
		return agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_PULL_REQUEST
	case wsm.WorkspaceEventDeployed:
		return agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_DEPLOYED
	case wsm.WorkspaceEventEvicted:
		return agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_EVICTED
	case wsm.WorkspaceEventColdGated:
		return agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_COLD_GATED
	}
	panic(fmt.Sprintf("workspacesubs: event %d has no contract spelling", int(e)))
}

// EventsOf reads a subscription's contract events as the store's. A request
// naming none holds the LIFECYCLE bundle, and a bundle named is expanded into
// its events. A request's validation refused an unspecified or undeclared
// one, so an event with no store event is a contract arm added without its
// mapping, and fails hard.
func EventsOf(events []agentreplv1.WorkspaceNoticeEvent) wsm.WorkspaceEvents {
	if len(events) == 0 {
		return wsm.LifecycleWorkspaceEvents()
	}
	set := wsm.WorkspaceEvents(0)
	var out []wsm.WorkspaceEvent
	for _, e := range events {
		if e == agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_LIFECYCLE {
			set |= wsm.LifecycleWorkspaceEvents()
			continue
		}
		stored, ok := storeEvents[e]
		if !ok {
			panic(fmt.Sprintf("workspacesubs: workspace notice event %s has no store event", e))
		}
		out = append(out, stored)
	}
	return set | wsm.NewWorkspaceEvents(out...)
}

// storeEvents is EventProto inverted, so the two spellings have one mapping.
var storeEvents = func() map[agentreplv1.WorkspaceNoticeEvent]wsm.WorkspaceEvent {
	out := map[agentreplv1.WorkspaceNoticeEvent]wsm.WorkspaceEvent{}
	for _, e := range wsm.AllWorkspaceEvents().Members() {
		out[EventProto(e)] = e
	}
	return out
}()

// compactRequester sends the requester of landed workspace WS its /compact
// when WS's creator asked for it (wsm.LandingEffects.CompactRequester),
// through the one compaction path (prompthandler.SubmitCompaction): deferred
// behind the landing notice's turn. Every failure
// is recorded here and ends the compaction; the landing stands.
func (s *Service) compactRequester(ctx context.Context, prompts prompthandler.Submitter, ws ids.WorkspaceID) {
	log := s.deps.Log.Global()
	fields := dlog.Context{"workspace": string(ws)}
	record, err := s.deps.Records.Workspace(ctx, ws)
	if err != nil {
		log.Error(op, "could not read the landed workspace's record; a compaction its requester asked for is not sent", dlog.WithCause(fields, err))
		return
	}
	if record.Effects == nil || !record.Effects.CompactRequester {
		return
	}
	// THE CREATE REFUSES A COMPACTION WITH NO WORKSPACE TO COMPACT
	// (server.validateCreateWorkspaceRequest), so a landed one-shot asking
	// for one with no requester is a defect in what recorded it.
	if record.RequestedBy == nil {
		log.Error(op, "a landed one-shot asks to compact its requester but records none", fields)
		panic(fmt.Sprintf("workspacesubs: %s asks to compact a requester it does not record", ws))
	}
	fields["requester"] = string(*record.RequestedBy)
	outcome, err := prompthandler.SubmitCompaction(ctx, prompts, *record.RequestedBy, "",
		conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_COMPACT_AFTER, s.deps.MintKey, "compact-requester")
	if errors.Is(err, prompthandler.ErrCompactionKey) {
		log.Error(op, "could not mint the idempotency key of a landed one-shot's compaction; its requester is not compacted", dlog.WithCause(fields, err))
		return
	}
	if err != nil {
		log.Error(op, "could not submit the compaction a landed one-shot asked for; its requester is not compacted", dlog.WithCause(fields, err))
		return
	}
	fields["turn"] = string(outcome.Turn)
	log.Info(op, "submitted the compaction a landed one-shot asked for to its requester", fields)
}
