// Package prompthandler is SubmitPrompt's body: command recognition, the feed
// mirror, and the forward into the queue.
//
// The CLIENT does not recognize slash commands — recognition is the daemon's,
// transparently, and the success oneof is where the answer forks. `/agents`
// and `/help` ARE recognized and never forwarded: they answer as a refusal
// with the add-support offer. See ARCHITECTURE.md's Q1/Q3 rulings.
package prompthandler

import (
	"context"
	"errors"
	"time"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/classifier"
	"agent-repld/internal/dlog"
	"agent-repld/internal/feedid"
	"agent-repld/internal/ids"
	"agent-repld/internal/promptorigin"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/resolve/feed"
	"agent-repld/internal/wsm"
)

// The typed refusals this package answers with.
//
// THE SERVER MAPS THESE ONTO THE LANDED ERROR ARMS, one for one, and this is
// the one place the mapping is written down:
//
//	ErrOriginRequired      → Connect InvalidArgument (a validation failure, never an arm)
//	ErrFeedNotInWorkspace  → SubmitPromptError.feed_not_in_workspace
//	ErrDuplicateSubmission → no landed arm; see daemon/ERROR-ARMS.md
//
// `feed_undecodable` is deliberately NOT produced here: the server decodes a
// FeedId before it reaches this package, so a value that does not decode never
// becomes a handler call.
//
// The queue's own refusals (merging, no_session) travel through unchanged and
// are mapped where promptqueue documents them.
var (
	// ErrOriginRequired is a submission carrying PROMPT_ORIGIN_UNSPECIFIED. It
	// is refused HERE, before anything is minted or mirrored.
	ErrOriginRequired = errors.New("prompthandler: the prompt origin is required")
	// ErrSenderMismatch is a submission whose sender disagrees with its
	// origin: a sender on a prompt no agent sent, or an agent-sent prompt
	// naming none. The rpc's validation refuses both before this, so reaching
	// it is a defect.
	ErrSenderMismatch = promptorigin.ErrSenderMismatch
	// ErrFeedNotInWorkspace is an echoed FeedId belonging to another workspace.
	ErrFeedNotInWorkspace = errors.New("prompthandler: the addressed feed belongs to another workspace")
	// ErrDuplicateSubmission is a retried request whose idempotency key is
	// already claimed. The claim answers with the turn already minted, so the
	// retry is not a second turn.
	ErrDuplicateSubmission = errors.New("prompthandler: that idempotency key already claimed a turn")
)

// WithRedrive marks ctx's submission as a re-drive of an attempt its caller
// already made under the same idempotency key -- the held-prompt ingress's
// resubmission of a prompt a client could not hand to a live daemon. For such
// a submission ErrDuplicateSubmission is the EXPECTED answer when the earlier
// attempt did land, so it is recorded at INFO rather than as the WARN an
// unexplained duplicate is; and a refusal about a standing condition is the
// re-driver's to record, so the queue records it at DEBUG.
//
// It sets the queue's own mark (promptqueue.WithRedrive): the handler and the
// queue read ONE mark, so the two can never disagree about a submission.
func WithRedrive(ctx context.Context) context.Context {
	return promptqueue.WithRedrive(ctx)
}

// isRedrive reports whether ctx carries WithRedrive's mark.
func isRedrive(ctx context.Context) bool {
	return promptqueue.IsRedrive(ctx)
}

// Recognition is what the daemon made of a submission.
type Recognition int

// The recognitions.
const (
	// RecognizedNone is an ordinary prompt: forward it to the queue.
	RecognizedNone Recognition = iota
	// RecognizedPanel is a command the daemon answers itself with a panel.
	RecognizedPanel
	// RecognizedRefused is a command the daemon recognizes and neither answers
	// nor forwards (`/agents`, `/help`, and any unsupported command).
	RecognizedRefused
	// RecognizedAct is a command the daemon carries down the queue's ONE
	// delivery path as a session act (`/clear`, `/compact`, `/model <arg>`).
	//
	// SEAM ADDITION (recorded): the skeleton had three recognitions, but the
	// session-acting commands are neither a panel nor a refusal nor an
	// ordinary prompt, and the two context cuts DO mint a turn while a model
	// change does not. See the report's escalation on the response arm.
	RecognizedAct
	// RecognizedAskAnswer is a plain user send made while an ask stands on the
	// addressed feed: it was delivered as that ask's typed answer and minted
	// no turn (agentrepl.v1.SubmitPromptAskAnswered).
	RecognizedAskAnswer
)

// TypedAnswerOrigins are the send sites whose text can be a TYPED ANSWER to a
// standing ask: the plain sends, whose text is exactly what the person typed.
// Every other origin decorates the text (a metaprompt, a prefix, a postfix) or
// is a program's own submission, and is never taken as an answer.
var TypedAnswerOrigins = map[conversationv1.PromptOrigin]bool{
	conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT:          true,
	conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT_AND_HIDE: true,
	conversationv1.PromptOrigin_PROMPT_ORIGIN_WEBAPP_USER_SENT:   true,
}

// AskAnswerer delivers a typed send to the ask standing on the addressed feed
// (workspace.Verbs.AnswerStandingAsk). It answers false, having done nothing,
// when no ask stands there.
type AskAnswerer interface {
	AnswerStandingAsk(ctx context.Context, ws ids.WorkspaceID, target *feedid.Ref, text string) (bool, error)
}

// Outcome is SubmitPrompt's answer, before it is encoded into the response
// oneof. Exactly one of the shapes is populated.
type Outcome struct {
	// Recognition says which shape this is.
	Recognition Recognition
	// Turn is the minted turn, set when Recognition is RecognizedNone and when
	// a RecognizedAct is a context cut (which the vendor runs as a turn).
	Turn ids.TurnID
	// Panel is the answered panel, set when Recognition is RecognizedPanel. It
	// is ALSO mirrored into the root feed as a non-durable row.
	Panel *agentreplv1.SubmitPromptCommandPanel
	// RefusedCommand is the literal command as typed, set when Recognition is
	// RecognizedRefused. Its refusal card is mirrored into the root feed too.
	RefusedCommand string
	// Act is the session act a RecognizedAct submitted, for the record.
	Act promptqueue.Act
	// Disposition is the queue's answer for a forwarded prompt.
	Disposition promptqueue.Disposition
}

// Submitter is the ONE submission path into a workspace's session, as every
// package that submits on the daemon's own behalf holds it: a detached
// merge's handback, a retarget's notice, a merge queue subscription's notice.
// Each holds this interface rather than declaring its own copy of the
// signature, so no producer can drift from the handler it is handed
// (daemon/submitter_shape_test.go fails on a hand-rolled copy).
type Submitter interface {
	// Submit runs one submission: recognize it, mirror what it produced into
	// the root feed, and forward an ordinary prompt to the queue. origin is
	// REQUIRED — an UNSPECIFIED origin is refused here, before anything is
	// minted or mirrored. sentBy is the workspace whose agent sent the prompt,
	// set exactly when origin is PROMPT_ORIGIN_AGENT_SENT; a submission
	// breaking either half is refused (ErrSenderMismatch). delivery is how the prompt asked to be delivered
	// (agentrepl.v1 SubmitPromptDelivery; wsm.DeliveryOrdinary for an absent
	// field) and is carried to the queue, which stores it on any hold. feed,
	// when set, addresses a subagent bubble's composer; recognition is
	// unchanged either way.
	Submit(ctx context.Context, ws ids.WorkspaceID, said *conversationv1.UserSaid, idempotencyKey string, origin conversationv1.PromptOrigin, sentBy *ids.WorkspaceID, delivery wsm.Delivery, target *feedid.Ref) (Outcome, error)
}

// Handler is SubmitPrompt's body.
type Handler interface {
	Submitter
	// SubmitThreadQuestion runs one submission to a zettel chat thread: exactly
	// Submit, except that an ordinary prompt reaches the queue carrying ASK,
	// where its question was asked from, so the turn it is delivered as records
	// the question whole. A recognized command, panel or act is handled as
	// Submit handles it and carries no ask: it is not a question.
	SubmitThreadQuestion(ctx context.Context, ws ids.WorkspaceID, said *conversationv1.UserSaid, idempotencyKey string, origin conversationv1.PromptOrigin, ask *wsm.ThreadAsk) (Outcome, error)
	// Recognize reports what the daemon makes of a submission's text without
	// acting on it. It is exported so the recognition table has one home and
	// one test surface.
	Recognize(text string) (Recognition, string)
}

// Deps are the handler's collaborators.
type Deps struct {
	// Queue is where an ordinary prompt goes.
	Queue promptqueue.Queue
	// Feed mirrors panels, refusals and accepted prompts.
	Feed feed.Resolver
	// DB claims the client's idempotency key — so a retried request is not a
	// second turn — and resolves the workspace whose log sink the handler
	// writes to.
	DB wsm.DB
	// Asks takes a plain user send as the typed answer to a standing ask
	// before it can become a turn.
	Asks AskAnswerer
	// Summaries answers the note a prompt to a workspace with no summary
	// closes with (wssummary.Keeper).
	Summaries OwedSummaries
	// Placements answers the subsection placement note a prompt-less root's
	// first prompt closes with (workspace.Verbs.TakeOwedPlacementNote).
	Placements OwedPlacements
	// Merge steps a waiting merge off its queue for an imperative prompt and
	// puts it back (merge.Orchestrator).
	Merge StepAsider
	// Production pauses a repository's production checks for the user's
	// prompt to its lead (merge.Orchestrator.PauseProductionForUser).
	Production ProductionPauser
	// Imperative judges whether a prompt to a workspace whose merge waits in
	// line is purely imperative (classifier.ImperativeJudge).
	Imperative classifier.ImperativeJudge
	// PromptsDir is where the briefs are read from: the BriefContextSummary
	// note a prompt opens with is composed from it.
	PromptsDir string
	// Panels resolves a recognized panel command. It is a FUNCTION because the
	// four panels are assembled from facts this package does not own (the
	// session's status, the tracker's checklist, the MCP roster, the context
	// tree), and the server that owns them wires it.
	//
	// SEAM ADDITION (recorded): the skeleton named no panel source, and a
	// panel command cannot be answered without one.
	Panels PanelFunc
	// MintTurn mints the turn the daemon acknowledges with. nil means
	// wsm.NewTurnID.
	MintTurn func() ids.TurnID
	// MovedOn, when set, is told each time the queue ACCEPTED a submission of
	// the workspace's own (a prompt or a session act): the workspace has moved
	// on, which is what retires a concluded merge's standing state
	// (merge.Orchestrator.RetireConcluded). nil tells nobody.
	MovedOn func(ctx context.Context, ws ids.WorkspaceID)
	// Now supplies the instant a user's prompt is stamped at
	// (wsm.AttentionPrompt). nil means time.Now.
	Now func() time.Time
	// Log is the handler's logger.
	Log dlog.Surfaces
}

// StepAsider is the merge queue's step aside for a prompt, seen from the
// handler (merge.Orchestrator).
type StepAsider interface {
	// StandsWaiting reports whether the workspace has an own-branch merge
	// waiting in line.
	StandsWaiting(ctx context.Context, ws ids.WorkspaceID) (bool, error)
	// StepAsideForPrompt takes that merge off its queue, answering whether it
	// did.
	StepAsideForPrompt(ctx context.Context, ws ids.WorkspaceID) (bool, error)
	// RequeueSteppedAside puts a merge that stepped aside back in line,
	// answering whether it did.
	RequeueSteppedAside(ctx context.Context, ws ids.WorkspaceID) (bool, error)
}

// ProductionPauser is the production checks' pause for the user, seen from
// the handler (merge.Orchestrator).
type ProductionPauser interface {
	// PauseProductionForUser pauses the production checks and the
	// auto-compaction of the repository WS leads, for the user's prompt to
	// it, answering checks already paused or off, and a workspace that leads
	// no repository, as done.
	PauseProductionForUser(ctx context.Context, ws ids.WorkspaceID) error
	// ProductionPauseOfLead answers the pause of the repository WS leads,
	// its queue key, and whether WS leads its repository.
	ProductionPauseOfLead(ctx context.Context, ws ids.WorkspaceID) (wsm.ProductionPause, wsm.RepoKey, bool, error)
}

// OwedPlacements is the workspace verbs' owed placement note, seen from the
// handler.
type OwedPlacements interface {
	// TakeOwedPlacementNote answers the meta-wrapped note asking the
	// workspace's agent to file itself into a subsection, false when none is
	// owed, and RESTORE, which owes it again for a prompt the queue refused.
	TakeOwedPlacementNote(ctx context.Context, ws ids.WorkspaceID) (note string, owed bool, restore func(), err error)
}

// OwedSummaries is the workspace summaries' keeper, seen from the handler.
type OwedSummaries interface {
	// OwedNote answers the meta-wrapped note asking the workspace's agent for
	// a summary, and false while one stands.
	OwedNote(ctx context.Context, ws ids.WorkspaceID) (string, bool, error)
}

// PanelFunc resolves one recognized panel command for a workspace.
type PanelFunc func(ctx context.Context, ws ids.WorkspaceID, command conversationv1.SessionCommand) (*agentreplv1.SubmitPromptCommandPanel, error)

// New builds the handler.
func New(deps Deps) (Handler, error) {
	return newHandler(deps)
}
