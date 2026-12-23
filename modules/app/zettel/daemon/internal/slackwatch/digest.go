package slackwatch

import (
	"context"
	"errors"
	"fmt"
	"strings"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/untoldnotice"
	"zettel/daemon/internal/watcherhost"
	"zettel/daemon/internal/watcherstore"
)

// The batching periods. A thread's pending messages are told as one digest
// once the thread has been quiet for the quiet period (the short one when any
// pending message is urgent), and never later than MaxWait after the oldest
// pending message was read, however busy the thread stays. They are design
// choices, not bounds on an operation: HighQuiet coalesces a burst of urgent
// messages without holding them back, LowQuiet lets a conversation finish a
// few messages before the workspace is told, and MaxWait keeps a thread that
// never falls quiet from never being told.
const (
	HighQuiet = 5 * time.Second
	LowQuiet  = 45 * time.Second
	MaxWait   = 3 * time.Minute
)

// The briefs a digest is composed from (prompts/).
const (
	BriefNotice             = "slack-thread-notice"
	BriefContractListen     = "slack-thread-contract-listen"
	BriefContractAutonomous = "slack-thread-contract-autonomous"
)

// DueAt answers when a digest of PENDING is owed. PENDING is never empty.
func DueAt(pending []watcherstore.SlackThreadMessage) time.Time {
	if len(pending) == 0 {
		panic("slackwatch: a digest of no pending message")
	}
	first, last, quiet := pending[0].ReceivedAt, pending[0].ReceivedAt, LowQuiet
	for _, m := range pending {
		if m.ReceivedAt.Before(first) {
			first = m.ReceivedAt
		}
		if m.ReceivedAt.After(last) {
			last = m.ReceivedAt
		}
		if m.Urgent {
			quiet = HighQuiet
		}
	}
	if cap := first.Add(MaxWait); cap.Before(last.Add(quiet)) {
		return cap
	}
	return last.Add(quiet)
}

// renderMessage is one message as a digest lists it.
func renderMessage(m watcherstore.SlackThreadMessage) string {
	return fmt.Sprintf("- %s (ts %s): %s", m.Author, m.TS, strings.TrimSpace(m.Text))
}

// renderAll is MSGS as a digest lists them, one line each, oldest first.
func renderAll(msgs []watcherstore.SlackThreadMessage) []string {
	out := make([]string, len(msgs))
	for i, m := range msgs {
		out[i] = renderMessage(m)
	}
	return out
}

// deliver tells KEY's pending messages as one digest, carrying the last
// digest's when it was superseded before it was told, and answers whether
// nothing is left owed by a failure.
func (w *Watcher) deliver(ctx context.Context, key subKey) bool {
	fields := key.fields()
	sub, ok, err := w.lookup(ctx, key)
	if err != nil {
		w.deps.Log.Error(opNotice, "could not read the subscription; its digest is told later", dlog.WithCause(fields, err))
		return false
	}
	if !ok {
		w.deps.Log.Debug(opNotice, "the subscription ended before its digest was told", fields)
		return true
	}
	pending, err := w.deps.Store.SlackThreadPending(ctx, key.ws, key.thread)
	if err != nil {
		w.deps.Log.Error(opNotice, "could not read the pending messages; the digest is told later", dlog.WithCause(fields, err))
		return false
	}
	if len(pending) == 0 {
		return true
	}
	prev := untoldnotice.Notice{Turn: ids.TurnID(sub.UntoldTurn), Sentences: renderAll(sub.UntoldMessages)}
	var messages []watcherstore.SlackThreadMessage
	if untoldnotice.Carried(ctx, watcherhost.Holds{Host: w.deps.Host}, w.deps.Log, opNotice, key.ws, prev, sub.UntoldTurn != "" || len(sub.UntoldMessages) > 0, fields) != nil {
		messages = append(messages, sub.UntoldMessages...)
	}
	carried := len(messages)
	messages = append(messages, pending...)
	took := make([]string, len(pending))
	urgent := false
	for i, m := range pending {
		took[i] = m.TS
		urgent = urgent || m.Urgent
	}
	fields = dlog.Merge(fields, dlog.Context{"messages": len(messages), "carried": carried, "urgent": urgent})
	turn, err := w.submit(ctx, sub, messages, urgent, fields)
	if errors.Is(err, watcherhost.ErrWorkspaceGone) {
		// THE SUBSCRIBER CLOSED: its close ended the subscription, and the
		// sweep deletes the pending messages with it.
		w.deps.Log.Info(opNotice, "the subscriber closed before its digest was told; the digest is dropped", dlog.WithCause(fields, err))
		return true
	}
	if err != nil {
		// What the superseded digest said is kept to be said again; the
		// pending messages stay pending for the next attempt.
		if carried > 0 {
			if rerr := w.deps.Store.RecordSlackThreadDigest(ctx, watcherstore.SlackThreadDigest{Subscriber: key.ws, Thread: key.thread, Messages: messages[:carried]}); rerr != nil {
				w.deps.Log.Error(opNotice, "could not keep the superseded digest's messages; they are not said again", dlog.WithCause(fields, rerr))
			}
		}
		return false
	}
	if err := w.deps.Store.RecordSlackThreadDigest(ctx, watcherstore.SlackThreadDigest{Subscriber: key.ws, Thread: key.thread, Turn: string(turn), Messages: messages, Took: took}); err != nil {
		w.deps.Log.Error(opNotice, "could not record the told digest; its messages may be told again", dlog.WithCause(fields, err))
		return true
	}
	w.deps.Log.Info(opNotice, "told the subscriber its thread's new messages", dlog.Merge(fields, dlog.Context{"turn": string(turn)}))
	return true
}

// submit composes and submits one digest, answering its turn. A failure is
// recorded here, naming the step that failed, under FIELDS.
//
// ITS REQUEST ID IS WHAT IT SAYS: the subscriber, the thread, the digest it
// supersedes and every message it lists. A digest submitted again after a
// restart, before it was recorded, carries the same id, so the daemon answers
// the turn it already queued and tells it once.
func (w *Watcher) submit(ctx context.Context, sub watcherstore.SlackThreadSubscription, messages []watcherstore.SlackThreadMessage, urgent bool, fields dlog.Context) (ids.TurnID, error) {
	contractBrief := BriefContractAutonomous
	if sub.Mode == watcherstore.SlackThreadModeListen {
		contractBrief = BriefContractListen
	}
	contract, err := w.deps.Briefs(contractBrief, map[string]string{"thread": sub.URL})
	if err != nil {
		w.deps.Log.Error(opNotice, "could not compose the mode's contract for a Slack digest; it is told later", dlog.WithCause(fields, err))
		return "", err
	}
	said := make([]string, len(messages))
	for i, m := range messages {
		said[i] = m.TS
	}
	turn, err := watcherhost.Composer{Briefs: w.deps.Briefs, Host: w.deps.Host}.Submit(ctx, watcherhost.Notice{
		Workspace: sub.Subscriber,
		Brief:     BriefNotice,
		Values: map[string]string{
			"thread":   sub.URL,
			"mode":     string(sub.Mode),
			"contract": contract,
			"messages": strings.Join(renderAll(messages), "\n"),
		},
		Kind:    watcherhost.KindSlackThread,
		Urgent:  urgent,
		Request: watcherhost.RequestID("slack-digest", string(sub.Subscriber), sub.Thread.String(), sub.UntoldTurn, watcherhost.Joined(said)),
	})
	switch watcherhost.StepOf(err) {
	case watcherhost.StepCompose:
		w.deps.Log.Error(opNotice, "could not compose a Slack digest; it is told later", dlog.WithCause(fields, err))
		return "", err
	case watcherhost.StepSubmit:
		w.deps.Log.Error(opNotice, "could not submit a Slack digest to its subscriber; it is told later", dlog.WithCause(fields, err))
		return "", err
	}
	return turn, err
}
