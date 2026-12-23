package slackwatch

import (
	"context"
	"errors"

	"zettel/daemon/internal/features"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/watcherstore"
)

// ErrOff is every Slack verb of a Watcher whose Slack features are off. The
// daemon refuses each verb first (its slack_off refusal), so one reaches here
// only across a deploy that turned the features off.
var ErrOff = errors.New("slackwatch: the Slack features are off: " + features.EnvSlack + " is not on")

// Off is the Slack watcher of a Watcher whose Slack features are off
// (features.Set.Slack): no thread is followed, no reaction is polled, and gns
// is never run. Every verb answers ErrOff.
type Off struct{}

// Subscribe answers ErrOff.
func (Off) Subscribe(context.Context, Workspace, string, watcherstore.SlackThreadMode, watcherstore.SlackThreadOrigin) (watcherstore.SlackThreadSubscription, bool, error) {
	return watcherstore.SlackThreadSubscription{}, false, ErrOff
}

// Unsubscribe answers ErrOff.
func (Off) Unsubscribe(context.Context, Workspace, string) (bool, bool, error) {
	return false, false, ErrOff
}

// SetMode answers ErrOff.
func (Off) SetMode(context.Context, Workspace, string, watcherstore.SlackThreadMode) (watcherstore.SlackThreadSubscription, error) {
	return watcherstore.SlackThreadSubscription{}, ErrOff
}

// Post answers ErrOff.
func (Off) Post(context.Context, Workspace, string, string, bool) (string, Posts, error) {
	return "", Posts{}, ErrOff
}

// Read answers ErrOff.
func (Off) Read(context.Context, ids.WorkspaceID, string, int) (watcherstore.SlackThreadKey, []Message, error) {
	return watcherstore.SlackThreadKey{}, nil, ErrOff
}

// Status answers ErrOff.
func (Off) Status(context.Context) (Login, []watcherstore.SlackThreadSubscription, watcherstore.SlackReactionSettings, PollState, error) {
	return Login{}, nil, watcherstore.SlackReactionSettings{}, PollState{}, ErrOff
}

// Run waits out CTX: nothing is followed.
func (Off) Run(ctx context.Context) {
	<-ctx.Done()
}
