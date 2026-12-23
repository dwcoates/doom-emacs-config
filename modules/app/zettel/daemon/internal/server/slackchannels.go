package server

import (
	"context"

	"connectrpc.com/connect"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/dlog"
)

// SlackChannels answers what the daemon knows of the user's Slack channels,
// starting a read of them when one is due. Implemented by
// slackchannels.Directory, which owns the reads and logs their failures.
type SlackChannels interface {
	Response() *zettelv1.ListSlackChannelsResponse
}

// ListSlackChannels answers the user's Slack channels for the composer's `#`
// completion. The list is the user's, so no workspace is resolved.
func (s *server) ListSlackChannels(
	ctx context.Context,
	req *connect.Request[zettelv1.ListSlackChannelsRequest],
) (*connect.Response[zettelv1.ListSlackChannelsResponse], error) {
	resp := s.deps.SlackChannels.Response()
	branch := "listed"
	switch {
	case resp.GetError() != nil:
		branch = "read_failed"
	case resp.GetSuccess().GetPending() != nil:
		branch = "pending"
	}
	s.log.Debug("daemon.server.list_slack_channels", "answered the Slack channels", dlog.Context{
		"branch":   branch,
		"channels": len(resp.GetSuccess().GetListed().GetChannels()),
	})
	return connect.NewResponse(resp), nil
}
