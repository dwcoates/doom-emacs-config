package slackchannels

import agentreplv1 "agentrepl/proto/agentrepl/v1"

// Off is the channels of a daemon whose Slack features are off
// (features.Set.Slack): nothing is read through gns, the composer is told
// the features are off, and no `#<channel-name>` is linked.
type Off struct{}

// Response answers that the Slack features are off.
func (Off) Response() *agentreplv1.ListSlackChannelsResponse {
	return &agentreplv1.ListSlackChannelsResponse{Result: &agentreplv1.ListSlackChannelsResponse_Success{
		Success: &agentreplv1.ListSlackChannelsSuccess{Listing: &agentreplv1.ListSlackChannelsSuccess_Off{
			Off: &agentreplv1.ListSlackChannelsOff{},
		}},
	}}
}

// ChannelIDs answers no channels, so no `#<channel-name>` is linked.
func (Off) ChannelIDs() map[string]string { return nil }
