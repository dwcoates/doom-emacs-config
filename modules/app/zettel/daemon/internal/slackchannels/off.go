package slackchannels

import zettelv1 "zettel/proto/zettel/v1"

// Off is the channels of a daemon whose Slack features are off
// (features.Set.Slack): nothing is read through gns, the composer is told
// the features are off, and no `#<channel-name>` is linked.
type Off struct{}

// Response answers that the Slack features are off.
func (Off) Response() *zettelv1.ListSlackChannelsResponse {
	return &zettelv1.ListSlackChannelsResponse{Result: &zettelv1.ListSlackChannelsResponse_Success{
		Success: &zettelv1.ListSlackChannelsSuccess{Listing: &zettelv1.ListSlackChannelsSuccess_Off{
			Off: &zettelv1.ListSlackChannelsOff{},
		}},
	}}
}

// ChannelIDs answers no channels, so no `#<channel-name>` is linked.
func (Off) ChannelIDs() map[string]string { return nil }
