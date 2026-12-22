package server

import (
	"context"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	zettelv1 "zettel/proto/zettel/v1"
)

// TestListSlackChannelsAnswersTheDirectorysResponse pins that the rpc answers
// exactly what the daemon's channel directory answers, in every arm.
func TestListSlackChannelsAnswersTheDirectorysResponse(t *testing.T) {
	cases := []struct {
		name     string
		response *zettelv1.ListSlackChannelsResponse
	}{
		{"listed", &zettelv1.ListSlackChannelsResponse{Result: &zettelv1.ListSlackChannelsResponse_Success{
			Success: &zettelv1.ListSlackChannelsSuccess{Listing: &zettelv1.ListSlackChannelsSuccess_Listed{
				Listed: &zettelv1.ListSlackChannelsListed{Channels: []*zettelv1.SlackChannel{{Id: "C1", Name: "general"}}},
			}},
		}}},
		{"pending", &zettelv1.ListSlackChannelsResponse{Result: &zettelv1.ListSlackChannelsResponse_Success{
			Success: &zettelv1.ListSlackChannelsSuccess{Listing: &zettelv1.ListSlackChannelsSuccess_Pending{
				Pending: &zettelv1.ListSlackChannelsPending{},
			}},
		}}},
		{"read_failed", &zettelv1.ListSlackChannelsResponse{Result: &zettelv1.ListSlackChannelsResponse_Error{
			Error: &zettelv1.ListSlackChannelsError{Cause: &zettelv1.ListSlackChannelsError_ReadFailed{
				ReadFailed: &zettelv1.ListSlackChannelsReadFailed{Detail: "gns exited 1"},
			}},
		}}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.SlackChannels.response = tc.response

			// Act.
			resp, err := h.Client.ListSlackChannels(context.Background(), connect.NewRequest(&zettelv1.ListSlackChannelsRequest{}))

			// Assert.
			if err != nil {
				t.Fatalf("ListSlackChannels: %v", err)
			}
			if !proto.Equal(resp.Msg, tc.response) {
				t.Fatalf("response = %v, want %v", resp.Msg, tc.response)
			}
		})
	}
}
