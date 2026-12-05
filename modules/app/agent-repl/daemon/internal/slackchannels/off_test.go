package slackchannels

import "testing"

func TestOffAnswersTheSlackFeaturesOff(t *testing.T) {
	// Act
	got := Off{}.Response()

	// Assert
	if got.GetSuccess().GetOff() == nil {
		t.Fatalf("Response = %v, want the off arm", got)
	}
}

func TestOffLinksNoChannel(t *testing.T) {
	// Act
	got := Off{}.ChannelIDs()

	// Assert
	if len(got) != 0 {
		t.Fatalf("ChannelIDs = %v, want none", got)
	}
}
