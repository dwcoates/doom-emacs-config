package server

import (
	"context"
	"runtime"
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	workspacev1 "agentrepl/proto/workspace/v1"
)

// slackGap is a feature the report tests send.
func slackGap() *agentreplv1.UnconfiguredFeature {
	return &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_SlackTeam{
		SlackTeam: &agentreplv1.UnconfiguredSlackTeam{Subdomain: "acme"},
	}}
}

func TestReportUnconfiguredFeatureHandsTheMeetingToTheMonitor(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := h.Client.ReportUnconfiguredFeature(context.Background(),
		connect.NewRequest(&agentreplv1.ReportUnconfiguredFeatureRequest{Workspace: ref(), Feature: slackGap()}))

	// Assert
	if err != nil {
		t.Fatalf("ReportUnconfiguredFeature: %v", err)
	}
	if resp.Msg.GetSuccess() == nil {
		t.Fatalf("result = %v, want success", resp.Msg.GetResult())
	}
	gaps := h.Configuration.gaps()
	if len(gaps) != 1 || gaps[0].ws != testWorkspaceID || gaps[0].feature.GetSlackTeam().GetSubdomain() != "acme" {
		t.Fatalf("reported %+v, want the one meeting", gaps)
	}
}

func TestReportUnconfiguredFeatureRefusesAnUnknownWorkspace(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	resp, err := h.Client.ReportUnconfiguredFeature(context.Background(),
		connect.NewRequest(&agentreplv1.ReportUnconfiguredFeatureRequest{Workspace: &workspacev1.WorkspaceRef{Id: "ws-nope"}, Feature: slackGap()}))

	// Assert
	if err != nil {
		t.Fatalf("ReportUnconfiguredFeature: %v", err)
	}
	if resp.Msg.GetError().GetUnknownWorkspace() == nil {
		t.Fatalf("result = %v, want unknown_workspace", resp.Msg.GetResult())
	}
	if gaps := h.Configuration.gaps(); len(gaps) != 0 {
		t.Fatalf("reported %+v, want none", gaps)
	}
}

func TestReportUnconfiguredFeatureRefusesAMalformedRequest(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.ReportUnconfiguredFeatureRequest
	}{
		{name: "no workspace", req: &agentreplv1.ReportUnconfiguredFeatureRequest{Feature: slackGap()}},
		{name: "no feature", req: &agentreplv1.ReportUnconfiguredFeatureRequest{Workspace: ref()}},
		{name: "a feature with no arm", req: &agentreplv1.ReportUnconfiguredFeatureRequest{Workspace: ref(), Feature: &agentreplv1.UnconfiguredFeature{}}},
		{name: "a feature missing its detail", req: &agentreplv1.ReportUnconfiguredFeatureRequest{Workspace: ref(),
			Feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_SlackTeam{SlackTeam: &agentreplv1.UnconfiguredSlackTeam{}}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := h.Client.ReportUnconfiguredFeature(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if got := connectCode(t, err); got != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", got)
			}
			if gaps := h.Configuration.gaps(); len(gaps) != 0 {
				t.Fatalf("reported %+v, want none", gaps)
			}
		})
	}
}

func TestPersistentWifiGaps(t *testing.T) {
	refused := &agentreplv1.UpdatePersistentWifiModeResponse{Result: &agentreplv1.UpdatePersistentWifiModeResponse_Error{
		Error: &agentreplv1.UpdatePersistentWifiModeError{Cause: &agentreplv1.UpdatePersistentWifiModeError_PowerSettingsRefused{
			PowerSettingsRefused: &agentreplv1.UpdatePersistentWifiModePowerSettingsRefused{Detail: "sudo: a password is required"},
		}},
	}}
	unkept := &agentreplv1.UpdatePersistentWifiModeResponse{Result: &agentreplv1.UpdatePersistentWifiModeResponse_Error{
		Error: &agentreplv1.UpdatePersistentWifiModeError{Cause: &agentreplv1.UpdatePersistentWifiModeError_ChoiceUnkept{
			ChoiceUnkept: &agentreplv1.UpdatePersistentWifiModeChoiceUnkept{Detail: "read-only"},
		}},
	}}
	tests := []struct {
		name string
		resp *agentreplv1.UpdatePersistentWifiModeResponse
		goos string
		want []string
	}{
		{name: "the pmset grant refused on macOS", resp: refused, goos: "darwin", want: []string{"pmset_sudo_grant"}},
		{name: "a power refusal on linux is no pmset grant", resp: refused, goos: "linux"},
		{name: "an unkept choice is no gap", resp: unkept, goos: "darwin"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := persistentWifiGaps(tt.resp, tt.goos)

			// Assert
			var keys []string
			for _, g := range got {
				keys = append(keys, featureKey(g))
			}
			if len(keys) != len(tt.want) || (len(keys) == 1 && keys[0] != tt.want[0]) {
				t.Fatalf("gaps = %v, want %v", keys, tt.want)
			}
		})
	}
}

func TestAPersistentWifiChangeTellsTheWorkspaceThatAskedOfAGap(t *testing.T) {
	// The pmset grant is a macOS gap, so only a darwin daemon reports it.
	wantOnThisHost := 0
	if runtime.GOOS == "darwin" {
		wantOnThisHost = 1
	}
	tests := []struct {
		name  string
		asked *workspacev1.WorkspaceRef
		want  int
	}{
		{name: "a workspace asked", asked: ref(), want: wantOnThisHost},
		{name: "no workspace asked", asked: nil, want: 0},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.PersistentWifi.response = &agentreplv1.UpdatePersistentWifiModeResponse{Result: &agentreplv1.UpdatePersistentWifiModeResponse_Error{
				Error: &agentreplv1.UpdatePersistentWifiModeError{Cause: &agentreplv1.UpdatePersistentWifiModeError_PowerSettingsRefused{
					PowerSettingsRefused: &agentreplv1.UpdatePersistentWifiModePowerSettingsRefused{Detail: "sudo: a password is required"},
				}},
			}}
			req := &agentreplv1.UpdatePersistentWifiModeRequest{
				Action:    &agentreplv1.UpdatePersistentWifiModeRequest_On{On: &agentreplv1.UpdatePersistentWifiModeOn{}},
				AskedFrom: tt.asked,
			}

			// Act
			_, err := h.Client.UpdatePersistentWifiMode(context.Background(), connect.NewRequest(req))

			// Assert
			if err != nil {
				t.Fatalf("UpdatePersistentWifiMode: %v", err)
			}
			gaps := h.Configuration.gaps()
			if len(gaps) != tt.want {
				t.Fatalf("reported %+v, want %d", gaps, tt.want)
			}
			if tt.want == 1 && (gaps[0].ws != testWorkspaceID || gaps[0].feature.GetPmsetSudoGrant() == nil) {
				t.Fatalf("reported %+v, want the pmset gap to the asking workspace", gaps)
			}
		})
	}
}

func TestAPersistentWifiChangeRefusesAMalformedAskingWorkspace(t *testing.T) {
	// Arrange
	h := newHarness(t)
	req := &agentreplv1.UpdatePersistentWifiModeRequest{
		Action:    &agentreplv1.UpdatePersistentWifiModeRequest_On{On: &agentreplv1.UpdatePersistentWifiModeOn{}},
		AskedFrom: &workspacev1.WorkspaceRef{},
	}

	// Act
	_, err := h.Client.UpdatePersistentWifiMode(context.Background(), connect.NewRequest(req))

	// Assert
	if got := connectCode(t, err); got != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", got)
	}
	if len(h.PersistentWifi.requests) != 0 {
		t.Fatal("the controller was handed a request with a malformed asking workspace")
	}
}
