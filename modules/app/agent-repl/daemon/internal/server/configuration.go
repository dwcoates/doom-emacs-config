package server

import (
	"context"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/configmonitor"
	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// ConfigurationMonitor is the server's view of the Configuration Monitor
// (configmonitor.Monitor): every workspace's meeting with an unconfigured
// feature is reported to it, and it tells the workspace once.
type ConfigurationMonitor interface {
	Report(ws ids.WorkspaceID, feature *agentreplv1.UnconfiguredFeature)
}

// opReportUnconfigured is the operation a reported meeting is recorded under.
const opReportUnconfigured = "daemon.server.report_unconfigured_feature"

// ReportUnconfiguredFeature accepts another system's report that a workspace
// met a feature the user has not configured, and hands it to the
// Configuration Monitor. It answers once the meeting is accepted; the
// workspace is told on the monitor's own loop.
func (s *server) ReportUnconfiguredFeature(
	ctx context.Context,
	req *connect.Request[agentreplv1.ReportUnconfiguredFeatureRequest],
) (*connect.Response[agentreplv1.ReportUnconfiguredFeatureResponse], error) {
	const rpc = "ReportUnconfiguredFeature"
	if err := validateReportUnconfiguredFeatureRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.ReportUnconfiguredFeatureResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	s.deps.Configuration.Report(subject.Record.ID, req.Msg.GetFeature())
	subject.Log.Info(opReportUnconfigured, "a workspace reported meeting an unconfigured feature", dlog.Context{
		"feature": featureKey(req.Msg.GetFeature()),
	})
	resp.Result = &agentreplv1.ReportUnconfiguredFeatureResponse_Success{Success: &agentreplv1.ReportUnconfiguredFeatureSuccess{}}
	return connect.NewResponse(resp), nil
}

// validateReportUnconfiguredFeatureRequest is the request's base function: a
// workspace ref, and a feature this daemon can name (configmonitor.Validate).
func validateReportUnconfiguredFeatureRequest(req *agentreplv1.ReportUnconfiguredFeatureRequest) *connect.Error {
	if err := validateWorkspaceRef("workspace", req.GetWorkspace()); err != nil {
		return err
	}
	if _, err := configmonitor.Validate(req.GetFeature()); err != nil {
		return invalid("feature", err.Error())
	}
	return nil
}

// featureKey is a validated feature's key, for the record.
func featureKey(feature *agentreplv1.UnconfiguredFeature) string {
	d, err := configmonitor.Describe(feature)
	if err != nil {
		panic("featureKey: a validated feature failed to describe: " + err.Error())
	}
	return d.Key
}

// persistentWifiGaps answers the unconfigured features a persistent wifi
// change's response states, on platform GOOS: on macOS, the pmset sudo grant
// refusing the power write. Every other outcome states none.
func persistentWifiGaps(resp *agentreplv1.UpdatePersistentWifiModeResponse, goos string) []*agentreplv1.UnconfiguredFeature {
	var gaps []*agentreplv1.UnconfiguredFeature
	if refused := resp.GetError().GetPowerSettingsRefused(); refused != nil && goos == "darwin" {
		gaps = append(gaps, &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_PmsetSudoGrant{
			PmsetSudoGrant: &agentreplv1.UnconfiguredPmsetSudoGrant{Refusal: refused.GetDetail()},
		}})
	}
	return gaps
}
