package server

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"time"

	zettelv1 "zettel/proto/zettel/v1"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/types/known/structpb"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/logsites"
)

// LogSites answers the log sites that fired in a window (logsites.Tallier).
type LogSites interface {
	Window(ctx context.Context, since, until time.Time, minimum string) (logsites.Answer, error)
}

func (s *requestLoggingServer) ListLogSites(
	ctx context.Context,
	req *connect.Request[zettelv1.ListLogSitesRequest],
) (*connect.Response[zettelv1.ListLogSitesResponse], error) {
	return serveUnary(s, ctx, "ListLogSites", req, s.server.ListLogSites)
}

// ListLogSites answers every log site that fired in a window, from the
// daemon's per-deploy tally (endpoint_list_log_sites.proto). A pass brings
// the tally up to now first (logsites.Tallier.Window).
func (s *server) ListLogSites(
	ctx context.Context,
	req *connect.Request[zettelv1.ListLogSitesRequest],
) (*connect.Response[zettelv1.ListLogSitesResponse], error) {
	const rpc = "ListLogSites"
	since, until, minimum, cerr := listLogSitesQuery(req.Msg, time.Now())
	if cerr != nil {
		return nil, cerr
	}
	answer, err := s.deps.LogSites.Window(ctx, since, until, minimum)
	var (
		unrecorded *logsites.UnrecordedWindowError
		malformed  *logsites.MalformedWindowError
	)
	switch {
	case errors.As(err, &unrecorded):
		s.log.Info(rpc, "the window lies before every kept log site row", dlog.Context{
			"since": since, "until": until, "oldest": unrecorded.Oldest,
		})
		return connect.NewResponse(&zettelv1.ListLogSitesResponse{Result: &zettelv1.ListLogSitesResponse_Error{
			Error: &zettelv1.ListLogSitesError{Cause: &zettelv1.ListLogSitesError_UnrecordedWindow{
				UnrecordedWindow: &zettelv1.ListLogSitesUnrecordedWindow{OldestSinceMs: unrecorded.Oldest.UnixMilli()},
			}},
		}}), nil
	case errors.As(err, &malformed):
		return nil, invalid("window", malformed.Reason)
	case err != nil:
		return nil, fail(s.log, rpc, err)
	}
	success, err := listLogSitesSuccess(answer)
	if err != nil {
		return nil, fail(s.log, rpc, err)
	}
	return connect.NewResponse(&zettelv1.ListLogSitesResponse{
		Result: &zettelv1.ListLogSitesResponse_Success{Success: success},
	}), nil
}

// listLogSitesQuery reads the window and the minimum level a request asks
// for; an unset end is NOW.
func listLogSitesQuery(req *zettelv1.ListLogSitesRequest, now time.Time) (time.Time, time.Time, string, *connect.Error) {
	w := req.GetWindow()
	if w == nil {
		return time.Time{}, time.Time{}, "", invalid("window", "is required")
	}
	since := time.UnixMilli(w.GetSinceMs())
	until := now
	if w.UntilMs != nil {
		until = time.UnixMilli(w.GetUntilMs())
	}
	if until.Before(since) {
		return time.Time{}, time.Time{}, "", invalid("window", fmt.Sprintf("until_ms %d precedes since_ms %d", until.UnixMilli(), since.UnixMilli()))
	}
	minimum := ""
	if m := req.MinimumLevel; m != nil {
		name, ok := LogSitesMinimumName(m)
		if !ok {
			return time.Time{}, time.Time{}, "", invalid("minimum_level", "names no level")
		}
		minimum = name
	}
	return since, until, minimum, nil
}

// listLogSitesSuccess is ANSWER on the wire.
func listLogSitesSuccess(answer logsites.Answer) (*zettelv1.ListLogSitesSuccess, error) {
	out := &zettelv1.ListLogSitesSuccess{Covered: &zettelv1.ListLogSitesCovered{}}
	if answer.Partial {
		out.Covered.Extent = &zettelv1.ListLogSitesCovered_Partial{Partial: &zettelv1.ListLogSitesCoveredPartial{
			SinceMs: answer.From.UnixMilli(), UntilMs: answer.To.UnixMilli(),
		}}
	} else {
		out.Covered.Extent = &zettelv1.ListLogSitesCovered_Whole{Whole: &zettelv1.ListLogSitesCoveredWhole{
			SinceMs: answer.From.UnixMilli(), UntilMs: answer.To.UnixMilli(),
		}}
	}
	for _, site := range answer.Sites {
		level, err := logSiteLevel(site.Level)
		if err != nil {
			return nil, err
		}
		var fields map[string]any
		if err := json.Unmarshal([]byte(site.SampleContext), &fields); err != nil {
			return nil, fmt.Errorf("the sample context of log site %s is not a JSON object: %w", site.Key, err)
		}
		sampleContext, err := structpb.NewStruct(fields)
		if err != nil {
			return nil, fmt.Errorf("the sample context of log site %s has no protobuf Struct: %w", site.Key, err)
		}
		sample := &zettelv1.LogSiteSample{AtMs: site.SampleAt.UnixMilli(), Message: site.SampleMessage, Context: sampleContext}
		if site.SampleWorkspace != "" {
			ws := site.SampleWorkspace
			sample.WorkspaceId = &ws
		}
		out.Sites = append(out.Sites, &zettelv1.LogSite{
			Site: &zettelv1.LogSiteKey{Hex: site.Key}, Template: site.Template, Runtime: site.Runtime, Level: level,
			Operation: site.Operation, Count: uint64(site.Count),
			FirstSeenMs: site.FirstSeen.UnixMilli(), LastSeenMs: site.LastSeen.UnixMilli(),
			Sample: sample,
		})
	}
	return out, nil
}

// logSiteLevel is LEVEL as its arm. A level the tally does not keep never
// reaches here (wsm's log_site_tally CHECK).
func logSiteLevel(level string) (*zettelv1.LogSiteLevel, error) {
	switch level {
	case "debug":
		return &zettelv1.LogSiteLevel{Level: &zettelv1.LogSiteLevel_Debug{Debug: &zettelv1.ClientLogLevelDebug{}}}, nil
	case "info":
		return &zettelv1.LogSiteLevel{Level: &zettelv1.LogSiteLevel_Info{Info: &zettelv1.ClientLogLevelInfo{}}}, nil
	case "warn":
		return &zettelv1.LogSiteLevel{Level: &zettelv1.LogSiteLevel_Warn{Warn: &zettelv1.ClientLogLevelWarn{}}}, nil
	case "error":
		return &zettelv1.LogSiteLevel{Level: &zettelv1.LogSiteLevel_Error{Error: &zettelv1.ClientLogLevelError{}}}, nil
	}
	return nil, fmt.Errorf("log site level %q is no level the tally keeps", level)
}

// logSitesMinimums is every ListLogSitesMinimumLevel arm, by its level's
// name: the one table both directions read.
var logSitesMinimums = []struct {
	name string
	arm  func() *zettelv1.ListLogSitesMinimumLevel
	is   func(*zettelv1.ListLogSitesMinimumLevel) bool
}{
	{"debug", func() *zettelv1.ListLogSitesMinimumLevel {
		return &zettelv1.ListLogSitesMinimumLevel{Level: &zettelv1.ListLogSitesMinimumLevel_Debug{Debug: &zettelv1.ClientLogLevelDebug{}}}
	}, func(m *zettelv1.ListLogSitesMinimumLevel) bool { return m.GetDebug() != nil }},
	{"info", func() *zettelv1.ListLogSitesMinimumLevel {
		return &zettelv1.ListLogSitesMinimumLevel{Level: &zettelv1.ListLogSitesMinimumLevel_Info{Info: &zettelv1.ClientLogLevelInfo{}}}
	}, func(m *zettelv1.ListLogSitesMinimumLevel) bool { return m.GetInfo() != nil }},
	{"warn", func() *zettelv1.ListLogSitesMinimumLevel {
		return &zettelv1.ListLogSitesMinimumLevel{Level: &zettelv1.ListLogSitesMinimumLevel_Warn{Warn: &zettelv1.ClientLogLevelWarn{}}}
	}, func(m *zettelv1.ListLogSitesMinimumLevel) bool { return m.GetWarn() != nil }},
	{"error", func() *zettelv1.ListLogSitesMinimumLevel {
		return &zettelv1.ListLogSitesMinimumLevel{Level: &zettelv1.ListLogSitesMinimumLevel_Error{Error: &zettelv1.ClientLogLevelError{}}}
	}, func(m *zettelv1.ListLogSitesMinimumLevel) bool { return m.GetError() != nil }},
}

// LogSitesMinimum is the minimum level named NAME (debug, info, warn or
// error), and false for any other name.
func LogSitesMinimum(name string) (*zettelv1.ListLogSitesMinimumLevel, bool) {
	for _, l := range logSitesMinimums {
		if l.name == name {
			return l.arm(), true
		}
	}
	return nil, false
}

// LogSitesMinimumName is M's level name, and false when M sets no arm.
func LogSitesMinimumName(m *zettelv1.ListLogSitesMinimumLevel) (string, bool) {
	for _, l := range logSitesMinimums {
		if l.is(m) {
			return l.name, true
		}
	}
	return "", false
}
