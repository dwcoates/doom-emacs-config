package newsdigestfront

import (
	"strings"
	"testing"

	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	newsdigestv1 "agentrepl/proto/newsdigest/v1"
)

// fullDigest is a digest with every part of the overlay set.
func fullDigest() *newsdigestv1.DigestOverlay {
	item := &newsdigestv1.DigestItem{
		Title:     &newsdigestv1.DigestItemTitle{Text: "SDK drops subscription billing"},
		Summary:   &newsdigestv1.DigestItemSummary{Text: "The SDK now needs an API key."},
		Effective: &newsdigestv1.DigestItemEffective{Text: "2026-11-01"},
		Links:     []*newsdigestv1.DigestLink{{Label: "Release", Url: "https://fixture.test/r"}},
	}
	guess := func(c string) *newsdigestv1.DigestIpoGuess {
		return &newsdigestv1.DigestIpoGuess{
			Company:  &newsdigestv1.DigestIpoCompany{Text: c},
			Estimate: &newsdigestv1.DigestIpoEstimate{Text: "Q2 2027"},
			Basis:    &newsdigestv1.DigestIpoBasis{Text: "Banks were hired."},
			Links:    []*newsdigestv1.DigestLink{{Label: "Report", Url: "https://press.test/" + c}},
		}
	}
	return &newsdigestv1.DigestOverlay{
		Id: &newsdigestv1.DigestId{Value: "d1"},
		Header: &newsdigestv1.DigestHeader{
			Title:  &newsdigestv1.DigestTitle{Text: "Claude news · Nov 27"},
			Period: &newsdigestv1.DigestPeriod{FromMs: 1, ToMs: 2},
		},
		Sections: []*newsdigestv1.DigestSection{{
			Heading: &newsdigestv1.DigestSectionHeading{Text: "Affects the agent-repl backend"},
			Kind:    &newsdigestv1.DigestSectionKind{Kind: &newsdigestv1.DigestSectionKind_Backend{Backend: &newsdigestv1.DigestKindBackend{}}},
			Items:   []*newsdigestv1.DigestItem{item},
		}},
		Sources: &newsdigestv1.DigestSources{Sources: []*newsdigestv1.DigestSource{
			{Name: "Feed", Url: "https://fixture.test/feed", Outcome: &newsdigestv1.DigestSource_Read{Read: &newsdigestv1.DigestSourceRead{NewEntries: 2}}},
			{Name: "Page", Url: "https://fixture.test/page", Outcome: &newsdigestv1.DigestSource_Failed{Failed: &newsdigestv1.DigestSourceFailed{Reason: "fetch: 500"}}},
		}},
		Week: &newsdigestv1.DigestWeek{
			Heading: &newsdigestv1.DigestSectionHeading{Text: "Since last week"},
			Outcome: &newsdigestv1.DigestWeek_Risks{Risks: &newsdigestv1.DigestWeekRisks{Items: []*newsdigestv1.DigestRiskItem{
				{Item: item, Reason: &newsdigestv1.DigestRiskReason{Text: "Touches billing."}},
			}}},
		},
		Ipo: &newsdigestv1.DigestIpoOutlook{
			Heading:   &newsdigestv1.DigestSectionHeading{Text: "IPO outlook"},
			Anthropic: guess("Anthropic"), Openai: guess("OpenAI"),
		},
	}
}

func TestDigestToFrontendCarriesEveryFieldAndStatesTheSDKVersion(t *testing.T) {
	tests := []struct {
		name        string
		version     string
		wantKnown   string
		wantUnknown bool
	}{
		{name: "a reported version is known", version: "0.2.97", wantKnown: "0.2.97"},
		{name: "no reported version is the unknown arm", version: "", wantUnknown: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			digest := fullDigest()
			// Act
			got, err := digestToFrontend(digest, tt.version)
			// Assert
			if err != nil {
				t.Fatalf("digestToFrontend: %v", err)
			}
			version := got.GetHeader().GetSdkVersion()
			if version.GetKnown().GetVersion() != tt.wantKnown || (version.GetUnknown() != nil) != tt.wantUnknown {
				t.Fatalf("sdk version = %v, want known %q / unknown %v", version, tt.wantKnown, tt.wantUnknown)
			}
			// Every field but the version crosses: re-encoding the frontend's overlay
			// without it is the service's digest on the wire.
			got.Header.SdkVersion = nil
			back, merr := proto.Marshal(got)
			want, werr := proto.Marshal(digest)
			if merr != nil || werr != nil || string(back) != string(want) {
				t.Fatalf("the overlay differs from the digest it translates:\n got %v\nwant %v", got, digest)
			}
		})
	}
}

func TestDigestToFrontendRefusesADigestWithNoHeader(t *testing.T) {
	// Arrange
	digest := &newsdigestv1.DigestOverlay{Id: &newsdigestv1.DigestId{Value: "d1"}}
	// Act
	_, err := digestToFrontend(digest, "1.0")
	// Assert
	if err == nil || !strings.Contains(err.Error(), "no header") {
		t.Fatalf("digestToFrontend = %v, want a refusal naming the missing header", err)
	}
}

func TestStandingToFrontend(t *testing.T) {
	tests := []struct {
		name      string
		standing  *newsdigestv1.WatchDigestResponse
		wantID    string
		wantNone  bool
		wantError bool
	}{
		{name: "a shown digest", standing: &newsdigestv1.WatchDigestResponse{Standing: &newsdigestv1.WatchDigestResponse_Shown{Shown: fullDigest()}}, wantID: "d1"},
		{name: "no digest stands", standing: &newsdigestv1.WatchDigestResponse{Standing: &newsdigestv1.WatchDigestResponse_None{None: &newsdigestv1.DigestNone{}}}, wantNone: true},
		{name: "a standing naming neither is refused", standing: &newsdigestv1.WatchDigestResponse{}, wantError: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := standingToFrontend(tt.standing, "1.0")
			// Assert
			if tt.wantError {
				if err == nil {
					t.Fatalf("standingToFrontend = %v, want a refusal", got)
				}
				return
			}
			if err != nil || got.GetShown().GetId().GetValue() != tt.wantID || (got.GetNone() != nil) != tt.wantNone {
				t.Fatalf("standingToFrontend = %v, %v, want id %q / none %v", got, err, tt.wantID, tt.wantNone)
			}
		})
	}
}

func TestDismissToService(t *testing.T) {
	// Arrange
	req := &agentreplv1.DismissNewsDigestRequest{Id: &frontendv1.NewsDigestId{Value: "d1"}}
	// Act
	got := dismissToService(req)
	// Assert
	if got.GetId().GetValue() != "d1" {
		t.Fatalf("dismissToService = %v, want the digest id carried", got)
	}
}

func TestDismissToFrontend(t *testing.T) {
	tests := []struct {
		name        string
		resp        *newsdigestv1.DismissDigestResponse
		wantSuccess bool
		wantUnknown bool
		wantErr     string
	}{
		{name: "success", resp: &newsdigestv1.DismissDigestResponse{Result: &newsdigestv1.DismissDigestResponse_Success{Success: &newsdigestv1.DismissDigestSuccess{}}}, wantSuccess: true},
		{name: "an unknown digest", resp: &newsdigestv1.DismissDigestResponse{Result: &newsdigestv1.DismissDigestResponse_Error{
			Error: &newsdigestv1.DismissDigestError{Cause: &newsdigestv1.DismissDigestError_UnknownDigest{UnknownDigest: &newsdigestv1.DismissDigestUnknownDigest{}}}}}, wantUnknown: true},
		{name: "the service's own failure is a failure, not an answer", resp: &newsdigestv1.DismissDigestResponse{Result: &newsdigestv1.DismissDigestResponse_Error{
			Error: &newsdigestv1.DismissDigestError{Cause: &newsdigestv1.DismissDigestError_Failed{Failed: &newsdigestv1.DismissDigestFailed{Reason: "locked"}}}}}, wantErr: "locked"},
		{name: "an answer naming nothing is refused", resp: &newsdigestv1.DismissDigestResponse{}, wantErr: "no outcome"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := dismissToFrontend(tt.resp)
			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) || got != nil {
					t.Fatalf("dismissToFrontend = %v, %v, want an error containing %q", got, err, tt.wantErr)
				}
				return
			}
			if err != nil || (got.GetSuccess() != nil) != tt.wantSuccess || (got.GetError().GetUnknownDigest() != nil) != tt.wantUnknown {
				t.Fatalf("dismissToFrontend = %v, %v", got, err)
			}
		})
	}
}

func TestRefreshToFrontend(t *testing.T) {
	success := func(s *newsdigestv1.RefreshDigestSuccess) *newsdigestv1.RefreshDigestResponse {
		return &newsdigestv1.RefreshDigestResponse{Result: &newsdigestv1.RefreshDigestResponse_Success{Success: s}}
	}
	failure := func(e *newsdigestv1.RefreshDigestError) *newsdigestv1.RefreshDigestResponse {
		return &newsdigestv1.RefreshDigestResponse{Result: &newsdigestv1.RefreshDigestResponse_Error{Error: e}}
	}
	tests := []struct {
		name    string
		resp    *newsdigestv1.RefreshDigestResponse
		check   func(*agentreplv1.RefreshNewsDigestResponse) bool
		wantErr string
	}{
		{name: "a digest was made", resp: success(&newsdigestv1.RefreshDigestSuccess{Produced: &newsdigestv1.RefreshDigestSuccess_Shown{Shown: &newsdigestv1.RefreshDigestShown{Items: 4}}}),
			check: func(r *agentreplv1.RefreshNewsDigestResponse) bool { return r.GetSuccess().GetShown().GetItems() == 4 }},
		{name: "nothing was new", resp: success(&newsdigestv1.RefreshDigestSuccess{Produced: &newsdigestv1.RefreshDigestSuccess_NothingNew{NothingNew: &newsdigestv1.RefreshDigestNothingNew{}}}),
			check: func(r *agentreplv1.RefreshNewsDigestResponse) bool { return r.GetSuccess().GetNothingNew() != nil }},
		{name: "a run is in progress", resp: failure(&newsdigestv1.RefreshDigestError{Cause: &newsdigestv1.RefreshDigestError_AlreadyRunning{AlreadyRunning: &newsdigestv1.RefreshDigestAlreadyRunning{}}}),
			check: func(r *agentreplv1.RefreshNewsDigestResponse) bool { return r.GetError().GetAlreadyRunning() != nil }},
		{name: "the model failed", resp: failure(&newsdigestv1.RefreshDigestError{Cause: &newsdigestv1.RefreshDigestError_ModelFailed{ModelFailed: &newsdigestv1.RefreshDigestModelFailed{Reason: "timeout"}}}),
			check: func(r *agentreplv1.RefreshNewsDigestResponse) bool {
				return r.GetError().GetModelFailed().GetReason() == "timeout"
			}},
		{name: "no source was read", resp: failure(&newsdigestv1.RefreshDigestError{Cause: &newsdigestv1.RefreshDigestError_NoSourceRead{NoSourceRead: &newsdigestv1.RefreshDigestNoSourceRead{}}}),
			check: func(r *agentreplv1.RefreshNewsDigestResponse) bool { return r.GetError().GetNoSourceRead() != nil }},
		{name: "the service's own failure is a failure, not an answer", resp: failure(&newsdigestv1.RefreshDigestError{Cause: &newsdigestv1.RefreshDigestError_Failed{Failed: &newsdigestv1.RefreshDigestFailed{Reason: "locked"}}}), wantErr: "locked"},
		{name: "a success naming no product is refused", resp: success(&newsdigestv1.RefreshDigestSuccess{}), wantErr: "no product"},
		{name: "an answer naming nothing is refused", resp: &newsdigestv1.RefreshDigestResponse{}, wantErr: "no outcome"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := refreshToFrontend(tt.resp)
			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) || got != nil {
					t.Fatalf("refreshToFrontend = %v, %v, want an error containing %q", got, err, tt.wantErr)
				}
				return
			}
			if err != nil || !tt.check(got) {
				t.Fatalf("refreshToFrontend = %v, %v", got, err)
			}
		})
	}
}

func TestRedisplayResult(t *testing.T) {
	tests := []struct {
		name    string
		resp    *newsdigestv1.RedisplayDigestResponse
		wantErr string
	}{
		{name: "handled", resp: &newsdigestv1.RedisplayDigestResponse{Result: &newsdigestv1.RedisplayDigestResponse_Success{Success: &newsdigestv1.RedisplayDigestSuccess{}}}},
		{name: "the service's own failure", resp: &newsdigestv1.RedisplayDigestResponse{Result: &newsdigestv1.RedisplayDigestResponse_Error{
			Error: &newsdigestv1.RedisplayDigestError{Cause: &newsdigestv1.RedisplayDigestError_Failed{Failed: &newsdigestv1.RedisplayDigestFailed{Reason: "locked"}}}}}, wantErr: "locked"},
		{name: "an answer naming nothing is refused", resp: &newsdigestv1.RedisplayDigestResponse{}, wantErr: "no outcome"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := redisplayResult(tt.resp)
			// Assert
			if (err == nil) != (tt.wantErr == "") || (err != nil && !strings.Contains(err.Error(), tt.wantErr)) {
				t.Fatalf("redisplayResult = %v, want %q", err, tt.wantErr)
			}
		})
	}
}

// mirrorName is the frontend's name for a service digest message:
// newsdigest.v1.DigestX is frontend.v1.NewsDigestX.
func mirrorName(name protoreflect.Name) protoreflect.Name {
	return "News" + name
}

// skippedFrontendMessages are the frontend's messages the service has no
// counterpart for: the Agent SDK version is stated by the daemon.
var skippedFrontendMessages = map[protoreflect.Name]bool{
	"NewsDigestSdkVersion": true, "NewsDigestSdkVersionKnown": true, "NewsDigestSdkVersionUnknown": true,
}

// TestDigestMirrorsFrontend is the guard the compiler cannot give two
// spellings of one type: every message of the service's digest has its
// frontend counterpart with the same fields (number, name, kind, cardinality,
// oneof) and every counterpart's message types mirror in turn, and the
// frontend has no digest message the service lacks, but the Agent SDK version
// the daemon states.
func TestDigestMirrorsFrontend(t *testing.T) {
	service := (&newsdigestv1.DigestOverlay{}).ProtoReflect().Descriptor().ParentFile().Messages()
	frontendFile := (&frontendv1.NewsDigestOverlay{}).ProtoReflect().Descriptor().ParentFile().Messages()
	for i := 0; i < service.Len(); i++ {
		sm := service.Get(i)
		fm := frontendFile.ByName(mirrorName(sm.Name()))
		if fm == nil {
			t.Errorf("newsdigest.v1.%s has no frontend.v1.%s", sm.Name(), mirrorName(sm.Name()))
			continue
		}
		compareMessages(t, sm, fm)
	}
	for i := 0; i < frontendFile.Len(); i++ {
		fm := frontendFile.Get(i)
		if skippedFrontendMessages[fm.Name()] {
			continue
		}
		if service.ByName(protoreflect.Name(strings.TrimPrefix(string(fm.Name()), "News"))) == nil {
			t.Errorf("frontend.v1.%s has no newsdigest.v1 counterpart", fm.Name())
		}
	}
}

func compareMessages(t *testing.T, sm, fm protoreflect.MessageDescriptor) {
	t.Helper()
	seen := map[protoreflect.FieldNumber]bool{}
	for i := 0; i < sm.Fields().Len(); i++ {
		sf := sm.Fields().Get(i)
		seen[sf.Number()] = true
		ff := fm.Fields().ByNumber(sf.Number())
		if ff == nil {
			t.Errorf("%s.%s (field %d) is missing from %s", sm.Name(), sf.Name(), sf.Number(), fm.Name())
			continue
		}
		if sf.Name() != ff.Name() || sf.Kind() != ff.Kind() || sf.Cardinality() != ff.Cardinality() || sf.HasPresence() != ff.HasPresence() {
			t.Errorf("%s.%s differs from %s.%s: %v/%v/%v vs %v/%v/%v", sm.Name(), sf.Name(), fm.Name(), ff.Name(),
				sf.Name(), sf.Kind(), sf.Cardinality(), ff.Name(), ff.Kind(), ff.Cardinality())
		}
		if (sf.ContainingOneof() == nil) != (ff.ContainingOneof() == nil) ||
			(sf.ContainingOneof() != nil && sf.ContainingOneof().Name() != ff.ContainingOneof().Name()) {
			t.Errorf("%s.%s sits in a different oneof than %s.%s", sm.Name(), sf.Name(), fm.Name(), ff.Name())
		}
		if sf.Message() != nil && (ff.Message() == nil || mirrorName(sf.Message().Name()) != ff.Message().Name()) {
			t.Errorf("%s.%s is a %s, whose frontend counterpart would be %s, not %v", sm.Name(), sf.Name(), sf.Message().Name(), mirrorName(sf.Message().Name()), ff.Message())
		}
	}
	for i := 0; i < fm.Fields().Len(); i++ {
		ff := fm.Fields().Get(i)
		if seen[ff.Number()] {
			continue
		}
		// The header's version is the one field the service leaves to the daemon.
		if fm.Name() == "NewsDigestHeader" && ff.Name() == "sdk_version" {
			continue
		}
		t.Errorf("%s.%s (field %d) is missing from %s", fm.Name(), ff.Name(), ff.Number(), sm.Name())
	}
}
