package vendorspend

import (
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/vendorcall"
)

func TestTally(t *testing.T) {
	cold := &conversationv1.VendorTokens{CacheWrite_5M: 2000, UncachedInput: 3, Output: 5}
	warm := &conversationv1.VendorTokens{CacheRead: 2000, UncachedInput: 3, Output: 5}
	tests := []struct {
		name  string
		calls []Call
		want  []string
	}{
		{name: "a run's first cold call is its first call", calls: []Call{{Model: "m", Tokens: cold}}, want: []string{"cold_rewrite|first_call|1"}},
		{name: "a later cold call states no reason", calls: []Call{{Model: "m", Tokens: cold}, {Model: "m", Tokens: cold}}, want: []string{"cold_rewrite|first_call|1", "cold_rewrite|unstated|1"}},
		{name: "warm calls of one kind are one entry", calls: []Call{{Model: "m", Tokens: warm}, {Model: "m", Tokens: warm}}, want: []string{"warm||2"}},
		{name: "calls of two models are two entries", calls: []Call{{Model: "m", Tokens: warm}, {Model: "n", Tokens: warm}}, want: []string{"warm||1", "warm||1"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := Tally(tt.calls, conversationv1.VendorCallAgent_VENDOR_CALL_AGENT_HEADLESS, conversationv1.VendorCallCause_VENDOR_CALL_CAUSE_PROMPT_SUMMARY)
			// Assert
			if len(got) != len(tt.want) {
				t.Fatalf("Tally = %d entries, want %d", len(got), len(tt.want))
			}
			for i, e := range got {
				if err := Validate(e); err != nil {
					t.Fatalf("entry %d does not validate: %v", i, err)
				}
				if s := OutcomeLabel(e.GetCacheOutcome()) + "|" + ReasonLabel(e.GetColdReason()) + "|" + string(rune('0'+e.GetCalls())); s != tt.want[i] {
					t.Errorf("entry %d = %s, want %s", i, s, tt.want[i])
				}
			}
		})
	}
}

func TestTallySumsTokensAndFilesTheBucket(t *testing.T) {
	// Arrange
	calls := []Call{
		{Model: "m", Tokens: &conversationv1.VendorTokens{CacheRead: 30_000, CacheWrite_1H: 10, Output: 5}},
		{Model: "m", Tokens: &conversationv1.VendorTokens{CacheRead: 30_000, CacheWrite_1H: 20, Output: 7}},
	}
	// Act
	got := Tally(calls, conversationv1.VendorCallAgent_VENDOR_CALL_AGENT_HEADLESS, conversationv1.VendorCallCause_VENDOR_CALL_CAUSE_HEADLESS_QUESTION)
	// Assert
	if len(got) != 1 || got[0].GetTokens().GetCacheRead() != 60_000 || got[0].GetTokens().GetCacheWrite_1H() != 30 || got[0].GetTokens().GetOutput() != 12 || got[0].GetContextLeTokens() != 50_000 {
		t.Fatalf("Tally = %v, want one entry summing both calls in the 50k bucket", got)
	}
}

func TestTallyHeadlessFilesAHeadlessQuestion(t *testing.T) {
	// Arrange
	calls := []vendorcall.Call{{Model: "m", Tokens: vendorcall.Tokens{UncachedInput: 3, CacheWrite5M: 2000, Output: 9}}}
	// Act
	got := TallyHeadless(calls)
	// Assert
	if len(got) != 1 {
		t.Fatalf("TallyHeadless = %d entries, want 1", len(got))
	}
	e := got[0]
	if e.GetCalls() != 1 || e.GetTokens().GetOutput() != 9 || e.GetTokens().GetCacheWrite_5M() != 2000 ||
		e.GetAgent() != conversationv1.VendorCallAgent_VENDOR_CALL_AGENT_HEADLESS ||
		e.GetCause() != conversationv1.VendorCallCause_VENDOR_CALL_CAUSE_HEADLESS_QUESTION ||
		e.GetCacheOutcome() != conversationv1.VendorCacheOutcome_VENDOR_CACHE_OUTCOME_COLD_REWRITE ||
		e.GetColdReason() != conversationv1.VendorColdReason_VENDOR_COLD_REASON_FIRST_CALL || e.GetContextLeTokens() != 25_000 {
		t.Fatalf("entry = %v, want one cold first call of a headless question filed in the 25k bucket", e)
	}
	if err := Validate(e); err != nil {
		t.Fatalf("entry does not validate: %v", err)
	}
}

func TestTallyHeadlessOfNoCallsIsNone(t *testing.T) {
	if got := TallyHeadless(nil); len(got) != 0 {
		t.Fatalf("TallyHeadless(nil) = %v, want none", got)
	}
}
