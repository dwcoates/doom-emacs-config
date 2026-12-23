package slugrule

import (
	"strings"
	"testing"
)

func TestFits(t *testing.T) {
	tests := []struct {
		name string
		slug string
		want bool
	}{
		{name: "four words", slug: "zettel-input-box-shorter", want: true},
		{name: "five words", slug: "zettel-input-box-much-shorter", want: false},
		{name: "over the length bound", slug: strings.Repeat("a", MaxLen+1), want: false},
		{name: "at the length bound", slug: strings.Repeat("a", MaxLen), want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := Fits(tt.slug); got != tt.want {
				t.Fatalf("Fits(%q) = %v, want %v", tt.slug, got, tt.want)
			}
		})
	}
}

func TestWordCountCountsAlphanumericRuns(t *testing.T) {
	if got := WordCount("Fix the login-bug 2"); got != 5 {
		t.Fatalf("WordCount = %d, want 5", got)
	}
}
