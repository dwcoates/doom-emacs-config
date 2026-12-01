package feed

import (
	"testing"

	frontendv1 "agentrepl/proto/frontend/v1"
)

func TestResponseBranches(t *testing.T) {
	cases := []struct {
		name   string
		labels []string
		want   string
		wantOK bool
	}{
		{"a root alone", []string{"2"}, "2 ✅ Two", true},
		{"a leaf draws its ancestors", []string{"1.2.1"}, "1 🔧 One\n└── 1.2 b\n    └── 1.2.1 c", true},
		{"siblings share their parent", []string{"1.1", "1.2"}, "1 🔧 One\n├── 1.1 a\n└── 1.2 b", true},
		{"branches of two roots draw both trees", []string{"1.1", "2.1"}, "1 🔧 One\n└── 1.1 a\n2 ✅ Two\n└── 2.1 d", true},
		{"an unknown label draws nothing", []string{"1.1", "9.9"}, "", false},
		{"no labels draw nothing", nil, "", false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := twoAnsweredHarness(t)
			row := &frontendv1.FeedId{Value: h.responseRowID("answer-2")}

			// Act
			got, ok := h.resolver.ResponseBranches(testWorkspace, row, tc.labels)

			// Assert
			if ok != tc.wantOK || got != tc.want {
				t.Fatalf("ResponseBranches(%v) = (%q, %v), want (%q, %v)", tc.labels, got, ok, tc.want, tc.wantOK)
			}
		})
	}
}

func TestResponseBranchesOfAMissingRow(t *testing.T) {
	// Arrange
	h := twoAnsweredHarness(t)

	// Act
	got, ok := h.resolver.ResponseBranches(testWorkspace, &frontendv1.FeedId{Value: "no-such-row"}, []string{"1"})

	// Assert
	if ok || got != "" {
		t.Fatalf("ResponseBranches of a missing row = (%q, %v), want none", got, ok)
	}
}
