package shorthash

import "testing"

func TestOf(t *testing.T) {
	tests := []struct {
		name string
		sha  string
		n    int
		want string
	}{
		{name: "a longer sha is cut to n", sha: "0123456789abcdef", n: 10, want: "0123456789"},
		{name: "a sha of exactly n stands", sha: "0123456789", n: 10, want: "0123456789"},
		{name: "a shorter sha stands", sha: "abc", n: 12, want: "abc"},
		{name: "an empty sha stands", sha: "", n: 12, want: ""},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := Of(tc.sha, tc.n)

			// Assert
			if got != tc.want {
				t.Fatalf("Of(%q, %d) = %q, want %q", tc.sha, tc.n, got, tc.want)
			}
		})
	}
}
