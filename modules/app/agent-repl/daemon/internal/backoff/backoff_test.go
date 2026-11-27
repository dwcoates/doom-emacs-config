package backoff

import (
	"os"
	"path/filepath"
	"regexp"
	"strconv"
	"strings"
	"testing"
	"time"
)

func TestDoubling(t *testing.T) {
	cases := []struct {
		name     string
		first    time.Duration
		most     time.Duration
		failures int
		want     time.Duration
	}{
		{"the first failure waits first", time.Minute, time.Hour, 1, time.Minute},
		{"each further failure doubles the wait", time.Minute, time.Hour, 3, 4 * time.Minute},
		{"the wait is capped at most", time.Minute, time.Hour, 7, time.Hour},
		{"a first past most is capped at most", 2 * time.Hour, time.Hour, 1, time.Hour},
		{"a long run of failures cannot overflow", time.Millisecond, time.Second, 1 << 20, time.Second},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := Doubling(tc.first, tc.most, tc.failures)

			// Assert.
			if got != tc.want {
				t.Fatalf("Doubling(%s, %s, %d) = %s, want %s", tc.first, tc.most, tc.failures, got, tc.want)
			}
		})
	}
}

func TestDoublingPanicsOnACallersBug(t *testing.T) {
	cases := []struct {
		name     string
		first    time.Duration
		most     time.Duration
		failures int
	}{
		{"no failure yet", time.Second, time.Minute, 0},
		{"a first that is not positive", 0, time.Minute, 1},
		{"a most that is not positive", time.Second, 0, 1},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			defer func() {
				if recover() == nil {
					t.Fatalf("Doubling(%s, %s, %d) did not panic", tc.first, tc.most, tc.failures)
				}
			}()

			// Act.
			Doubling(tc.first, tc.most, tc.failures)
		})
	}
}

// doublingByHand is a wait doubled in place, the shape Doubling owns: a
// variable or field whose name says it is a wait. A doubled buffer size is
// not a wait, and is not matched.
var doublingByHand = regexp.MustCompile(`(?i)\b\w*(wait|delay|backoff|retry|interval|pause)\w*\s*\*=\s*2\b`)

// TestNoDaemonSourceDoublesAWaitByHand keeps every backing-off retry of the
// daemon on Doubling: a hand-rolled doubling elsewhere fails here.
func TestNoDaemonSourceDoublesAWaitByHand(t *testing.T) {
	// Arrange.
	root, err := filepath.Abs("../..")
	if err != nil {
		t.Fatal(err)
	}
	var found []string

	// Act.
	err = filepath.WalkDir(root, func(path string, d os.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if d.IsDir() || !strings.HasSuffix(path, ".go") || strings.HasSuffix(path, "_test.go") || strings.Contains(path, "/internal/backoff/") {
			return nil
		}
		src, err := os.ReadFile(path)
		if err != nil {
			return err
		}
		for i, line := range strings.Split(string(src), "\n") {
			if doublingByHand.MatchString(line) {
				found = append(found, path+":"+strconv.Itoa(i+1)+": "+strings.TrimSpace(line))
			}
		}
		return nil
	})

	// Assert.
	if err != nil {
		t.Fatalf("walking %s: %v", root, err)
	}
	if len(found) > 0 {
		t.Fatalf("waits doubled by hand, which backoff.Doubling owns:\n%s", strings.Join(found, "\n"))
	}
}
