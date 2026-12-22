package commandtest

import (
	"errors"
	"os"
	"strings"
	"testing"
	"time"

	"agentrepl/testrun/internal/command"
)

// recorder is a testing.TB recording whether it was failed.
type recorder struct {
	testing.TB
	failed bool
}

func (r *recorder) Helper()               {}
func (r *recorder) Errorf(string, ...any) { r.failed = true }
func (r *recorder) Fatalf(string, ...any) { r.failed = true }

func TestExpireShrinksALimitForTheTestAlone(t *testing.T) {
	// Arrange.
	own := command.Limit{Expected: time.Second, Bound: 2 * time.Second}
	l := own
	var during command.Limit

	// Act.
	t.Run("expired", func(t *testing.T) {
		Expire(t, &l)
		during = l
	})

	// Assert.
	if during != Short || l != own {
		t.Fatalf("during = %+v, after = %+v; want %+v, then %+v", during, l, Short, own)
	}
}

func TestAssertTimedOut(t *testing.T) {
	tests := []struct {
		name  string
		err   error
		fails bool
	}{
		{name: "a timeout naming all three passes", err: errors.New("go list did not answer within 100ms; it is expected within 40ms")},
		{name: "no error fails", fails: true},
		{name: "another failure fails", err: errors.New("go list: exit status 1"), fails: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			r := &recorder{}

			// Act.
			AssertTimedOut(r, tt.err, "go list")

			// Assert.
			if r.failed != tt.fails {
				t.Fatalf("failed = %v, want %v", r.failed, tt.fails)
			}
		})
	}
}

// TestTimeoutTestsShareTheseHelpers keeps a timeout test's hanging script in
// one place.
func TestTimeoutTestsShareTheseHelpers(t *testing.T) {
	for _, path := range []string{
		"../../suites/limits_test.go", "../../cover/limits_test.go", "../../reuse/limits_test.go",
		"../../gocache/gocache_test.go", "../../gitinfo/gitinfo_test.go",
	} {
		// Act.
		src, err := os.ReadFile(path)
		if err != nil {
			t.Fatal(err)
		}

		// Assert.
		if body := string(src); !strings.Contains(body, "commandtest.Expire(") || !strings.Contains(body, "commandtest.AssertTimedOut(") || strings.Contains(body, "/bin/sleep") {
			t.Errorf("%s hand-rolls a timeout test; want commandtest", path)
		}
	}
}
