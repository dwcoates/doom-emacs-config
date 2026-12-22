package commandtest

import (
	"errors"
	"os"
	"os/exec"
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

func TestOnPathPutsTheProgramFirstOnPath(t *testing.T) {
	// Arrange.
	own := os.Getenv("PATH")
	var written, found, body string

	// Act.
	t.Run("installed", func(t *testing.T) {
		written = OnPath(t, "go", Hang)
		var err error
		if found, err = exec.LookPath("go"); err != nil {
			t.Fatal(err)
		}
		src, err := os.ReadFile(found)
		if err != nil {
			t.Fatal(err)
		}
		body = string(src)
	})

	// Assert.
	if found != written || body != Hang || os.Getenv("PATH") != own {
		t.Fatalf("found %q holding %q with PATH then %q; want %q holding the script, then %q", found, body, os.Getenv("PATH"), written, own)
	}
}

// TestTimeoutTestsShareTheseHelpers keeps a timeout test's hanging script,
// and its place on PATH, in one place.
func TestTimeoutTestsShareTheseHelpers(t *testing.T) {
	for path, onPath := range map[string]bool{
		"../../suites/limits_test.go": true, "../../cover/limits_test.go": true,
		"../../reuse/limits_test.go": true, "../../gocache/gocache_test.go": true,
		// gitinfo's program is its own fake git, never one on PATH.
		"../../gitinfo/gitinfo_test.go": false,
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
		if body := string(src); onPath && (!strings.Contains(body, "commandtest.OnPath(") || strings.Contains(body, `t.Setenv("PATH"`)) {
			t.Errorf("%s puts its program on PATH itself; want commandtest.OnPath", path)
		}
	}
}
