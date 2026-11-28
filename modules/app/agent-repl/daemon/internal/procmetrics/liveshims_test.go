package procmetrics

import (
	"errors"
	"reflect"
	"testing"
)

// failingReads is a fakeReader whose identity or argv read of one pid fails.
type failingReads struct {
	*fakeReader
	identityErr map[int]error
	argsErr     map[int]error
}

func (f failingReads) Identity(pid int) (Identity, error) {
	if err := f.identityErr[pid]; err != nil {
		return Identity{}, err
	}
	return f.fakeReader.Identity(pid)
}

func (f failingReads) Args(pid int) ([]string, error) {
	if err := f.argsErr[pid]; err != nil {
		return nil, err
	}
	return f.fakeReader.Args(pid)
}

// shimHost is the world's daemon and shim, a second shim in another
// directory, and a node process that is no shim.
func shimHost() *fakeReader {
	r := newWorld()
	r.ids[31] = Identity{PID: 31, PPID: 1, Name: "node"}
	r.argv[31] = []string{"node", "main.js", "--listen", "/state/sock/ws0.n2.sock"}
	r.ids[32] = Identity{PID: 32, PPID: 1, Name: "node"}
	r.argv[32] = []string{"node", "main.js", "--listen", "/other/sock/wsX.sock"}
	r.ids[33] = Identity{PID: 33, PPID: 1, Name: "node"}
	r.argv[33] = []string{"node", "server.js"}
	return r
}

func TestLiveShimsNamesEveryShimInTheSocketDirectory(t *testing.T) {
	// Act
	got, err := LiveShims(shimHost(), testSock)

	// Assert
	if want := []string{"ws0", "ws1"}; err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("LiveShims = (%v, %v), want %v", got, err, want)
	}
}

func TestLiveShimsPassesOverAProcessThatExited(t *testing.T) {
	r := failingReads{fakeReader: shimHost(), identityErr: map[int]error{31: ErrGone}, argsErr: map[int]error{33: ErrGone}}

	got, err := LiveShims(r, testSock)

	if want := []string{"ws1"}; err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("LiveShims = (%v, %v), want %v", got, err, want)
	}
}

func TestLiveShimsFailsOnAReadItCannotJudge(t *testing.T) {
	denied := errors.New("denied")
	for _, tc := range []struct {
		name   string
		reader Reader
	}{
		{"the listing", &fakeReader{pidsErr: denied}},
		{"an identity", failingReads{fakeReader: shimHost(), identityErr: map[int]error{31: denied}}},
		{"an argv", failingReads{fakeReader: shimHost(), argsErr: map[int]error{31: denied}}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			got, err := LiveShims(tc.reader, testSock)

			if !errors.Is(err, denied) || got != nil {
				t.Fatalf("LiveShims = (%v, %v), want the read's failure and no list", got, err)
			}
		})
	}
}
