package resourcesrpc

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"testing"
	"time"

	rmv1 "zettel/proto/resourcemanager/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/procmetrics"
)

// advertised is a daemon.addr naming address.
func advertised(t *testing.T, payload string) string {
	t.Helper()
	path := filepath.Join(t.TempDir(), "daemon.addr")
	if err := os.WriteFile(path, []byte(payload), 0o600); err != nil {
		t.Fatal(err)
	}
	return path
}

// scripted is a HostCaller recording each address and answering resp, err.
func scripted(resp *rmv1.HostProcessesResponse, err error, addresses *[]string) HostCaller {
	return func(_ context.Context, address string) (*rmv1.HostProcessesResponse, error) {
		*addresses = append(*addresses, address)
		return resp, err
	}
}

func TestHostPeerAnswersTheDaemonsProcesses(t *testing.T) {
	for _, tc := range []struct {
		name string
		resp *rmv1.HostProcessesResponse
		want procmetrics.HostProcesses
	}{
		{"an Emacs stands", &rmv1.HostProcessesResponse{DaemonPid: 10, EmacsStanding: true, EmacsPid: 20}, procmetrics.HostProcesses{Daemon: 10, Emacs: 20, Pages: map[int]string{}}},
		{"no Emacs stands", &rmv1.HostProcessesResponse{DaemonPid: 10, EmacsPid: 20}, procmetrics.HostProcesses{Daemon: 10, Pages: map[int]string{}}},
		{"page views name their processes", &rmv1.HostProcessesResponse{DaemonPid: 10, PageProcesses: []*rmv1.HostPageProcess{{Pid: 41, Workspace: "ws-a"}, {Pid: 57, Workspace: "ws-b"}}},
			procmetrics.HostProcesses{Daemon: 10, Pages: map[int]string{41: "ws-a", 57: "ws-b"}}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			var asked []string
			h := &HostPeer{AddrPath: advertised(t, "127.0.0.1:4000\npid=10\n"), Call: scripted(tc.resp, nil, &asked), Log: dlog.NewTestLogger()}

			// Act
			got := h.Processes()

			// Assert
			if !reflect.DeepEqual(got, tc.want) || len(asked) != 1 || asked[0] != "127.0.0.1:4000" {
				t.Fatalf("Processes = %+v asking %v, want %+v from the advertised address", got, asked, tc.want)
			}
		})
	}
}

func TestHostPeerAnswersNoDaemonWhenItCannotAsk(t *testing.T) {
	for _, tc := range []struct {
		name    string
		payload string
		err     error
		level   string
		message string
	}{
		{"no advertisement", "", nil, "info", "no daemon is advertised; the daemon and Emacs are not measured until one is"},
		{"an advertisement naming no address", "\npid=10\n", nil, "info", "no daemon is advertised; the daemon and Emacs are not measured until one is"},
		{"a daemon that does not answer", "127.0.0.1:4000\n", errors.New("connection refused"), "error", "the daemon did not answer its processes; the daemon and Emacs are not measured until it does"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			var asked []string
			path := filepath.Join(t.TempDir(), "daemon.addr")
			if tc.payload != "" {
				path = advertised(t, tc.payload)
			}
			log := dlog.NewTestLogger()
			h := &HostPeer{AddrPath: path, Call: scripted(&rmv1.HostProcessesResponse{DaemonPid: 10}, tc.err, &asked), Log: log}

			// Act
			got := h.Processes()

			// Assert
			if !reflect.DeepEqual(got, procmetrics.HostProcesses{}) {
				t.Fatalf("Processes = %+v, want none", got)
			}
			rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: tc.level, Operation: opHost, Message: tc.message})
			if !ok || rec.Context["addr_path"] != path || rec.Context["cause"] == "" || len(log.Records()) != 1 {
				t.Fatalf("records = %+v, want the one %s record with its path and cause", log.Records(), tc.level)
			}
		})
	}
}

func TestHostPeerRecordsOnlyEachChange(t *testing.T) {
	// Arrange
	var asked []string
	log := dlog.NewTestLogger()
	fail := errors.New("refused")
	err := &fail
	call := func(context.Context, string) (*rmv1.HostProcessesResponse, error) {
		asked = append(asked, "")
		if *err != nil {
			return nil, *err
		}
		return &rmv1.HostProcessesResponse{DaemonPid: 1}, nil
	}
	h := &HostPeer{AddrPath: advertised(t, "127.0.0.1:1\n"), Call: call, Log: log}

	// Act
	h.Processes()
	h.Processes()
	*err = nil
	h.Processes()
	h.Processes()

	// Assert
	if n := len(log.Records()); n != 2 || len(asked) != 4 {
		t.Fatalf("%d records over %d asks, want one failure and one recovery: %+v", n, len(asked), log.Records())
	}
}

func TestHostBoundIsThreeTimesTheMeasuredBootToServing(t *testing.T) {
	// Arrange: the worst production boot measured from process start to serving.
	measured := measuredBootToServing

	// Act
	ratio := float64(HostBound) / float64(measured)

	// Assert: a bound under twice the boot fires on a booting daemon; one over
	// three times it holds a sample on a dead daemon for longer than the
	// measurement warrants.
	if ratio < 2 || ratio > 3 {
		t.Fatalf("HostBound = %s, %.2fx the measured boot %s; want two to three times", HostBound, ratio, measured)
	}
	if HostBound < 5039*time.Millisecond {
		t.Fatalf("HostBound = %s is under the worst measured boot to serving", HostBound)
	}
}
