package webfootprint

import (
	"context"
	"errors"
	"reflect"
	"testing"
	"time"

	"zettel/daemon/internal/clock/clocktest"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/procmetrics"
)

// now is the sampler's clock; every fixture process started relative to it.
var now = time.Unix(1_000_000, 0)

// fakeReader is a scripted kernel.
type fakeReader struct {
	ids      map[int]procmetrics.Identity
	usage    map[int]procmetrics.Usage
	pidsErr  error
	idErr    map[int]error
	usageErr map[int]error
	// platform is the kernel's rules, Darwin unless a test sets them.
	platform *procmetrics.Platform
}

func (f *fakeReader) PIDs() ([]int, error) {
	if f.pidsErr != nil {
		return nil, f.pidsErr
	}
	var out []int
	for pid := range f.ids {
		out = append(out, pid)
	}
	return out, nil
}

func (f *fakeReader) Identity(pid int) (procmetrics.Identity, error) {
	if err := f.idErr[pid]; err != nil {
		return procmetrics.Identity{}, err
	}
	return f.ids[pid], nil
}

func (f *fakeReader) Usage(pid int) (procmetrics.Usage, error) {
	if err := f.usageErr[pid]; err != nil {
		return procmetrics.Usage{}, err
	}
	return f.usage[pid], nil
}

func (f *fakeReader) Platform() procmetrics.Platform {
	if f.platform == nil {
		return procmetrics.Darwin
	}
	return *f.platform
}
func (f *fakeReader) Args(int) ([]string, error)            { return nil, procmetrics.ErrGone }
func (f *fakeReader) Host(string) (procmetrics.Host, error) { return procmetrics.Host{}, nil }

func webContent(pid int, age time.Duration) procmetrics.Identity {
	return procmetrics.Identity{PID: pid, Name: procmetrics.Darwin.WebContentName, StartUnixMicros: now.Add(-age).UnixMicro()}
}

// fakePeer answers the daemon's page view processes.
type fakePeer map[int]string

func (f fakePeer) Processes() procmetrics.HostProcesses { return procmetrics.HostProcesses{Pages: f} }

func newSampler(t *testing.T, r *fakeReader) (*Sampler, *dlog.TestLogger) {
	t.Helper()
	return newSamplerWith(t, r, fakePeer{})
}

func newSamplerWith(t *testing.T, r *fakeReader, peer procmetrics.DaemonPeer) (*Sampler, *dlog.TestLogger) {
	t.Helper()
	log := dlog.NewTestLogger()
	s, err := New(Deps{Reader: r, Clock: clocktest.New(now), Log: log, Peer: peer})
	if err != nil {
		t.Fatalf("New: %v", err)
	}
	return s, log
}

func TestSampleRecordsEveryProcessLargestFirst(t *testing.T) {
	// Arrange
	s, log := newSampler(t, &fakeReader{
		ids: map[int]procmetrics.Identity{
			1: webContent(1, time.Minute),
			2: webContent(2, 2*time.Minute),
			3: {PID: 3, Name: "cfprefsd"},
		},
		usage: map[int]procmetrics.Usage{
			1: {FootprintBytes: 1 << 20, ResidentBytes: 1 << 20},
			2: {FootprintBytes: 10 << 30, ResidentBytes: 2 << 20},
		},
	})

	// Act
	s.Sample(context.Background())

	// Assert
	r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op})
	if !ok {
		t.Fatalf("records = %+v, want the sample at INFO", log.Records())
	}
	procs := r.Context["processes"].([]map[string]any)
	if r.Context["largest_footprint_mb"] != int64(10240) || len(procs) != 2 || procs[0]["pid"] != 2 {
		t.Fatalf("context = %+v, want pid 2 first at 10240 MB", r.Context)
	}
	if procs[0]["resident_mb"] != int64(2) || procs[0]["elapsed"] != "02:00" {
		t.Fatalf("pid 2 = %+v, want 2 MB resident and 02:00 elapsed", procs[0])
	}
}

func TestSampleNamesThePageEachProcessHolds(t *testing.T) {
	// Arrange
	s, log := newSamplerWith(t, &fakeReader{
		ids:   map[int]procmetrics.Identity{41: webContent(41, time.Minute), 57: webContent(57, time.Minute)},
		usage: map[int]procmetrics.Usage{41: {FootprintBytes: 600 << 20}, 57: {FootprintBytes: 300 << 20}},
	}, fakePeer{41: "ws-a"})

	// Act
	s.Sample(context.Background())

	// Assert
	r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op})
	if !ok {
		t.Fatalf("records = %+v, want the sample at INFO", log.Records())
	}
	procs := r.Context["processes"].([]map[string]any)
	if procs[0]["pid"] != 41 || procs[0]["workspace"] != "ws-a" {
		t.Fatalf("pid 41 = %+v, want it named ws-a's page", procs[0])
	}
	if _, named := procs[1]["workspace"]; named {
		t.Fatalf("pid 57 = %+v, want no workspace for a process no page view claims", procs[1])
	}
	reading, _ := s.Latest()
	if len(reading.Footprints) != 2 || reading.Footprints[0] != (Process{PID: 41, FootprintBytes: 600 << 20, Elapsed: "01:00", Workspace: "ws-a"}) {
		t.Fatalf("reading = %+v, want every process, largest first, with its page", reading.Footprints)
	}
}

func TestSampleOnLinuxReadsWebKitGTKsWebContentProcess(t *testing.T) {
	// Arrange
	linux := procmetrics.Linux
	s, log := newSampler(t, &fakeReader{
		platform: &linux,
		ids: map[int]procmetrics.Identity{
			1: {PID: 1, Name: "WebKitWebProcess", StartUnixMicros: now.Add(-time.Minute).UnixMicro()},
			2: webContent(2, time.Minute),
		},
		usage: map[int]procmetrics.Usage{1: {FootprintBytes: 3 << 20}, 2: {FootprintBytes: 9 << 20}},
	})

	// Act
	s.Sample(context.Background())

	// Assert
	r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op})
	if !ok {
		t.Fatalf("records = %+v, want the sample at INFO", log.Records())
	}
	procs := r.Context["processes"].([]map[string]any)
	if len(procs) != 1 || procs[0]["pid"] != 1 || r.Context["largest_footprint_mb"] != int64(3) {
		t.Fatalf("context = %+v, want only pid 1 at 3 MB", r.Context)
	}
}

func TestSampleWithNoWebContentProcessRecordsAnEmptySample(t *testing.T) {
	// Arrange
	s, log := newSampler(t, &fakeReader{ids: map[int]procmetrics.Identity{412: {PID: 412, Name: "cfprefsd"}}})

	// Act
	s.Sample(context.Background())

	// Assert
	r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op})
	if !ok || r.Context["largest_footprint_mb"] != int64(0) {
		t.Fatalf("records = %+v, want an empty sample at INFO", log.Records())
	}
}

func TestSampleLeavesOutAProcessThatExitedWhileRead(t *testing.T) {
	// Arrange
	s, log := newSampler(t, &fakeReader{
		ids:      map[int]procmetrics.Identity{1: webContent(1, time.Minute), 2: webContent(2, time.Minute)},
		usage:    map[int]procmetrics.Usage{1: {FootprintBytes: 1 << 20}},
		usageErr: map[int]error{2: procmetrics.ErrGone},
	})

	// Act
	s.Sample(context.Background())

	// Assert
	r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op})
	if !ok {
		t.Fatalf("records = %+v, want the sample at INFO", log.Records())
	}
	if _, failed := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: op}); failed {
		t.Fatalf("an exited process was recorded as a failure")
	}
	if procs := r.Context["processes"].([]map[string]any); len(procs) != 1 || procs[0]["pid"] != 1 {
		t.Fatalf("processes = %+v, want only the live one", procs)
	}
}

func TestSampleRecordsAReadFailureAtErrorAndSkipsTheSample(t *testing.T) {
	denied := errors.New("operation not permitted")
	tests := []struct {
		name    string
		reader  *fakeReader
		message string
	}{
		{name: "the listing fails", reader: &fakeReader{pidsErr: denied}, message: "could not list the web content processes"},
		{
			name:    "an identity read fails",
			reader:  &fakeReader{ids: map[int]procmetrics.Identity{1: webContent(1, time.Minute)}, idErr: map[int]error{1: denied}},
			message: "could not list the web content processes",
		},
		{
			name:    "a footprint read fails",
			reader:  &fakeReader{ids: map[int]procmetrics.Identity{1: webContent(1, time.Minute)}, usageErr: map[int]error{1: denied}},
			message: "could not read a web content process's footprint",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := newSampler(t, tt.reader)

			// Act
			s.Sample(context.Background())

			// Assert
			r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: op, Message: tt.message})
			if !ok || r.Context["cause"] == "" {
				t.Fatalf("records = %+v, want %q at ERROR with its cause", log.Records(), tt.message)
			}
			if _, sampled := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op}); sampled {
				t.Fatalf("a failed sample was still recorded at INFO")
			}
		})
	}
}

func TestFormatElapsed(t *testing.T) {
	tests := []struct {
		d    time.Duration
		want string
	}{
		{d: 59 * time.Second, want: "00:59"},
		{d: time.Hour + 2*time.Minute + 3*time.Second, want: "01:02:03"},
		{d: 25*time.Hour + 30*time.Second, want: "1-01:00:30"},
		{d: -time.Second, want: "00:00"},
	}
	for _, tt := range tests {
		t.Run(tt.want, func(t *testing.T) {
			// Act / Assert
			if got := FormatElapsed(tt.d); got != tt.want {
				t.Fatalf("FormatElapsed(%v) = %q, want %q", tt.d, got, tt.want)
			}
		})
	}
}

func TestNewRefusesAMissingCollaborator(t *testing.T) {
	tests := []struct {
		name string
		deps Deps
	}{
		{name: "no reader", deps: Deps{Clock: clocktest.New(now), Log: dlog.NewTestLogger(), Peer: fakePeer{}}},
		{name: "no daemon peer", deps: Deps{Reader: &fakeReader{}, Clock: clocktest.New(now), Log: dlog.NewTestLogger()}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			_, err := New(tt.deps)

			// Assert
			if err == nil {
				t.Fatalf("New accepted a sampler with %s", tt.name)
			}
		})
	}
}

func TestLatestAnswersNothingBeforeTheFirstSample(t *testing.T) {
	// Arrange
	s, _ := newSampler(t, &fakeReader{})

	// Act
	_, ok := s.Latest()

	// Assert
	if ok {
		t.Fatal("Latest answered a reading before any sample")
	}
}

func TestLatestAnswersTheLastSamplesLargestFootprint(t *testing.T) {
	// Arrange
	s, _ := newSampler(t, &fakeReader{
		ids:   map[int]procmetrics.Identity{1: webContent(1, time.Minute), 2: webContent(2, time.Minute)},
		usage: map[int]procmetrics.Usage{1: {FootprintBytes: 1 << 20}, 2: {FootprintBytes: 10 << 30}},
	})

	// Act
	s.Sample(context.Background())
	got, ok := s.Latest()

	// Assert
	want := Reading{At: now, Processes: 2, LargestBytes: 10 << 30, Footprints: []Process{
		{PID: 2, FootprintBytes: 10 << 30, Elapsed: "01:00"}, {PID: 1, FootprintBytes: 1 << 20, Elapsed: "01:00"},
	}}
	if !ok || !reflect.DeepEqual(got, want) {
		t.Fatalf("Latest = (%+v, %v), want (%+v, true)", got, ok, want)
	}
}

func TestLatestKeepsTheEarlierReadingWhenASampleFails(t *testing.T) {
	// Arrange
	r := &fakeReader{
		ids:   map[int]procmetrics.Identity{1: webContent(1, time.Minute)},
		usage: map[int]procmetrics.Usage{1: {FootprintBytes: 1 << 20}},
	}
	s, _ := newSampler(t, r)
	s.Sample(context.Background())
	r.pidsErr = errors.New("sysctl refused")

	// Act
	s.Sample(context.Background())
	got, ok := s.Latest()

	// Assert
	if !ok || got.LargestBytes != 1<<20 {
		t.Fatalf("Latest = (%+v, %v), want the earlier reading kept", got, ok)
	}
}
