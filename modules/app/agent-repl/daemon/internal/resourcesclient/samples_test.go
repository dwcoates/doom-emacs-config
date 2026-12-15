package resourcesclient

import (
	"errors"
	"maps"
	"reflect"
	"testing"
	"time"

	"connectrpc.com/connect"

	rmv1 "agentrepl/proto/resourcemanager/v1"
)

func TestProcessesTranslatesTheSampleOneToOne(t *testing.T) {
	for _, tc := range []struct {
		name        string
		snap        *rmv1.SnapshotResponse
		want        Snapshot
		wantSampled bool
	}{
		{"before the first sample", &rmv1.SnapshotResponse{}, Snapshot{}, false},
		{"a sample", &rmv1.SnapshotResponse{ProcessesSampled: true, Footprints: []*rmv1.GroupFootprint{
			{Process: "daemon", Bytes: 10}, {Process: "shim", Workspace: "ws1", Bytes: 20},
		}}, Snapshot{Footprints: map[Group]uint64{{Process: "daemon"}: 10, {Process: "shim", Workspace: "ws1"}: 20}}, true},
		{"a failed listing", &rmv1.SnapshotResponse{ProcessesSampled: true, ProcessesFailed: "sysctl refused"}, Snapshot{Failed: errors.New("sysctl refused")}, true},
	} {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			c, _ := served(t, &fakeService{snap: tc.snap})

			// Act
			got, sampled := c.Processes().Latest()

			// Assert
			if sampled != tc.wantSampled || !reflect.DeepEqual(got.Footprints, tc.want.Footprints) || errString(got.Failed) != errString(tc.want.Failed) {
				t.Fatalf("Latest = (%+v, %v), want (%+v, %v)", got, sampled, tc.want, tc.wantSampled)
			}
		})
	}
}

func TestAnUnreachableServiceIsAFailedProcessSample(t *testing.T) {
	c, _ := served(t, &fakeService{err: connect.NewError(connect.CodeUnavailable, errors.New("down"))})

	got, sampled := c.Processes().Latest()

	if !sampled || !errors.Is(got.Failed, ErrUnavailable) {
		t.Fatalf("Latest = (%+v, %v), want a failed sample naming the unavailable service", got, sampled)
	}
}

func TestWebTranslatesTheReadingOneToOne(t *testing.T) {
	at := time.UnixMicro(1_700_000_000_000_000)
	for _, tc := range []struct {
		name     string
		svc      *fakeService
		want     WebReading
		wantRead bool
	}{
		{"before the first reading", &fakeService{snap: &rmv1.SnapshotResponse{}}, WebReading{}, false},
		{"a reading", &fakeService{snap: &rmv1.SnapshotResponse{WebSampled: true, Web: &rmv1.WebFootprint{AtUnixMicros: at.UnixMicro(), Processes: 3, LargestBytes: 99,
			ProcessFootprints: []*rmv1.WebFootprintProcess{{Pid: 41, Bytes: 99}, {Pid: 57, Bytes: 12}}}}},
			WebReading{At: at, Processes: 3, LargestBytes: 99, Footprints: map[int]int64{41: 99, 57: 12}}, true},
		{"an unreachable service", &fakeService{err: connect.NewError(connect.CodeUnavailable, errors.New("down"))}, WebReading{}, false},
	} {
		t.Run(tc.name, func(t *testing.T) {
			c, _ := served(t, tc.svc)

			got, read := c.Web().Latest()

			if read != tc.wantRead || !got.At.Equal(tc.want.At) || got.Processes != tc.want.Processes || got.LargestBytes != tc.want.LargestBytes || !maps.Equal(got.Footprints, tc.want.Footprints) {
				t.Fatalf("Latest = (%+v, %v), want (%+v, %v)", got, read, tc.want, tc.wantRead)
			}
		})
	}
}

func errString(err error) string {
	if err == nil {
		return ""
	}
	return err.Error()
}
