package resourcesclient

import (
	"context"
	"errors"
	"time"
)

// Group is a process group the service measures: the daemon's spelling of
// resourcemanager.v1.GroupFootprint's key.
type Group struct {
	Process   string
	Workspace string
}

// Snapshot is one process sample's physical footprint per group: what the
// rail's memory popups draw.
type Snapshot struct {
	// Footprints holds every group a live process was in, summed.
	Footprints map[Group]uint64
	// Failed is set when the sample measured nothing: the service could not
	// list the host's processes, or the daemon could not reach the service.
	Failed error
}

// WebReading is one web-content sample: when it was read, how many web
// content processes the host ran, the largest one's footprint, and every
// process's footprint by pid.
type WebReading struct {
	At           time.Time
	Processes    int
	LargestBytes int64
	Footprints   map[int]int64
}

// Processes is the memory popups' view of the service's process sample.
type Processes struct{ c *Client }

// Processes answers the client's process sample view.
func (c *Client) Processes() Processes { return Processes{c: c} }

// Latest answers the service's latest process sample, false before its first.
// A service the daemon cannot reach is a sample that failed, already
// recorded, so the popup says the measure failed rather than drawing nothing.
func (p Processes) Latest() (Snapshot, bool) {
	resp, err := p.c.Snapshot(context.Background())
	if err != nil {
		return Snapshot{Failed: err}, true
	}
	if !resp.GetProcessesSampled() {
		return Snapshot{}, false
	}
	if failed := resp.GetProcessesFailed(); failed != "" {
		return Snapshot{Failed: errors.New(failed)}, true
	}
	out := Snapshot{Footprints: make(map[Group]uint64, len(resp.GetFootprints()))}
	for _, f := range resp.GetFootprints() {
		out.Footprints[Group{Process: f.GetProcess(), Workspace: f.GetWorkspace()}] += f.GetBytes()
	}
	return out, true
}

// Web is the stall beat's view of the service's web-content sample.
type Web struct{ c *Client }

// Web answers the client's web-content sample view.
func (c *Client) Web() Web { return Web{c: c} }

// Latest answers the last web-content sample that read every process, false
// before one has, and false when the service could not be reached (already
// recorded): the stall beat then states no footprint beside the pages it
// names.
func (w Web) Latest() (WebReading, bool) {
	resp, err := w.c.Snapshot(context.Background())
	if err != nil || !resp.GetWebSampled() {
		return WebReading{}, false
	}
	web := resp.GetWeb()
	footprints := make(map[int]int64, len(web.GetProcessFootprints()))
	for _, p := range web.GetProcessFootprints() {
		footprints[int(p.GetPid())] = p.GetBytes()
	}
	return WebReading{At: time.UnixMicro(web.GetAtUnixMicros()), Processes: int(web.GetProcesses()), LargestBytes: web.GetLargestBytes(), Footprints: footprints}, true
}
