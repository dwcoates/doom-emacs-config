package loginrpc

import (
	"context"
	"sort"
	"sync"

	"github.com/prometheus/client_golang/prometheus"

	loginv1 "agentrepl/proto/login/v1"
)

// FlowsOpenName is the series the Login service serves on its metrics
// surface (metrics.ProgramLogin): how many account roots have a login flow
// open now.
const FlowsOpenName = "agentrepl_login_flows_open"

// Flows is the Login service's feed of account roots' login flows: it is the
// loginpty.Observer, and each WatchFlows connection follows it.
//
// A WATCHER IS GIVEN THE STANDING AND REGISTERED UNDER ONE LOCK, which is what
// makes "the roots open now, then every change after" structural: an opening
// or an ending cannot fall between the standing's snapshot and the watcher's
// registration. Every event is queued and none dropped, so a slow watcher
// costs memory, never a lost ending.
type Flows struct {
	mu       sync.Mutex
	open     map[string]struct{}
	watchers map[*flowWatcher]struct{}
}

// NewFlows builds an empty feed.
func NewFlows() *Flows {
	return &Flows{open: map[string]struct{}{}, watchers: map[*flowWatcher]struct{}{}}
}

// flowWatcher is one connection's queue of events not yet sent.
type flowWatcher struct {
	mu     sync.Mutex
	queue  []*loginv1.WatchFlowsResponse
	notify chan struct{}
}

func (w *flowWatcher) push(event *loginv1.WatchFlowsResponse) {
	w.mu.Lock()
	w.queue = append(w.queue, event)
	w.mu.Unlock()
	select {
	case w.notify <- struct{}{}:
	default:
	}
}

// take answers every queued event, in order, and empties the queue.
func (w *flowWatcher) take() []*loginv1.WatchFlowsResponse {
	w.mu.Lock()
	defer w.mu.Unlock()
	batch := w.queue
	w.queue = nil
	return batch
}

// LoginOpened implements loginpty.Observer.
func (f *Flows) LoginOpened(configDir string) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.open[configDir] = struct{}{}
	event := &loginv1.WatchFlowsResponse{Event: &loginv1.WatchFlowsResponse_Opened{Opened: &loginv1.FlowOpened{ConfigDir: configDir}}}
	for w := range f.watchers {
		w.push(event)
	}
}

// LoginEnded implements loginpty.Observer.
func (f *Flows) LoginEnded(configDir string) {
	f.mu.Lock()
	defer f.mu.Unlock()
	delete(f.open, configDir)
	event := &loginv1.WatchFlowsResponse{Event: &loginv1.WatchFlowsResponse_Ended{Ended: &loginv1.FlowEnded{ConfigDir: configDir}}}
	for w := range f.watchers {
		w.push(event)
	}
}

// Watch registers a watcher whose first event is the standing, and answers
// it with the function that unregisters it.
func (f *Flows) watch() (*flowWatcher, func()) {
	w := &flowWatcher{notify: make(chan struct{}, 1)}
	f.mu.Lock()
	dirs := make([]string, 0, len(f.open))
	for dir := range f.open {
		dirs = append(dirs, dir)
	}
	sort.Strings(dirs)
	w.queue = append(w.queue, &loginv1.WatchFlowsResponse{Event: &loginv1.WatchFlowsResponse_Standing{Standing: &loginv1.FlowsStanding{OpenConfigDirs: dirs}}})
	f.watchers[w] = struct{}{}
	f.mu.Unlock()
	return w, func() {
		f.mu.Lock()
		delete(f.watchers, w)
		f.mu.Unlock()
	}
}

// next waits for the watcher's next batch of events: nil with the context's
// error once ctx ends.
func (w *flowWatcher) next(ctx context.Context) ([]*loginv1.WatchFlowsResponse, error) {
	for {
		if batch := w.take(); len(batch) > 0 {
			return batch, nil
		}
		select {
		case <-w.notify:
		case <-ctx.Done():
			return nil, ctx.Err()
		}
	}
}

// OpenCount answers how many account roots have a login flow open now.
func (f *Flows) OpenCount() int {
	f.mu.Lock()
	defer f.mu.Unlock()
	return len(f.open)
}

// Collectors are the series to register on the service's registry.
func (f *Flows) Collectors() []prometheus.Collector {
	return []prometheus.Collector{prometheus.NewGaugeFunc(prometheus.GaugeOpts{
		Name: FlowsOpenName, Help: "Account roots with a login flow open now.",
	}, func() float64 { return float64(f.OpenCount()) })}
}
