// Package servicemain is what every auxiliary service's command does the same
// way (services/AGENTS.md, "An auxiliary service is isolated from the
// daemon"): take its listener, report its build, record its metrics surface's
// decisions, serve its Connect server over h2c, and run and stop its loops.
// It names no proto, so any service's closure may link it.
package servicemain

import (
	"context"
	"errors"
	"fmt"
	"net"
	"net/http"
	"os"
	"sync"
	"time"

	"agentrepl/logging/buildreport"
	"agentrepl/logging/logsite"

	"agent-repld/internal/dlog"
	"agent-repld/internal/inflight"
	"agentrepl/logging/singletonsocket"
	"agentrepl/logging/sockethold"
)

// Service names one auxiliary service to the shared steps.
type Service struct {
	// Program is the binary's name, which every returned error opens with.
	Program string
	// Op is the prefix of the operations its records carry: OP.listen and
	// OP.buildreport.
	Op string
	// HolderSocket is the name its socket holder holds its socket under.
	HolderSocket string
	// Build is its build report's service name (buildreport.Service*).
	Build string
	// ProbeTimeout bounds the probe of a socket path another service may
	// hold, when the service binds its own.
	ProbeTimeout time.Duration
}

// Listener is where a service takes its listener from, first match wins: an
// inherited descriptor (FD >= 0, a harness's), its socket holder (Holder set),
// else Socket bound as the host's one service.
type Listener struct {
	Socket string
	Holder string
	FD     int
}

// Listen answers the listener L names. A failure is recorded before it is
// answered.
func (s Service) Listen(l Listener, log dlog.Logger) (net.Listener, error) {
	op := s.Op + ".listen"
	switch {
	case l.FD >= 0:
		file := os.NewFile(uintptr(l.FD), s.Program+"-listener")
		defer func() { _ = file.Close() }()
		ln, err := net.FileListener(file)
		if err != nil {
			log.Error(op, "the inherited listener could not be opened", dlog.Context{"fd": l.FD, "cause": err.Error()})
			return nil, fmt.Errorf("%s: --listen-fd %d: %w", s.Program, l.FD, err)
		}
		log.Info(op, "serving on the inherited listener", dlog.Context{"fd": l.FD})
		return ln, nil
	case l.Holder != "":
		ln, took, err := sockethold.TakeTimed(sockethold.Take, l.Holder, s.HolderSocket)
		if err != nil {
			log.Error(op, "the service could not take its listener from the socket holder within {bound} after {elapsed}", dlog.Context{
				"holder": l.Holder, "name": s.HolderSocket, "bound": sockethold.TakeBound.String(), "measured": sockethold.TakeMeasured.String(), "elapsed": took.String(), "cause": err.Error()})
			return nil, fmt.Errorf("%s: take the %q listener from the holder %s: %w", s.Program, s.HolderSocket, l.Holder, err)
		}
		log.Info(op, "took its listener from the socket holder in {elapsed}", dlog.Context{"holder": l.Holder, "name": s.HolderSocket, "elapsed": took.String()})
		return ln, nil
	default:
		ln, _, err := singletonsocket.Listen(l.Socket, s.ProbeTimeout)
		if err != nil {
			log.Error(op, "binding the service socket failed", dlog.Context{"socket": l.Socket, "cause": err.Error()})
			return nil, fmt.Errorf("%s: bind %s: %w", s.Program, l.Socket, err)
		}
		log.Info(op, "serving on its own socket", dlog.Context{"socket": l.Socket})
		return ln, nil
	}
}

// AnnounceBuild writes the service's own build report, so the daemon's deploy
// can tell whether it runs the fresh build. A failure is recorded and serving
// goes on: a missing report only makes the deploy restart the service.
func (s Service) AnnounceBuild(log dlog.Logger, getenv func(string) string) {
	op := s.Op + ".buildreport"
	report, err := buildreport.Self()
	if err != nil {
		log.Error(op, "the service could not determine its own build", dlog.Context{"cause": err.Error()})
		return
	}
	dir, err := buildreport.ResolveDir(getenv)
	if err != nil {
		log.Error(op, "the service could not resolve its build report directory", dlog.Context{"cause": err.Error()})
		return
	}
	if err := buildreport.Write(dir, s.Build, report); err != nil {
		log.Error(op, "the service failed to write its build report", dlog.Context{"cause": err.Error(), "dir": dir})
		return
	}
	log.Info(op, "the service reported its build", dlog.Context{"build": report.Build, "path": buildreport.Path(dir, s.Build)})
}

// WaitFor answers whether WG finished within BOUND.
func WaitFor(wg *sync.WaitGroup, bound time.Duration) bool {
	done := make(chan struct{})
	inflight.Standing(func() { wg.Wait(); close(done) })
	select {
	case <-done:
		return true
	case <-time.After(bound):
		return false
	}
}

// Server is a service's API server: it serves a listener until it is shut
// down.
type Server interface {
	Serve(ln net.Listener) error
	Shutdown(ctx context.Context) error
}

// Loop is one of a service's background loops. Its end with nil, or with its
// context's cancellation once the service stops, is clean; any other answer
// is its failure, which stops the service.
type Loop struct {
	Name string
	Run  func(context.Context) error
}

// Run is one serving of a service: its server on its listener, its loops,
// and the bounds of its stop.
type Run struct {
	Server   Server
	Listener net.Listener
	// Signals ends the serving on a termination signal.
	Signals <-chan os.Signal
	// Context is the loops' parent context, cancelled for them at the stop;
	// nil is context.Background.
	Context context.Context
	Loops   []Loop
	// ShutdownGrace bounds the drain of in-flight requests, and LoopsGrace
	// the loops' end after it.
	ShutdownGrace, LoopsGrace time.Duration
}

// Serve runs R's loops and serves R until a termination signal, a loop's
// failure or the server's own end, then stops it: the loops' context
// cancelled, in-flight requests drained, the loops awaited. Each stop step is
// timed and recorded, so its bound is re-sized from real stops. It answers
// every failure, each recorded.
func (s Service) Serve(r Run, log dlog.Logger) error {
	op := s.Op
	parent := r.Context
	if parent == nil {
		parent = context.Background()
	}
	ctx, stop := context.WithCancel(parent)
	defer stop()
	var loops sync.WaitGroup
	loopErrs := make(chan error, len(r.Loops))
	for _, l := range r.Loops {
		loops.Add(1)
		// inflight: joined: WaitFor ends the service's stop on the group.
		go func() {
			defer loops.Done()
			err := l.Run(ctx)
			if err == nil || (errors.Is(err, context.Canceled) && ctx.Err() != nil) {
				log.Debug(op, "a service loop ended with its context", dlog.Context{"loop": l.Name})
				return
			}
			log.Error(op, "a service loop ended on a failure", dlog.Context{"loop": l.Name, "cause": err.Error()})
			loopErrs <- fmt.Errorf("%s: loop %s: %w", s.Program, l.Name, err)
		}()
	}
	serveErr := make(chan error, 1)
	inflight.Standing(func() { serveErr <- r.Server.Serve(r.Listener) })

	var result error
	select {
	case sig := <-r.Signals:
		log.Info(op, "received a termination signal", dlog.Context{"signal": sig.String()})
	case result = <-loopErrs:
	case err := <-serveErr:
		if err != nil && !errors.Is(err, http.ErrServerClosed) {
			log.Error(op, "serving ended on a failure", dlog.Context{"cause": err.Error()})
			result = err
		}
	}
	stop()
	drain, cancel := context.WithTimeout(context.Background(), r.ShutdownGrace)
	defer cancel()
	began := time.Now()
	if err := r.Server.Shutdown(drain); err != nil {
		log.Error(op, "draining in-flight requests failed", dlog.Context{"cause": err.Error(), "bound": r.ShutdownGrace.String()})
		result = errors.Join(result, err)
	}
	drained := time.Since(began)
	began = time.Now()
	if !WaitFor(&loops, r.LoopsGrace) {
		log.Error(op, "the service's loops did not end within their bound", dlog.Context{"bound": r.LoopsGrace.String()})
		result = errors.Join(result, fmt.Errorf("%s: the loops did not end in time", s.Program))
	}
	log.Info(op, "the service's stop steps ended", dlog.Context{"drain_us": drained.Microseconds(), "loops_us": time.Since(began).Microseconds()})
	return result
}

// MetricsRecord is the service's canonical logger as its metrics surface
// records its decisions through it, under OP.metrics: a metrics.Record,
// spelled by its shape so this package does not pull the metrics module (and
// Prometheus) into every module that links a service's server.
func (s Service) MetricsRecord(log dlog.Logger) func(level string, message logsite.Message, values map[string]any) {
	op := s.Op + ".metrics"
	return func(level string, message logsite.Message, values map[string]any) {
		log.Log(level, op, message, dlog.Context(values))
	}
}
