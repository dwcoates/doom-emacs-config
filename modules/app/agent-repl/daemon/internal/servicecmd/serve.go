package servicecmd

import (
	"context"
	"errors"
	"fmt"
	"net"
	"net/http"
	"os"
	"sync"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/inflight"
)

// Loop is one of a service's background loops. Its end on the service's stop
// is answered as nil or as the context's cancellation; any other answer is
// its failure, which stops the service.
type Loop struct {
	Name string
	Run  func(context.Context) error
}

// Server is a service's Connect server.
type Server interface {
	Serve(ln net.Listener) error
	Shutdown(ctx context.Context) error
}

// Serve runs LOOPS and SRV on LN until a termination signal on SIGC, a loop's
// failure or SRV's, then stops them: SRV drained within ShutdownGrace and
// the loops ended within StopGrace, each step timed and recorded (the
// "stop steps ended" record) so the bounds are re-sized from real stops. The
// loops run under a context derived from CTX, cancelled at the stop. It
// answers the failure that ended the service, nil after a signal.
func (s Service) Serve(ctx context.Context, log dlog.Logger, sigc <-chan os.Signal, srv Server, ln net.Listener, loops []Loop) error {
	ctx, stop := context.WithCancel(ctx)
	defer stop()
	var running sync.WaitGroup
	loopErrs := make(chan error, len(loops))
	for _, l := range loops {
		running.Add(1)
		// inflight: joined: WaitFor ends the service's stop on the group.
		go func() {
			defer running.Done()
			err := l.Run(ctx)
			if err == nil || (errors.Is(err, context.Canceled) && ctx.Err() != nil) {
				return
			}
			log.Error(s.Op, "a service loop ended on a failure", dlog.Context{"loop": l.Name, "cause": err.Error()})
			loopErrs <- fmt.Errorf("%s: loop %s: %w", s.Program, l.Name, err)
		}()
	}
	serveErr := make(chan error, 1)
	inflight.Standing(func() { serveErr <- srv.Serve(ln) })

	var result error
	select {
	case sig := <-sigc:
		log.Info(s.Op, "received a termination signal", dlog.Context{"signal": sig.String()})
	case result = <-loopErrs:
	case err := <-serveErr:
		if err != nil && !errors.Is(err, http.ErrServerClosed) {
			log.Error(s.Op, "serving ended on a failure", dlog.Context{"cause": err.Error()})
			result = err
		}
	}
	stop()
	drain, cancel := context.WithTimeout(context.Background(), ShutdownGrace)
	defer cancel()
	began := time.Now()
	if err := srv.Shutdown(drain); err != nil {
		log.Error(s.Op, "draining in-flight requests failed", dlog.Context{"cause": err.Error(), "bound": ShutdownGrace.String()})
		result = errors.Join(result, err)
	}
	drained := time.Since(began)
	began = time.Now()
	if !WaitFor(&running, StopGrace) {
		log.Error(s.Op, "the service's loops did not end within their bound", dlog.Context{"bound": StopGrace.String()})
		result = errors.Join(result, fmt.Errorf("%s: the loops did not end in time", s.Program))
	}
	log.Info(s.Op, "the service's stop steps ended", dlog.Context{"drain_us": drained.Microseconds(), "loops_us": time.Since(began).Microseconds()})
	return result
}
