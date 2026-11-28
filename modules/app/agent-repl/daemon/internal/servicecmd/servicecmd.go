// Package servicecmd is what every auxiliary service command of this module
// (cmd/agent-repl-wifi, cmd/agent-repl-resources) does the same way: take its
// listener, report its build, record its metrics surface's decisions and wait
// out its loops. Each service names itself once (Service), so its records,
// its refusals and its build report carry its own names.
//
// It reaches no core proto, so it sits in every service's closure.
package servicecmd

import (
	"fmt"
	"net"
	"os"
	"sync"
	"time"

	"agentrepl/logging/buildreport"
	"agentrepl/logging/logsite"
	"agentrepl/logging/singletonsocket"
	"agentrepl/logging/sockethold"

	"agent-repld/internal/dlog"
	"agent-repld/internal/inflight"
)

// Service names one service command.
type Service struct {
	// Program is the binary's name, which leads every refusal
	// ("agent-repl-wifi: ...").
	Program string
	// Op is the service's operation; its records carry Op plus ".listen",
	// ".buildreport" and ".metrics".
	Op string
	// Report is the build report's service name (buildreport.Service*).
	Report string
	// HolderSocket is the name of the listener its socket holder keeps.
	HolderSocket string
	// Probe bounds the dial that decides whether an existing socket has a
	// live service behind it, when the service binds its own socket.
	Probe time.Duration
}

// Where is where a service serves: an inherited listener (ListenFD >= 0), its
// socket holder's (Holder), else Socket bound itself.
type Where struct {
	Socket   string
	Holder   string
	ListenFD int
}

// Listen answers the listener the service serves on: the inherited socket (a
// harness's), else the one its socket holder hands it, else the socket bound
// as the host's one service. A failure is recorded before it is answered.
func (s Service) Listen(w Where, log dlog.Logger) (net.Listener, error) {
	op := s.Op + ".listen"
	switch {
	case w.ListenFD >= 0:
		file := os.NewFile(uintptr(w.ListenFD), s.Program+"-listener")
		defer func() { _ = file.Close() }()
		ln, err := net.FileListener(file)
		if err != nil {
			log.Error(op, "the inherited listener could not be opened", dlog.Context{"fd": w.ListenFD, "cause": err.Error()})
			return nil, fmt.Errorf("%s: --listen-fd %d: %w", s.Program, w.ListenFD, err)
		}
		log.Info(op, "serving on the inherited listener", dlog.Context{"fd": w.ListenFD})
		return ln, nil
	case w.Holder != "":
		ln, took, err := sockethold.TakeTimed(sockethold.Take, w.Holder, s.HolderSocket)
		if err != nil {
			log.Error(op, "the service could not take its listener from the socket holder within {bound} after {elapsed}", dlog.Context{
				"holder": w.Holder, "name": s.HolderSocket, "bound": sockethold.TakeBound.String(), "measured": sockethold.TakeMeasured.String(), "elapsed": took.String(), "cause": err.Error()})
			return nil, fmt.Errorf("%s: take the %q listener from the holder %s: %w", s.Program, s.HolderSocket, w.Holder, err)
		}
		log.Info(op, "took its listener from the socket holder in {elapsed}", dlog.Context{"holder": w.Holder, "name": s.HolderSocket, "elapsed": took.String()})
		return ln, nil
	default:
		ln, _, err := singletonsocket.Listen(w.Socket, s.Probe)
		if err != nil {
			log.Error(op, "binding the service socket failed", dlog.Context{"socket": w.Socket, "cause": err.Error()})
			return nil, fmt.Errorf("%s: bind %s: %w", s.Program, w.Socket, err)
		}
		log.Info(op, "serving on its own socket", dlog.Context{"socket": w.Socket})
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
	if err := buildreport.Write(dir, s.Report, report); err != nil {
		log.Error(op, "the service failed to write its build report", dlog.Context{"cause": err.Error(), "dir": dir})
		return
	}
	log.Info(op, "the service reported its build", dlog.Context{"build": report.Build, "path": buildreport.Path(dir, s.Report)})
}

// MetricsRecord is the service's canonical logger as the metrics surface
// records its decisions through it: a metrics.Record, spelled by its shape so
// this package does not pull the metrics module (and Prometheus) into every
// module that links a service's client.
func (s Service) MetricsRecord(log dlog.Logger) func(level string, message logsite.Message, values map[string]any) {
	op := s.Op + ".metrics"
	return func(level string, message logsite.Message, values map[string]any) {
		log.Log(level, op, message, dlog.Context(values))
	}
}

// WaitFor answers whether wg finished within bound.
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
