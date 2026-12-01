// Package newsdigestrpc is the news digest service's Connect surface
// (newsdigest.v1.NewsDigest). The service (cmd/agent-repl-newsdigest) owns the
// digest (internal/newsdigest); the daemon's client (internal/newsdigestfront)
// follows the standing digest and passes the dismissal, the refresh and the
// redisplay through. This package imports no core proto: the service's
// closure holds only newsdigest.v1.
package newsdigestrpc

import (
	"context"
	"errors"
	"net"
	"net/http"

	"connectrpc.com/connect"

	newsdigestv1 "agentrepl/proto/newsdigest/v1"
	"agentrepl/proto/newsdigest/v1/newsdigestv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cserver"
	"agent-repld/internal/inflight"
	"agent-repld/internal/publish"
	"agent-repld/internal/servicemain"
)

// EnvSocket overrides the service socket's default path, so a test harness
// can point the daemon and the service at a private socket without editing a
// command line. The daemon's --newsdigest-socket beats it.
const EnvSocket = "AGENT_REPL_NEWS_DIGEST_SOCKET"

// errDraining refuses a watch asked of a server that is shutting down.
var errDraining = errors.New("newsdigestrpc: the news digest service is shutting down")

// Operations every record of this package carries.
const (
	opServe  = "daemon.newsdigestrpc.serve"
	opWatch  = "daemon.newsdigestrpc.watch"
	opFailed = "daemon.newsdigestrpc.failed"
)

// Digest is the slice of the digest (internal/newsdigest.Digester) the
// service serves.
type Digest interface {
	// Dismiss takes the standing digest down; an error is the store failing.
	Dismiss(ctx context.Context, req *newsdigestv1.DismissDigestRequest) (*newsdigestv1.DismissDigestResponse, error)
	// Refresh makes a digest now; an error is a failure outside the
	// contract's arms.
	Refresh(ctx context.Context) (*newsdigestv1.RefreshDigestResponse, error)
	// Redisplay stands the day's dismissed digest again; an error is the
	// store failing.
	Redisplay(ctx context.Context) error
	// Topic is the standing's publication.
	Topic() *publish.Topic[*newsdigestv1.WatchDigestResponse]
}

// Server serves newsdigest.v1.NewsDigest over Connect.
//
// LOGGING OWNERSHIP. The digest records every run, dismiss and redisplay
// where it happens, with its cause. This layer records only a watch's end (at
// DEBUG) and the failure answer it makes of an error the digest returned (at
// ERROR, so the answer is in the shared log beside the digest's own record).
type Server struct {
	digest Digest
	log    dlog.Logger
	// h2c serves the handler, tracks every connection and ends every standing
	// watch at Shutdown (internal/h2cserver).
	h2c *h2cserver.Server
}

var _ newsdigestv1connect.NewsDigestHandler = (*Server)(nil)

// NewServer builds a Server over the digest. Both arguments are required.
func NewServer(digest Digest, log dlog.Logger) *Server {
	if digest == nil || log == nil {
		panic("newsdigestrpc: a digest and a logger are required")
	}
	s := &Server{digest: digest, log: log}
	mux := http.NewServeMux()
	path, handler := newsdigestv1connect.NewNewsDigestHandler(s)
	mux.Handle(path, handler)
	s.h2c = h2cserver.New(mux, servicemain.ReadHeaderTimeout, nil)
	return s
}

// Serve serves on ln until Shutdown; it returns http.ErrServerClosed then.
func (s *Server) Serve(ln net.Listener) error { return s.h2c.Serve(ln) }

// Shutdown ends every standing watch in flight, whose watcher watches again,
// and drains the remaining requests within ctx.
func (s *Server) Shutdown(ctx context.Context) error { return s.h2c.Shutdown(ctx) }

// WatchDigest sends the standing digest, then every change, until the caller
// goes away.
func (s *Server) WatchDigest(
	ctx context.Context,
	_ *connect.Request[newsdigestv1.WatchDigestRequest],
	stream *connect.ServerStream[newsdigestv1.WatchDigestResponse],
) error {
	// A watch asked of a draining server is refused with Unavailable, so its
	// caller reopens on the service that replaces this one rather than reading
	// an empty stream as a service that stands nothing.
	select {
	case <-s.h2c.Draining():
		return connect.NewError(connect.CodeUnavailable, errDraining)
	default:
	}
	ctx, cancel := context.WithCancel(ctx)
	defer cancel()
	inflight.Standing(func() {
		select {
		case <-s.h2c.Draining():
			cancel()
		case <-ctx.Done():
		}
	})
	for standing := range s.digest.Topic().Subscribe(ctx) {
		if err := stream.Send(standing); err != nil {
			s.log.Debug(opWatch, "a digest watch ended: its caller is gone", dlog.Context{"cause": err.Error()})
			return err
		}
	}
	return nil
}

// DismissDigest takes the standing digest down for every watcher.
func (s *Server) DismissDigest(
	ctx context.Context,
	req *connect.Request[newsdigestv1.DismissDigestRequest],
) (*connect.Response[newsdigestv1.DismissDigestResponse], error) {
	resp, err := s.digest.Dismiss(ctx, req.Msg)
	if err != nil {
		s.log.Error(opFailed, "the news digest could not be dismissed", dlog.Context{"digest": req.Msg.GetId().GetValue(), "cause": err.Error()})
		resp = &newsdigestv1.DismissDigestResponse{Result: &newsdigestv1.DismissDigestResponse_Error{
			Error: &newsdigestv1.DismissDigestError{Cause: &newsdigestv1.DismissDigestError_Failed{
				Failed: &newsdigestv1.DismissDigestFailed{Reason: err.Error()},
			}},
		}}
	}
	return connect.NewResponse(resp), nil
}

// RedisplayDigest stands the day's dismissed digest again.
func (s *Server) RedisplayDigest(
	ctx context.Context,
	_ *connect.Request[newsdigestv1.RedisplayDigestRequest],
) (*connect.Response[newsdigestv1.RedisplayDigestResponse], error) {
	if err := s.digest.Redisplay(ctx); err != nil {
		s.log.Error(opFailed, "the news digest could not be redisplayed", dlog.Context{"cause": err.Error()})
		return connect.NewResponse(&newsdigestv1.RedisplayDigestResponse{Result: &newsdigestv1.RedisplayDigestResponse_Error{
			Error: &newsdigestv1.RedisplayDigestError{Cause: &newsdigestv1.RedisplayDigestError_Failed{
				Failed: &newsdigestv1.RedisplayDigestFailed{Reason: err.Error()},
			}},
		}}), nil
	}
	return connect.NewResponse(&newsdigestv1.RedisplayDigestResponse{Result: &newsdigestv1.RedisplayDigestResponse_Success{
		Success: &newsdigestv1.RedisplayDigestSuccess{},
	}}), nil
}

// RefreshDigest makes a digest now.
func (s *Server) RefreshDigest(
	ctx context.Context,
	_ *connect.Request[newsdigestv1.RefreshDigestRequest],
) (*connect.Response[newsdigestv1.RefreshDigestResponse], error) {
	resp, err := s.digest.Refresh(ctx)
	if err != nil {
		s.log.Error(opFailed, "a news digest refresh failed outside the contract's arms", dlog.Context{"cause": err.Error()})
		resp = &newsdigestv1.RefreshDigestResponse{Result: &newsdigestv1.RefreshDigestResponse_Error{
			Error: &newsdigestv1.RefreshDigestError{Cause: &newsdigestv1.RefreshDigestError_Failed{
				Failed: &newsdigestv1.RefreshDigestFailed{Reason: err.Error()},
			}},
		}}
	}
	return connect.NewResponse(resp), nil
}
