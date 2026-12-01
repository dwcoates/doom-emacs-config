// Package newsdigestfront is the daemon's side of the news digest service
// (cmd/agent-repl-newsdigest, newsdigest.v1.NewsDigest): a PASSTHROUGH. The
// daemon holds no digest logic. It follows the service's standing digest and
// translates it into the frontends' own message (frontend.v1.NewsDigestOverlay
// inside agentrepl.v1.NewsDigestStanding), and passes the dismissal, the refresh
// and the redisplay through, each translated one to one. The service imports no
// core proto; every translation is here, and every one has a unit test.
package newsdigestfront

import (
	"context"
	"errors"
	"fmt"
	"net/http"
	"time"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	newsdigestv1 "agentrepl/proto/newsdigest/v1"
	"agentrepl/proto/newsdigest/v1/newsdigestv1connect"

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cclient"
	"agent-repld/internal/publish"
)

// EnvSocket overrides the service socket's default path (the service's own
// constant, newsdigestrpc.EnvSocket, spells the same name): the daemon's
// --newsdigest-socket beats it. It is stated here too so the daemon's closure
// never imports the service's server.
const EnvSocket = "AGENT_REPL_NEWS_DIGEST_SOCKET"

// Operations the client's records carry.
const (
	opDismiss   = "daemon.newsdigestfront.dismiss"
	opRefresh   = "daemon.newsdigestfront.refresh"
	opRedisplay = "daemon.newsdigestfront.redisplay"
	opWatch     = "daemon.newsdigestfront.watch"
)

// ErrUnavailable is a call that never reached the service or never came back:
// the service is down, restarting, or its socket is absent.
var ErrUnavailable = errors.New("newsdigestfront: the news digest service is unavailable")

// DefaultFirstStandingBound bounds the time from a new connection to the
// service's unix socket to the first standing it serves. A connection made
// while the service starts queues on the held socket until the service has
// read its state file and republished the standing, so the expected time is
// that read plus the connection. The persistent-wifi client's measured bound
// for the same shape of wait is 2.1s (wifirpc.DefaultFirstStandingBound,
// measured 2026-11-26); this service's first standing is one local SQLite read,
// so it takes the same bound. It bounds only the record: a connection that
// passes it keeps waiting on the held socket, never reopening.
const DefaultFirstStandingBound = 2100 * time.Millisecond

// Deps are the client's collaborators.
type Deps struct {
	// RPC is the service's Connect client. REQUIRED.
	RPC newsdigestv1connect.NewsDigestClient
	// CloseIdle closes the idle connections RPC holds, so the next call dials
	// fresh: a connection that ended is never reused, since the service behind
	// it may be the one that is going away (Dial answers it). REQUIRED.
	CloseIdle func()
	// Log is the daemon's canonical logger. REQUIRED.
	Log dlog.Logger
	// Clock times the first-standing bound. REQUIRED.
	Clock clock.Clock
	// SDKVersion answers the Agent SDK version agent-repl runs, as the shim
	// last reported it; false when none has. The service does not know it, so
	// the daemon states it on every digest it translates. REQUIRED.
	SDKVersion func() (string, bool)
	// FirstStandingBound is how long a connection may go without serving its
	// first standing before that is recorded at ERROR. Zero is
	// DefaultFirstStandingBound.
	FirstStandingBound time.Duration
}

// Client is the daemon's view of the news digest service.
//
// THE DAEMON NEVER DRAWS A DIGEST THE SERVICE DID NOT SERVE ON THE CONNECTION IT
// HOLDS. The client publishes no standing until the first connection serves,
// and the moment a connection that served ends, before reopening, it publishes
// that none stands and records the service's absence at ERROR, so the webviews
// never keep drawing a digest of a service that is gone. Each reopened
// connection begins with the service's current standing, so the digest returns
// the moment the service does.
//
// THE FOLLOW IS CONNECTION-SCOPED. The socket is owned by a socket holder, so a
// connect made while the service restarts queues until the next one accepts,
// and there is no start-up ordering and no retry timer. A connection that ends
// after serving at least one standing is reopened at once. One that never
// served any ends the follow with an error instead, since reopening it at once
// would only spin.
type Client struct {
	rpc        newsdigestv1connect.NewsDigestClient
	closeIdle  func()
	log        dlog.Logger
	clock      clock.Clock
	sdkVersion func() (string, bool)
	bound      time.Duration
	topic      publish.Topic[*agentreplv1.NewsDigestStanding]
}

// New answers a client over deps.
func New(d Deps) (*Client, error) {
	switch {
	case d.RPC == nil:
		return nil, errors.New("newsdigestfront: a service client is required")
	case d.CloseIdle == nil:
		return nil, errors.New("newsdigestfront: a way to close idle connections is required")
	case d.Log == nil:
		return nil, errors.New("newsdigestfront: a logger is required")
	case d.Clock == nil:
		return nil, errors.New("newsdigestfront: a clock is required")
	case d.SDKVersion == nil:
		return nil, errors.New("newsdigestfront: an SDK version answer is required")
	}
	bound := d.FirstStandingBound
	if bound == 0 {
		bound = DefaultFirstStandingBound
	}
	return &Client{rpc: d.RPC, closeIdle: d.CloseIdle, log: d.Log, clock: d.Clock, sdkVersion: d.SDKVersion, bound: bound}, nil
}

// Dial answers a service client over the unix socket at socketPath, and the
// function that closes its idle connections. Nothing is dialed until the first
// call.
func Dial(socketPath string) (newsdigestv1connect.NewsDigestClient, func()) {
	transport := h2cclient.UnixTransport(socketPath, nil)
	return newsdigestv1connect.NewNewsDigestClient(&http.Client{Transport: transport}, "http://news-digest.uds"), transport.CloseIdleConnections
}

// Topic is the standing the service last published, translated, replayed to
// every subscriber (the Emacs WatchDaemon streams).
func (c *Client) Topic() *publish.Topic[*agentreplv1.NewsDigestStanding] { return &c.topic }

// Dismiss passes the dismissal through. A call that cannot reach the service
// is recorded and answered as ErrUnavailable.
func (c *Client) Dismiss(ctx context.Context, req *agentreplv1.DismissNewsDigestRequest) (*agentreplv1.DismissNewsDigestResponse, error) {
	resp, err := c.rpc.DismissDigest(ctx, connect.NewRequest(dismissToService(req)))
	if err != nil {
		return nil, c.unavailable(opDismiss, err)
	}
	out, err := dismissToFrontend(resp.Msg)
	if err != nil {
		c.log.Error(opDismiss, "the news digest service's answer was a failure", dlog.Context{"cause": err.Error()})
	}
	return out, err
}

// Refresh passes the refresh through.
func (c *Client) Refresh(ctx context.Context) (*agentreplv1.RefreshNewsDigestResponse, error) {
	resp, err := c.rpc.RefreshDigest(ctx, connect.NewRequest(&newsdigestv1.RefreshDigestRequest{}))
	if err != nil {
		return nil, c.unavailable(opRefresh, err)
	}
	out, err := refreshToFrontend(resp.Msg)
	if err != nil {
		c.log.Error(opRefresh, "the news digest service's answer was a failure", dlog.Context{"cause": err.Error()})
	}
	return out, err
}

// Redisplay passes a full Emacs restart's redisplay through. The standing it
// may stand again reaches the webviews through the watch, not through this
// answer.
func (c *Client) Redisplay(ctx context.Context) error {
	resp, err := c.rpc.RedisplayDigest(ctx, connect.NewRequest(&newsdigestv1.RedisplayDigestRequest{}))
	if err != nil {
		return c.unavailable(opRedisplay, err)
	}
	if err := redisplayResult(resp.Msg); err != nil {
		c.log.Error(opRedisplay, "the news digest service's redisplay answer was a failure", dlog.Context{"cause": err.Error()})
		return err
	}
	return nil
}

// unavailable records a call that never reached the service and answers it as
// ErrUnavailable wrapped in an Unavailable Connect error.
func (c *Client) unavailable(op string, err error) error {
	c.log.Error(op, "the news digest service could not be reached", dlog.Context{
		"cause": err.Error(), "code": connect.CodeOf(err).String()})
	return connect.NewError(connect.CodeUnavailable, fmt.Errorf("%w: %v", ErrUnavailable, err))
}

// Run follows the service's standing until ctx ends. Each connection ends
// when its stream does; see Client for what ends the follow instead.
func (c *Client) Run(ctx context.Context) error {
	for {
		served, answered, err := c.follow(ctx)
		if ctx.Err() != nil {
			return nil
		}
		// The next connection is a fresh one, never the one that ended.
		c.closeIdle()
		if !served && !answered {
			c.log.Error(opWatch, "the news digest service's watch ended before it served a standing; it is not reopened", dlog.Context{"cause": errString(err)})
			return fmt.Errorf("%w: %v", ErrUnavailable, errString(err))
		}
		c.topic.Publish(noneStanding())
		if !served {
			c.log.Debug(opWatch, "the news digest service refused the watch; it is reopened on a fresh connection", dlog.Context{"cause": errString(err)})
			continue
		}
		// A served watch ending is the service restarting under it (a deploy
		// replacing its binary ends every stream it serves) and the reopen is
		// the designed handover, so the record is INFO; the faults of the
		// follow are the ERROR records above and in watchFirst.
		c.log.Info(opWatch, "the news digest service's watch ended; nothing is drawn until it is reopened and served", dlog.Context{"cause": errString(err)})
	}
}

// follow runs one connection: it translates and publishes every standing,
// and answers whether it served any, whether the service answered at all (it
// refused the watch with Unavailable, as a draining service does), and the
// error that ended it.
func (c *Client) follow(ctx context.Context) (served, answered bool, err error) {
	ctx, cancel := context.WithCancel(ctx)
	first, watched := make(chan struct{}), make(chan struct{})
	// inflight: joined: the follow waits for it before it returns.
	go func() { defer close(watched); c.watchFirst(ctx, first) }()
	// The bound's watcher ends with the connection, so what it records is
	// written before the follow returns.
	defer func() { cancel(); <-watched }()
	stream, err := c.rpc.WatchDigest(ctx, connect.NewRequest(&newsdigestv1.WatchDigestRequest{}))
	if err != nil {
		return false, false, err
	}
	defer func() { _ = stream.Close() }()
	for stream.Receive() {
		if !served {
			served = true
			close(first)
		}
		version, _ := c.sdkVersion()
		standing, terr := standingToFrontend(stream.Msg(), version)
		if terr != nil {
			c.log.Error(opWatch, "the news digest service served a standing that does not translate; it is not drawn", dlog.Context{"cause": terr.Error()})
			continue
		}
		c.topic.Publish(standing)
	}
	err = stream.Err()
	// A refusal from the service itself (headers came back) is an answer; a
	// dial that failed has none.
	return served, len(stream.ResponseHeader()) > 0, err
}

// watchFirst records, once, that a connection served no standing within the
// bound. The connection is kept: the service may be answering late, and its
// socket is held for it.
func (c *Client) watchFirst(ctx context.Context, first <-chan struct{}) {
	select {
	case <-first:
	case <-ctx.Done():
	case <-c.clock.After(c.bound):
		select {
		case <-first:
		case <-ctx.Done():
		default:
			c.log.Error(opWatch, "the news digest service served no standing within {bound}; the daemon keeps waiting on its socket, and no digest is drawn",
				dlog.Context{"bound": c.bound.String()})
		}
	}
}

func errString(err error) string {
	if err == nil {
		return "the stream ended cleanly"
	}
	return err.Error()
}
