package wifitranslate

import (
	"context"
	"fmt"
	"time"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"
	"agentrepl/proto/persistentwifi/v1/persistentwifiv1connect"

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"
	"agent-repld/internal/publish"
	"agent-repld/internal/wifirpc"
)

// Operations the translation's records carry.
const (
	opUpdate   = "daemon.wifitranslate.client.update"
	opStanding = "daemon.wifitranslate.client.standing"
)

// Deps are the client's collaborators: the service client's own
// (wifirpc.Deps), with the standing receiver speaking agentrepl.v1.
type Deps struct {
	// RPC is the service's Connect client. REQUIRED.
	RPC persistentwifiv1connect.PersistentWifiClient
	// CloseIdle closes the idle connections RPC holds. REQUIRED.
	CloseIdle func()
	// Log is the daemon's canonical logger. REQUIRED.
	Log dlog.Logger
	// OnStanding is handed every standing the service publishes, translated,
	// after the client's topic holds it. REQUIRED.
	OnStanding func(*agentreplv1.PersistentWifiState)
	// Clock times the first-standing bound. REQUIRED.
	Clock clock.Clock
	// FirstStandingBound is wifirpc.Deps.FirstStandingBound.
	FirstStandingBound time.Duration
}

// Client is the daemon's persistent-wifi client as the rest of the daemon
// sees it, in agentrepl.v1: it wraps the service client (wifirpc.Client),
// which speaks only persistentwifi.v1, and translates each message that
// crosses it.
type Client struct {
	inner *wifirpc.Client
	log   dlog.Logger
	topic publish.Topic[*agentreplv1.PersistentWifiState]
	on    func(*agentreplv1.PersistentWifiState)
}

// New answers a client over deps.
func New(d Deps) (*Client, error) {
	if d.OnStanding == nil {
		return nil, fmt.Errorf("wifitranslate: an OnStanding function is required")
	}
	c := &Client{log: d.Log, on: d.OnStanding}
	inner, err := wifirpc.New(wifirpc.Deps{
		RPC: d.RPC, CloseIdle: d.CloseIdle, Log: d.Log, Clock: d.Clock,
		FirstStandingBound: d.FirstStandingBound, OnStanding: c.take,
	})
	if err != nil {
		return nil, err
	}
	c.inner = inner
	return c, nil
}

// Topic is the standing, translated, replayed to every subscriber.
func (c *Client) Topic() *publish.Topic[*agentreplv1.PersistentWifiState] { return &c.topic }

// Start publishes the service-unreachable standing (wifirpc.Client.Start).
func (c *Client) Start() { c.inner.Start() }

// Run follows the service's standing until ctx ends (wifirpc.Client.Run).
func (c *Client) Run(ctx context.Context) error { return c.inner.Run(ctx) }

// Update translates one validated mode change, passes it through to the
// service and answers the service's response translated back. A response
// the daemon cannot translate is recorded and answered as an Internal error.
func (c *Client) Update(ctx context.Context, req *agentreplv1.UpdatePersistentWifiModeRequest) (*agentreplv1.UpdatePersistentWifiModeResponse, error) {
	out, err := RequestToService(req)
	if err != nil {
		c.log.Error(opUpdate, "the persistent-wifi mode change could not be translated for the service", dlog.Context{"cause": err.Error()})
		return nil, connect.NewError(connect.CodeInternal, err)
	}
	resp, err := c.inner.Update(ctx, out)
	if err != nil {
		return nil, err
	}
	translated, err := ResponseFromService(resp)
	if err != nil {
		c.log.Error(opUpdate, "the persistent-wifi service's answer could not be translated", dlog.Context{"cause": err.Error()})
		return nil, connect.NewError(connect.CodeInternal, err)
	}
	return translated, nil
}

// take translates one standing the service client published and hands it on.
// A standing the daemon cannot translate (a service this daemon does not
// know) is recorded, and published in its place is the service-unreachable
// standing naming why, so the chip never shows a standing the daemon misread.
func (c *Client) take(standing *persistentwifiv1.PersistentWifiState) {
	translated, err := StateFromService(standing)
	if err != nil {
		c.log.Error(opStanding, "the persistent-wifi service's standing could not be translated", dlog.Context{"cause": err.Error()})
		translated = &agentreplv1.PersistentWifiState{
			ServiceUnreachable: &agentreplv1.PersistentWifiServiceUnreachable{Detail: err.Error()},
		}
	}
	c.topic.Publish(translated)
	c.on(translated)
}
