// Package learnclient is the daemon's client of the learn service
// (learn.v1.Learn, on its unix socket). The daemon is learn's only caller.
//
// IT TRANSLATES, IT DOES NOT DECIDE. Every response's failure arm becomes a
// typed error naming the arm, and a transport failure becomes ErrUnavailable;
// the caller decides what each means and records it through its own logger,
// with the context only it has (the thread, the turn).
package learnclient

import (
	"context"
	"errors"
	"fmt"

	learnv1 "agentrepl/proto/learn/v1"
	"agentrepl/proto/learn/v1/learnv1connect"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	"agent-repld/internal/h2cclient"
	"agent-repld/internal/ids"
	"agent-repld/internal/protoarm"
	"agent-repld/internal/wsm"
)

// EnvSocket overrides the learn socket's default path, so a test harness can
// point the daemon at a private learn without editing a command line. It is
// the same variable the learn service reads.
const EnvSocket = "AGENT_REPL_LEARN_SOCKET"

// ErrUnavailable is a call that never reached learn or never came back: the
// service is down, restarting, or the socket is absent.
var ErrUnavailable = errors.New("learnclient: the learn service is unavailable")

// RefusedError is a call learn answered with a failure arm.
type RefusedError struct {
	// RPC is the call refused.
	RPC string
	// Kind is the failure arm's proto name (storage_failure, unknown_parent, ...).
	Kind string
	// Detail is learn's one-line account.
	Detail string
}

func (e *RefusedError) Error() string {
	return fmt.Sprintf("learnclient: %s refused (%s): %s", e.RPC, e.Kind, e.Detail)
}

// Client is the daemon's view of learn.
type Client interface {
	// RecordExchange records a thread turn's question and final answer as a
	// node, idempotent by turn, answering the node. ABBREVIATION is the
	// question's abbreviation when one was minted before the answer ended,
	// nil otherwise.
	RecordExchange(ctx context.Context, thread ids.WorkspaceID, turn ids.TurnID, question wsm.ThreadQuestion, abbreviation *string, answer string) (*learnv1.Node, error)
	// SetQuestionAbbreviation sets a recorded node's question abbreviation,
	// answering the node as it now stands.
	SetQuestionAbbreviation(ctx context.Context, node *learnv1.NodeId, abbreviation string) (*learnv1.Node, error)
	// Thread reads one thread's nodes, oldest first.
	Thread(ctx context.Context, thread ids.WorkspaceID) ([]*learnv1.Node, error)
	// RecordSightings counts one sighting per node, all or nothing.
	RecordSightings(ctx context.Context, nodes []*learnv1.NodeId) error
	// SearchThreads answers every thread whose nodes say QUERY's words, the
	// best match first.
	SearchThreads(ctx context.Context, query string) ([]*learnv1.SearchThreadsMatch, error)
	// DeleteThread destroys one thread's graph, answering how many nodes went.
	DeleteThread(ctx context.Context, thread ids.WorkspaceID) (uint32, error)
}

type client struct {
	rpc learnv1connect.LearnClient
}

// New answers a client of the learn service at socketPath. Nothing is dialed
// until the first call.
func New(socketPath string) Client {
	return &client{rpc: learnv1connect.NewLearnClient(h2cclient.UnixClient(socketPath), "http://learn.uds")}
}

// NewWith answers a client over an existing learn.v1 client (tests).
func NewWith(rpc learnv1connect.LearnClient) Client { return &client{rpc: rpc} }

func (c *client) RecordExchange(ctx context.Context, thread ids.WorkspaceID, turn ids.TurnID, question wsm.ThreadQuestion, abbreviation *string, answer string) (*learnv1.Node, error) {
	const rpc = "RecordExchange"
	resp, err := c.rpc.RecordExchange(ctx, connect.NewRequest(&learnv1.RecordExchangeRequest{
		Thread:         &learnv1.ThreadId{Id: string(thread)},
		Turn:           &learnv1.ExchangeTurn{TurnId: string(turn)},
		Parent:         question.Parent,
		Question:       &learnv1.NodeQuestion{Text: question.Text, Abbreviation: abbreviation},
		AnswerMarkdown: answer,
	}))
	if err != nil {
		return nil, unavailable(rpc, err)
	}
	switch result := resp.Msg.GetResult().(type) {
	case *learnv1.RecordExchangeResponse_Success:
		return result.Success.GetNode(), nil
	case *learnv1.RecordExchangeResponse_Failure:
		return nil, refused(rpc, result.Failure)
	default:
		return nil, unarmed(rpc)
	}
}

func (c *client) SetQuestionAbbreviation(ctx context.Context, node *learnv1.NodeId, abbreviation string) (*learnv1.Node, error) {
	const rpc = "SetQuestionAbbreviation"
	resp, err := c.rpc.SetQuestionAbbreviation(ctx, connect.NewRequest(&learnv1.SetQuestionAbbreviationRequest{Node: node, Abbreviation: abbreviation}))
	if err != nil {
		return nil, unavailable(rpc, err)
	}
	switch result := resp.Msg.GetResult().(type) {
	case *learnv1.SetQuestionAbbreviationResponse_Success:
		return result.Success.GetNode(), nil
	case *learnv1.SetQuestionAbbreviationResponse_Failure:
		return nil, refused(rpc, result.Failure)
	default:
		return nil, unarmed(rpc)
	}
}

func (c *client) Thread(ctx context.Context, thread ids.WorkspaceID) ([]*learnv1.Node, error) {
	const rpc = "GetThread"
	resp, err := c.rpc.GetThread(ctx, connect.NewRequest(&learnv1.GetThreadRequest{Thread: &learnv1.ThreadId{Id: string(thread)}}))
	if err != nil {
		return nil, unavailable(rpc, err)
	}
	switch result := resp.Msg.GetResult().(type) {
	case *learnv1.GetThreadResponse_Success:
		return result.Success.GetNodes(), nil
	case *learnv1.GetThreadResponse_Failure:
		return nil, refused(rpc, result.Failure)
	default:
		return nil, unarmed(rpc)
	}
}

func (c *client) RecordSightings(ctx context.Context, nodes []*learnv1.NodeId) error {
	const rpc = "RecordSightings"
	resp, err := c.rpc.RecordSightings(ctx, connect.NewRequest(&learnv1.RecordSightingsRequest{Nodes: nodes}))
	if err != nil {
		return unavailable(rpc, err)
	}
	switch result := resp.Msg.GetResult().(type) {
	case *learnv1.RecordSightingsResponse_Success:
		return nil
	case *learnv1.RecordSightingsResponse_Failure:
		return refused(rpc, result.Failure)
	default:
		return unarmed(rpc)
	}
}

func (c *client) SearchThreads(ctx context.Context, query string) ([]*learnv1.SearchThreadsMatch, error) {
	const rpc = "SearchThreads"
	resp, err := c.rpc.SearchThreads(ctx, connect.NewRequest(&learnv1.SearchThreadsRequest{Query: query}))
	if err != nil {
		return nil, unavailable(rpc, err)
	}
	switch result := resp.Msg.GetResult().(type) {
	case *learnv1.SearchThreadsResponse_Success:
		return result.Success.GetMatches(), nil
	case *learnv1.SearchThreadsResponse_Failure:
		return nil, refused(rpc, result.Failure)
	default:
		return nil, unarmed(rpc)
	}
}

func (c *client) DeleteThread(ctx context.Context, thread ids.WorkspaceID) (uint32, error) {
	const rpc = "DeleteThread"
	resp, err := c.rpc.DeleteThread(ctx, connect.NewRequest(&learnv1.DeleteThreadRequest{Thread: &learnv1.ThreadId{Id: string(thread)}}))
	if err != nil {
		return 0, unavailable(rpc, err)
	}
	switch result := resp.Msg.GetResult().(type) {
	case *learnv1.DeleteThreadResponse_Success:
		return result.Success.GetNodesDeleted(), nil
	case *learnv1.DeleteThreadResponse_Failure:
		return 0, refused(rpc, result.Failure)
	default:
		return 0, unarmed(rpc)
	}
}

func unavailable(rpc string, err error) error {
	return fmt.Errorf("%w: %s: %w", ErrUnavailable, rpc, err)
}

// failure is every learn.v1 <Rpc>Failure: a detail and the `kind` oneof.
type failure interface {
	proto.Message
	GetDetail() string
}

// refused names the arm set on FAILURE's `kind` oneof by its proto name, read
// from the message itself, so no table can fall behind the contract; an unset
// kind is "unset".
func refused(rpc string, f failure) error {
	kind := "unset"
	if arm, ok := protoarm.Name(f.ProtoReflect(), "kind"); ok {
		kind = string(arm)
	}
	return &RefusedError{RPC: rpc, Kind: kind, Detail: f.GetDetail()}
}

// unarmed is a response with no outcome set: learn always sets one, so this is
// an invariant violation on the wire, answered as a refusal naming it.
func unarmed(rpc string) error {
	return &RefusedError{RPC: rpc, Kind: "unset", Detail: "the response set neither success nor failure"}
}
