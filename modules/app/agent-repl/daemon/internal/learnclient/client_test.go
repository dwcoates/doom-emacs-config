package learnclient

import (
	"context"
	"errors"
	"path/filepath"
	"strings"
	"testing"

	learnv1 "agentrepl/proto/learn/v1"
	"agentrepl/proto/learn/v1/learnv1connect"

	"connectrpc.com/connect"

	"agent-repld/internal/h2cclient/h2ctest"
	"agent-repld/internal/wsm"
)

// fakeLearn answers each call with what the test set.
type fakeLearn struct {
	learnv1connect.UnimplementedLearnHandler
	record    *learnv1.RecordExchangeResponse
	thread    *learnv1.GetThreadResponse
	sightings *learnv1.RecordSightingsResponse
	search    *learnv1.SearchThreadsResponse
	deleted   *learnv1.DeleteThreadResponse
	err       error
	got       *learnv1.RecordExchangeRequest
	abbrev    *learnv1.SetQuestionAbbreviationResponse
	gotAbbrev *learnv1.SetQuestionAbbreviationRequest
}

func (f *fakeLearn) SetQuestionAbbreviation(_ context.Context, req *connect.Request[learnv1.SetQuestionAbbreviationRequest]) (*connect.Response[learnv1.SetQuestionAbbreviationResponse], error) {
	f.gotAbbrev = req.Msg
	if f.err != nil {
		return nil, f.err
	}
	return connect.NewResponse(f.abbrev), nil
}

func (f *fakeLearn) RecordExchange(_ context.Context, req *connect.Request[learnv1.RecordExchangeRequest]) (*connect.Response[learnv1.RecordExchangeResponse], error) {
	f.got = req.Msg
	if f.err != nil {
		return nil, f.err
	}
	return connect.NewResponse(f.record), nil
}

func (f *fakeLearn) GetThread(context.Context, *connect.Request[learnv1.GetThreadRequest]) (*connect.Response[learnv1.GetThreadResponse], error) {
	if f.err != nil {
		return nil, f.err
	}
	return connect.NewResponse(f.thread), nil
}

func (f *fakeLearn) RecordSightings(context.Context, *connect.Request[learnv1.RecordSightingsRequest]) (*connect.Response[learnv1.RecordSightingsResponse], error) {
	if f.err != nil {
		return nil, f.err
	}
	return connect.NewResponse(f.sightings), nil
}

func (f *fakeLearn) SearchThreads(context.Context, *connect.Request[learnv1.SearchThreadsRequest]) (*connect.Response[learnv1.SearchThreadsResponse], error) {
	if f.err != nil {
		return nil, f.err
	}
	return connect.NewResponse(f.search), nil
}

func (f *fakeLearn) DeleteThread(context.Context, *connect.Request[learnv1.DeleteThreadRequest]) (*connect.Response[learnv1.DeleteThreadResponse], error) {
	if f.err != nil {
		return nil, f.err
	}
	return connect.NewResponse(f.deleted), nil
}

// serve runs the fake on a private unix socket and answers a Client of it, so
// the client's own dialing is what the test drives.
func serve(t *testing.T, f *fakeLearn) Client {
	t.Helper()
	path, handler := learnv1connect.NewLearnHandler(f)
	return New(h2ctest.ServeUnix(t, path, handler))
}

func question() wsm.ThreadQuestion {
	return wsm.ThreadQuestion{Text: "What are quarks?", Parent: &learnv1.NodeParent{Origin: &learnv1.NodeParent_ThreadStart{ThreadStart: &learnv1.NodeParentThreadStart{}}}}
}

func TestRecordExchangeSendsTheQuestionAndAnswersTheNode(t *testing.T) {
	// Arrange
	f := &fakeLearn{record: &learnv1.RecordExchangeResponse{Result: &learnv1.RecordExchangeResponse_Success{
		Success: &learnv1.RecordExchangeSuccess{Node: &learnv1.Node{Id: &learnv1.NodeId{Id: "n1"}}},
	}}}
	c := serve(t, f)

	// Act
	node, err := c.RecordExchange(context.Background(), "ws1", "turn1", question(), nil, "Elementary particles.")

	// Assert
	if err != nil || node.GetId().GetId() != "n1" {
		t.Fatalf("node = %v, err = %v", node, err)
	}
	if f.got.GetThread().GetId() != "ws1" || f.got.GetTurn().GetTurnId() != "turn1" || f.got.GetQuestion().GetText() != "What are quarks?" ||
		f.got.GetAnswerMarkdown() != "Elementary particles." || f.got.GetParent().GetThreadStart() == nil {
		t.Errorf("request = %v, want every field carried", f.got)
	}
}

func TestRecordExchangeSendsTheAbbreviation(t *testing.T) {
	// Arrange
	f := &fakeLearn{record: &learnv1.RecordExchangeResponse{Result: &learnv1.RecordExchangeResponse_Success{
		Success: &learnv1.RecordExchangeSuccess{Node: &learnv1.Node{Id: &learnv1.NodeId{Id: "n1"}}},
	}}}
	c := serve(t, f)
	abbreviation := "Quarks"

	// Act
	_, err := c.RecordExchange(context.Background(), "ws1", "turn1", question(), &abbreviation, "a")

	// Assert
	if err != nil || f.got.GetQuestion().Abbreviation == nil || *f.got.GetQuestion().Abbreviation != "Quarks" {
		t.Fatalf("request = %v, err = %v; want the abbreviation carried", f.got, err)
	}
}

func TestSetQuestionAbbreviationSendsTheNodeAndAnswersIt(t *testing.T) {
	// Arrange
	abbreviation := "Quarks"
	f := &fakeLearn{abbrev: &learnv1.SetQuestionAbbreviationResponse{Result: &learnv1.SetQuestionAbbreviationResponse_Success{
		Success: &learnv1.SetQuestionAbbreviationSuccess{Node: &learnv1.Node{Id: &learnv1.NodeId{Id: "n1"}, Question: &learnv1.NodeQuestion{Text: "q", Abbreviation: &abbreviation}}},
	}}}
	c := serve(t, f)

	// Act
	node, err := c.SetQuestionAbbreviation(context.Background(), &learnv1.NodeId{Id: "n1"}, "Quarks")

	// Assert
	if err != nil || node.GetQuestion().GetAbbreviation() != "Quarks" {
		t.Fatalf("node = %v, err = %v", node, err)
	}
	if f.gotAbbrev.GetNode().GetId() != "n1" || f.gotAbbrev.GetAbbreviation() != "Quarks" {
		t.Errorf("request = %v, want the node and abbreviation carried", f.gotAbbrev)
	}
}

func TestFailureArmsBecomeRefusals(t *testing.T) {
	cases := []struct {
		name string
		f    *fakeLearn
		call func(c Client) error
		want string
	}{
		{"record: unknown parent", &fakeLearn{record: &learnv1.RecordExchangeResponse{Result: &learnv1.RecordExchangeResponse_Failure{
			Failure: &learnv1.RecordExchangeFailure{Detail: "no parent", Kind: &learnv1.RecordExchangeFailure_UnknownParent{UnknownParent: &learnv1.RecordExchangeUnknownParent{}}},
		}}}, func(c Client) error {
			_, err := c.RecordExchange(context.Background(), "ws1", "turn1", question(), nil, "a")
			return err
		}, "unknown_parent"},
		{"record: thread already started", &fakeLearn{record: &learnv1.RecordExchangeResponse{Result: &learnv1.RecordExchangeResponse_Failure{
			Failure: &learnv1.RecordExchangeFailure{Detail: "started", Kind: &learnv1.RecordExchangeFailure_ThreadAlreadyStarted{ThreadAlreadyStarted: &learnv1.RecordExchangeThreadAlreadyStarted{}}},
		}}}, func(c Client) error {
			_, err := c.RecordExchange(context.Background(), "ws1", "turn1", question(), nil, "a")
			return err
		}, "thread_already_started"},
		{"abbreviation: unknown node", &fakeLearn{abbrev: &learnv1.SetQuestionAbbreviationResponse{Result: &learnv1.SetQuestionAbbreviationResponse_Failure{
			Failure: &learnv1.SetQuestionAbbreviationFailure{Detail: "no node", Kind: &learnv1.SetQuestionAbbreviationFailure_UnknownNode{UnknownNode: &learnv1.SetQuestionAbbreviationUnknownNode{}}},
		}}}, func(c Client) error {
			_, err := c.SetQuestionAbbreviation(context.Background(), &learnv1.NodeId{Id: "n1"}, "a")
			return err
		}, "unknown_node"},
		{"abbreviation: unset", &fakeLearn{abbrev: &learnv1.SetQuestionAbbreviationResponse{}}, func(c Client) error {
			_, err := c.SetQuestionAbbreviation(context.Background(), &learnv1.NodeId{Id: "n1"}, "a")
			return err
		}, "unset"},
		{"thread: storage failure", &fakeLearn{thread: &learnv1.GetThreadResponse{Result: &learnv1.GetThreadResponse_Failure{
			Failure: &learnv1.GetThreadFailure{Detail: "disk", Kind: &learnv1.GetThreadFailure_StorageFailure{StorageFailure: &learnv1.GetThreadStorageFailure{}}},
		}}}, func(c Client) error {
			_, err := c.Thread(context.Background(), "ws1")
			return err
		}, "storage_failure"},
		{"sightings: unknown node", &fakeLearn{sightings: &learnv1.RecordSightingsResponse{Result: &learnv1.RecordSightingsResponse_Failure{
			Failure: &learnv1.RecordSightingsFailure{Detail: "nope", Kind: &learnv1.RecordSightingsFailure_UnknownNode{UnknownNode: &learnv1.RecordSightingsUnknownNode{}}},
		}}}, func(c Client) error {
			return c.RecordSightings(context.Background(), []*learnv1.NodeId{{Id: "x"}})
		}, "unknown_node"},
		{"thread: no outcome set", &fakeLearn{thread: &learnv1.GetThreadResponse{}}, func(c Client) error {
			_, err := c.Thread(context.Background(), "ws1")
			return err
		}, "unset"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			c := serve(t, tc.f)

			// Act
			err := tc.call(c)

			// Assert
			var refusal *RefusedError
			if !errors.As(err, &refusal) || refusal.Kind != tc.want {
				t.Errorf("err = %v, want a %s refusal", err, tc.want)
			}
		})
	}
}

func TestATransportFailureIsUnavailable(t *testing.T) {
	cases := []struct {
		name string
		c    func(t *testing.T) Client
	}{
		{"no socket", func(t *testing.T) Client { return New(filepath.Join(t.TempDir(), "absent.sock")) }},
		{"the handler errors", func(t *testing.T) Client {
			return serve(t, &fakeLearn{err: connect.NewError(connect.CodeInternal, errors.New("boom"))})
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			c := tc.c(t)

			// Act
			_, err := c.Thread(context.Background(), "ws1")

			// Assert
			if !errors.Is(err, ErrUnavailable) {
				t.Errorf("err = %v, want ErrUnavailable", err)
			}
		})
	}
}

func TestThreadAnswersTheNodes(t *testing.T) {
	// Arrange
	c := serve(t, &fakeLearn{thread: &learnv1.GetThreadResponse{Result: &learnv1.GetThreadResponse_Success{
		Success: &learnv1.GetThreadSuccess{Nodes: []*learnv1.Node{{Id: &learnv1.NodeId{Id: "n1"}}, {Id: &learnv1.NodeId{Id: "n2"}}}},
	}}})

	// Act
	nodes, err := c.Thread(context.Background(), "ws1")

	// Assert
	if err != nil || len(nodes) != 2 {
		t.Errorf("nodes = %v, err = %v", nodes, err)
	}
}

func TestSearchThreadsAnswersTheMatches(t *testing.T) {
	// Arrange
	match := &learnv1.SearchThreadsMatch{Thread: &learnv1.ThreadId{Id: "t1"}, Node: &learnv1.NodeId{Id: "n1"}}
	c := serve(t, &fakeLearn{search: &learnv1.SearchThreadsResponse{Result: &learnv1.SearchThreadsResponse_Success{
		Success: &learnv1.SearchThreadsSuccess{Matches: []*learnv1.SearchThreadsMatch{match}},
	}}})

	// Act
	got, err := c.SearchThreads(context.Background(), "sky")

	// Assert
	if err != nil || len(got) != 1 || got[0].GetThread().GetId() != "t1" {
		t.Fatalf("SearchThreads = %v, %v; want the one match", got, err)
	}
}

func TestDeleteThreadAnswersTheNodesDeleted(t *testing.T) {
	// Arrange
	c := serve(t, &fakeLearn{deleted: &learnv1.DeleteThreadResponse{Result: &learnv1.DeleteThreadResponse_Success{
		Success: &learnv1.DeleteThreadSuccess{NodesDeleted: 3},
	}}})

	// Act
	got, err := c.DeleteThread(context.Background(), "t1")

	// Assert
	if err != nil || got != 3 {
		t.Fatalf("DeleteThread = %d, %v; want 3", got, err)
	}
}

func TestSearchAndDeleteMapEveryOutcome(t *testing.T) {
	tests := []struct {
		name     string
		f        *fakeLearn
		wantKind string
		wantDown bool
	}{
		{name: "search: invalid request", wantKind: "invalid_request", f: &fakeLearn{search: &learnv1.SearchThreadsResponse{Result: &learnv1.SearchThreadsResponse_Failure{
			Failure: &learnv1.SearchThreadsFailure{Kind: &learnv1.SearchThreadsFailure_InvalidRequest{InvalidRequest: &learnv1.SearchThreadsInvalidRequest{Field: "query"}}},
		}}}},
		{name: "search: unarmed", wantKind: "unset", f: &fakeLearn{search: &learnv1.SearchThreadsResponse{}}},
		{name: "search: transport", wantDown: true, f: &fakeLearn{err: connect.NewError(connect.CodeUnavailable, errors.New("down"))}},
		{name: "delete: storage failure", wantKind: "storage_failure", f: &fakeLearn{deleted: &learnv1.DeleteThreadResponse{Result: &learnv1.DeleteThreadResponse_Failure{
			Failure: &learnv1.DeleteThreadFailure{Kind: &learnv1.DeleteThreadFailure_StorageFailure{StorageFailure: &learnv1.DeleteThreadStorageFailure{}}},
		}}}},
		{name: "delete: unarmed", wantKind: "unset", f: &fakeLearn{deleted: &learnv1.DeleteThreadResponse{}}},
		{name: "delete: transport", wantDown: true, f: &fakeLearn{err: connect.NewError(connect.CodeUnavailable, errors.New("down"))}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			c := serve(t, tt.f)

			// Act
			var err error
			if strings.HasPrefix(tt.name, "search") {
				_, err = c.SearchThreads(context.Background(), "sky")
			} else {
				_, err = c.DeleteThread(context.Background(), "t1")
			}

			// Assert
			if tt.wantDown {
				if !errors.Is(err, ErrUnavailable) {
					t.Fatalf("err = %v, want ErrUnavailable", err)
				}
				return
			}
			var refused *RefusedError
			if !errors.As(err, &refused) || refused.Kind != tt.wantKind {
				t.Fatalf("err = %v, want a refusal of kind %s", err, tt.wantKind)
			}
		})
	}
}

func TestEveryLearnFailureHasTheShapeRefusedReads(t *testing.T) {
	// Arrange: every message of learn.v1 named <Rpc>Failure.
	file := learnv1.File_learn_v1_service_proto
	var failures []string
	for i := 0; i < file.Services().Get(0).Methods().Len(); i++ {
		out := file.Services().Get(0).Methods().Get(i).Output()
		result := out.Oneofs().ByName("result")
		for j := 0; result != nil && j < result.Fields().Len(); j++ {
			if f := result.Fields().Get(j); f.Name() == "failure" {
				failures = append(failures, string(f.Message().FullName()))

				// Assert: refused reads `detail` and the `kind` oneof.
				if f.Message().Oneofs().ByName("kind") == nil || f.Message().Fields().ByName("detail") == nil {
					t.Errorf("%s has no `kind` oneof or no `detail`", f.Message().FullName())
				}
			}
		}
	}
	if len(failures) != file.Services().Get(0).Methods().Len() {
		t.Fatalf("failures = %v, want one per rpc", failures)
	}
}

func TestSetQuestionAbbreviationTransportFailureIsUnavailable(t *testing.T) {
	// Arrange
	c := serve(t, &fakeLearn{err: connect.NewError(connect.CodeInternal, errors.New("boom"))})

	// Act
	_, err := c.SetQuestionAbbreviation(context.Background(), &learnv1.NodeId{Id: "n1"}, "a")

	// Assert
	if !errors.Is(err, ErrUnavailable) {
		t.Errorf("err = %v, want ErrUnavailable", err)
	}
}
