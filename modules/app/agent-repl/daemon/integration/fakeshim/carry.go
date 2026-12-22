package main

import (
	"context"
	"encoding/base64"
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"

	conversationv1 "agentrepl/proto/conversation/v1"
	shimv1 "agentrepl/proto/shim/v1"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"
)

// THE HANDOVER OF A RUNNING SESSION. The real shim lets go of its vendor child
// with DetachSession and the next shim takes it over with StartSession's
// `attach`, the session's state travelling in one file. The fake keeps the same
// file: everything it would otherwise forget with its process, so a turn, an
// ask and a detached shell open on the old fake are open on the new one.

// DefaultCarryShape is the state shape every fake writes and reads unless its
// profile states another.
const DefaultCarryShape = "fakeshim-carry"

// carryFile is a let-go session as the fake keeps it. Every protobuf message
// is base64 of its binary encoding.
type carryFile struct {
	Shape           string                       `json:"shape"`
	VendorID        string                       `json:"vendor_id"`
	Resumed         bool                         `json:"resumed"`
	Started         string                       `json:"started"`
	TurnInFlight    string                       `json:"turn_in_flight,omitempty"`
	AdoptedTurn     string                       `json:"adopted_turn,omitempty"`
	JoiningTurns    []string                     `json:"joining_turns,omitempty"`
	LiveNow         []string                     `json:"live_now,omitempty"`
	LiveNowSet      bool                         `json:"live_now_set,omitempty"`
	Entries         map[string][]string          `json:"entries"`
	Minted          map[string]int               `json:"minted"`
	Asks            []string                     `json:"asks,omitempty"`
	BashStarts      map[string]string            `json:"bash_starts,omitempty"`
	BashEndings     map[string]string            `json:"bash_endings,omitempty"`
	OpenPermissions map[string]carriedPermission `json:"open_permissions,omitempty"`
}

type carriedPermission struct {
	Agent string `json:"agent"`
	Gated string `json:"gated"`
}

// carryShape is the shape this fake writes and reads.
func (s *server) carryShape() string {
	if s.profile.CarryShape != "" {
		return s.profile.CarryShape
	}
	return DefaultCarryShape
}

// DescribeCarry answers the shape of the state this fake reads.
func (s *server) DescribeCarry(ctx context.Context, req *connect.Request[shimv1.DescribeCarryRequest]) (*connect.Response[shimv1.DescribeCarryResponse], error) {
	if err := s.enter(ctx, RPCDescribeCarry, req.Msg); err != nil {
		return nil, err
	}
	if resp, done, err := scripted[shimv1.DescribeCarryResponse, *shimv1.DescribeCarryResponse](s, RPCDescribeCarry); done {
		return resp, err
	}
	return connect.NewResponse(&shimv1.DescribeCarryResponse{Result: &shimv1.DescribeCarryResponse_Success{
		Success: &shimv1.DescribeCarrySuccess{Shape: &shimv1.CarryShape{Value: s.carryShape()}},
	}}), nil
}

// DetachSession lets go of the running session, as the real shim does: its
// state is kept, both locks are released and every watch stream ends BEFORE
// the answer. The process then leaves on the daemon's hang-up.
func (s *server) DetachSession(ctx context.Context, req *connect.Request[shimv1.DetachSessionRequest]) (*connect.Response[shimv1.DetachSessionResponse], error) {
	if err := s.enter(ctx, RPCDetachSession, req.Msg); err != nil {
		return nil, err
	}
	if resp, done, err := scripted[shimv1.DetachSessionResponse, *shimv1.DetachSessionResponse](s, RPCDetachSession); done {
		return resp, err
	}
	if s.startedSession() == nil {
		return connect.NewResponse(detachRefused("no session is open", &shimv1.DetachSessionFailure{
			Cause: &shimv1.DetachSessionFailure_NoSession{NoSession: &shimv1.DetachSessionNoSession{}}})), nil
	}
	if own := s.carryShape(); req.Msg.GetSuccessor().GetValue() != own {
		return connect.NewResponse(detachRefused("the successor reads another shape", &shimv1.DetachSessionFailure{
			Cause: &shimv1.DetachSessionFailure_ShapeDiffers{ShapeDiffers: &shimv1.DetachSessionShapeDiffers{Own: &shimv1.CarryShape{Value: own}}}})), nil
	}
	path, err := s.writeCarry()
	if err != nil {
		return nil, connect.NewError(connect.CodeInternal, err)
	}
	s.leave()
	s.sessions.dropAll()
	s.agents.dropAll()
	s.dropBashStreams()
	return connect.NewResponse(&shimv1.DetachSessionResponse{Result: &shimv1.DetachSessionResponse_Success{
		Success: &shimv1.DetachSessionSuccess{Detached: &shimv1.DetachedSession{CarryPath: path}},
	}}), nil
}

func detachRefused(detail string, failure *shimv1.DetachSessionFailure) *shimv1.DetachSessionResponse {
	failure.Detail = detail
	return &shimv1.DetachSessionResponse{Result: &shimv1.DetachSessionResponse_Failure{Failure: failure}}
}

// attachSession starts the session kept at PATH: a running session goes on, so
// its turn, its asks and its shells are the ones the last fake held. An
// unreadable file is the real shim's `attach_failed`, and this process then
// leaves on the daemon's hang-up as the real one does.
func (s *server) attachSession(path string) *shimv1.StartSessionResponse {
	if err := s.readCarry(path); err != nil {
		s.leave()
		return &shimv1.StartSessionResponse{Result: &shimv1.StartSessionResponse_Failure{Failure: &shimv1.StartSessionFailure{
			Detail: err.Error(),
			Cause:  &shimv1.StartSessionFailure_AttachFailed{AttachFailed: &shimv1.StartSessionAttachFailed{}},
		}}}
	}
	return &shimv1.StartSessionResponse{Result: &shimv1.StartSessionResponse_Success{
		Success: &shimv1.StartSessionSuccess{Session: s.startedSession()},
	}}
}

// leave marks the process as one that exits on the daemon's hang-up and
// releases both kernel locks with the session.
func (s *server) leave() {
	s.mu.Lock()
	s.leaving = true
	s.mu.Unlock()
	if s.releaseLocks != nil {
		s.releaseLocks()
	}
}

// writeCarry keeps the session in one file and answers its path.
func (s *server) writeCarry() (string, error) {
	c := codec{}
	s.bashMu.Lock()
	s.mu.Lock()
	s.book.mu.Lock()
	file := carryFile{
		Shape: s.carryShape(), VendorID: s.vendorID, Resumed: s.resumed, Started: c.encode(s.started),
		LiveNowSet: s.liveNowSet, Minted: s.book.minted,
		Entries: map[string][]string{}, BashStarts: map[string]string{}, BashEndings: map[string]string{},
		OpenPermissions: map[string]carriedPermission{},
	}
	if s.turnInFlight != nil {
		file.TurnInFlight = s.turnInFlight.GetValue()
	}
	if s.adoptedTurn != nil {
		file.AdoptedTurn = s.adoptedTurn.GetValue()
	}
	for _, turn := range s.joiningTurns {
		file.JoiningTurns = append(file.JoiningTurns, turn.GetValue())
	}
	for _, item := range s.liveNow {
		file.LiveNow = append(file.LiveNow, c.encode(item))
	}
	for agent, entries := range s.book.entries {
		for _, at := range entries {
			file.Entries[agent] = append(file.Entries[agent], c.encode(at))
		}
	}
	for _, ask := range s.book.asks {
		file.Asks = append(file.Asks, c.encode(ask))
	}
	for key, bash := range s.bashStarts {
		file.BashStarts[key] = c.encode(bash)
	}
	for key, bash := range s.bashEndings {
		file.BashEndings[key] = c.encode(bash)
	}
	for ask, open := range s.openPermissions {
		file.OpenPermissions[ask] = carriedPermission{Agent: open.agent, Gated: open.gated.GetValue()}
	}
	body, err := json.Marshal(file)
	s.book.mu.Unlock()
	s.mu.Unlock()
	s.bashMu.Unlock()
	if c.err != nil {
		return "", fmt.Errorf("fakeshim: encode the let-go session: %w", c.err)
	}
	if err != nil {
		return "", fmt.Errorf("fakeshim: encode the let-go session: %w", err)
	}
	if err := os.MkdirAll(s.carryDir, 0o700); err != nil {
		return "", fmt.Errorf("fakeshim: make the let-go session's directory: %w", err)
	}
	path := filepath.Join(s.carryDir, "carry-"+file.VendorID+".json")
	if err := os.WriteFile(path, body, 0o600); err != nil {
		return "", fmt.Errorf("fakeshim: keep the let-go session: %w", err)
	}
	return path, nil
}

// readCarry takes the session kept at path over, spending the file.
func (s *server) readCarry(path string) error {
	body, err := os.ReadFile(path)
	if err != nil {
		return fmt.Errorf("fakeshim: read the let-go session: %w", err)
	}
	if err := os.Remove(path); err != nil {
		return fmt.Errorf("fakeshim: spend the let-go session: %w", err)
	}
	var file carryFile
	if err := json.Unmarshal(body, &file); err != nil {
		return fmt.Errorf("fakeshim: decode the let-go session: %w", err)
	}
	if file.Shape != s.carryShape() {
		return fmt.Errorf("fakeshim: the let-go session is shaped %q, and this fake reads %q", file.Shape, s.carryShape())
	}
	c := codec{}
	started := &conversationv1.SessionStarted{}
	c.decode(file.Started, started)
	// The build a session states is the shim's that serves it now.
	started.GetRuntime().ShimBuildSha = s.buildSHA()

	s.book.mu.Lock()
	s.book.minted = file.Minted
	s.book.entries = map[string][]*conversationv1.HistoryEntryAt{}
	for agent, entries := range file.Entries {
		s.book.entries[agent] = decodeAll[conversationv1.HistoryEntryAt](&c, entries)
		s.book.keepLocked(agent)
	}
	s.book.asks = decodeAll[conversationv1.SessionOpenAsk](&c, file.Asks)
	s.book.mu.Unlock()

	s.bashMu.Lock()
	for key, bash := range file.BashEndings {
		s.bashEndings[key] = decodeOne[conversationv1.AgentBash](&c, bash)
	}
	s.bashMu.Unlock()

	s.mu.Lock()
	s.resumed, s.liveNowSet = file.Resumed, file.LiveNowSet
	s.liveNow = decodeAll[conversationv1.AgentDetachedWork](&c, file.LiveNow)
	s.turnInFlight, s.adoptedTurn = carriedTurn(file.TurnInFlight), carriedTurn(file.AdoptedTurn)
	s.joiningTurns = nil
	for _, turn := range file.JoiningTurns {
		s.joiningTurns = append(s.joiningTurns, carriedTurn(turn))
	}
	for key, bash := range file.BashStarts {
		s.bashStarts[key] = decodeOne[conversationv1.AgentBash](&c, bash)
	}
	for ask, open := range file.OpenPermissions {
		s.openPermissions[ask] = openPermission{agent: open.Agent, gated: &conversationv1.AgentActivityId{Value: open.Gated}}
	}
	s.mu.Unlock()
	if c.err != nil {
		return fmt.Errorf("fakeshim: decode the let-go session: %w", c.err)
	}
	s.noteVendorSession(&shimv1.StartSessionResponse{Result: &shimv1.StartSessionResponse_Success{
		Success: &shimv1.StartSessionSuccess{Session: started},
	}})
	return nil
}

// carriedTurn is the turn VALUE names, nil for none.
func carriedTurn(value string) *conversationv1.TurnId {
	if value == "" {
		return nil
	}
	return &conversationv1.TurnId{Value: value}
}

// codec encodes and decodes the file's messages, keeping its first failure.
type codec struct{ err error }

func (c *codec) encode(msg proto.Message) string {
	raw, err := proto.Marshal(msg)
	if err != nil && c.err == nil {
		c.err = err
	}
	return base64.StdEncoding.EncodeToString(raw)
}

func (c *codec) decode(from string, into proto.Message) {
	raw, err := base64.StdEncoding.DecodeString(from)
	if err == nil {
		err = proto.Unmarshal(raw, into)
	}
	if err != nil && c.err == nil {
		c.err = err
	}
}

func decodeOne[M any, P interface {
	*M
	proto.Message
}](c *codec, from string) *M {
	into := new(M)
	c.decode(from, P(into))
	return into
}

func decodeAll[M any, P interface {
	*M
	proto.Message
}](c *codec, from []string) []*M {
	var out []*M
	for _, one := range from {
		out = append(out, decodeOne[M, P](c, one))
	}
	return out
}
