package topbar

import "agent-repld/internal/ids"

// THE SESSION FIGURES a parent's footer draws on its child's row
// (frontend.v1.FooterChildRow tokens and model): the figures this strip
// states for the child's own session, told to whoever draws them elsewhere.

// SessionFigures are a workspace's session figures as this strip states them.
type SessionFigures struct {
	// Tokens is the context the workspace's sessions have held across every
	// cut, the context chip's session total. Read only while TokensKnown.
	Tokens int64
	// TokensKnown reports that the session has stated a context reading, or
	// a cut has banked one, so Tokens is a figure and not an absence.
	TokensKnown bool
	// Model is the session's effective model, empty before it states one.
	Model string
}

// SessionFiguresSink is told a workspace's session figures after each fact
// the strip takes, in the order the facts were taken. It is called under the
// resolver's lock, and must neither block nor call back into it.
type SessionFiguresSink func(ws ids.WorkspaceID, figures SessionFigures)

// sessionFigures are S's session figures.
func sessionFigures(s *wsState) SessionFigures {
	return SessionFigures{
		Tokens:      sessionTotalTokens(s),
		TokensKnown: s.contextUsage != nil || s.bankedTokens > 0 || (s.coldGate && s.coldGateTokens > 0),
		Model:       s.model,
	}
}

// BindSessionFigures implements Resolver: it installs the sink and states
// every workspace's current figures to it, so a row drawn before the bind is
// caught up.
func (r *resolver) BindSessionFigures(sink SessionFiguresSink) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.sessionFigures = sink
	for ws, s := range r.states {
		sink(ws, sessionFigures(s))
	}
}

// tellSinksLocked states S's facts to every bound sink. Called under the
// lock by every mutation, so each sink sees the facts in the order taken.
func (r *resolver) tellSinksLocked(ws ids.WorkspaceID, s *wsState) {
	if r.contextFill != nil {
		r.contextFill(ws, contextTokens(s), windowFill(s))
	}
	if r.sessionFigures != nil {
		r.sessionFigures(ws, sessionFigures(s))
	}
}
