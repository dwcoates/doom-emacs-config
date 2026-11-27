package ordinary

import (
	"context"
	"errors"
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"
)

type fakeGates struct {
	raised []*Lifecycle
	answer bool
	err    error
}

func (g *fakeGates) RaiseProjectedGate(_ context.Context, life *Lifecycle, _ *conversationv1.SessionCold) (bool, error) {
	g.raised = append(g.raised, life)
	return g.answer, g.err
}

func TestARaisedColdGateGoesThroughTheLifecycleItIsRaisedFor(t *testing.T) {
	tests := []struct {
		name   string
		answer bool
		err    error
	}{
		{name: "a gate that stood", answer: true},
		{name: "a gate declined", answer: false},
		{name: "a gate that failed", err: errors.New("session unreadable")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			gates := &fakeGates{answer: tt.answer, err: tt.err}
			life := New("ws-1", gates)

			// Act
			got, err := life.RaiseColdGate(context.Background(), &conversationv1.SessionCold{})

			// Assert
			if got != tt.answer || !errors.Is(err, tt.err) {
				t.Fatalf("RaiseColdGate = %v, %v; want %v, %v", got, err, tt.answer, tt.err)
			}
			if len(gates.raised) != 1 || gates.raised[0] != life || life.Workspace() != "ws-1" {
				t.Fatalf("raised for %v, want the one lifecycle of ws-1", gates.raised)
			}
		})
	}
}

func TestALifecycleIsNotBuiltWithoutItsWorkspaceOrItsGateRaiser(t *testing.T) {
	tests := []struct {
		name  string
		build func()
	}{
		{name: "no workspace", build: func() { New("", &fakeGates{}) }},
		{name: "no gate raiser", build: func() { New("ws-1", nil) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatal("New returned, want a broken invariant to panic")
				}
			}()
			tt.build()
		})
	}
}
