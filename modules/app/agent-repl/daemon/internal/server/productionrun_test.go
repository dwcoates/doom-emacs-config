package server

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/merge"
)

// productionRunRequest asks RunProductionCheck of theHeldRepository.
func productionRunRequest() *connect.Request[agentreplv1.RunProductionCheckRequest] {
	return connect.NewRequest(&agentreplv1.RunProductionCheckRequest{Repository: theHeldRepository})
}

func TestARunProductionCheckAnswersTheMediatorToldAndRestatesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Merge.productionRunMediator = "ws-mediator"

	// Act
	resp, err := h.Client.RunProductionCheck(context.Background(), productionRunRequest())

	// Assert
	if err != nil || resp.Msg.GetSuccess().GetMediator().GetId() != "ws-mediator" {
		t.Fatalf("RunProductionCheck = %v, %v; want the mediator told", resp, err)
	}
	if len(h.Merge.productionRunScopes) != 1 || h.Merge.productionRunScopes[0] != theProductionScope || len(h.Verbs.restatedProduction) != 0 {
		t.Fatalf("runs %v, restated %v; want one run of %v and no restate", h.Merge.productionRunScopes, h.Verbs.restatedProduction, theProductionScope)
	}
}

func TestTheRunProductionCheckRefusalsAreAnswers(t *testing.T) {
	cases := []struct {
		name string
		arm  string
		got  func(*agentreplv1.RunProductionCheckError) bool
	}{
		{name: "an unknown repository", arm: merge.ArmUnknownRepository,
			got: func(e *agentreplv1.RunProductionCheckError) bool { return e.GetUnknownRepository() != nil }},
		{name: "a repository that checks no production", arm: merge.ArmProductionChecksOff,
			got: func(e *agentreplv1.RunProductionCheckError) bool { return e.GetChecksOff() != nil }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.Merge.productionRunErr = &merge.RefusalError{Arm: tc.arm, Reason: "no run"}

			// Act
			resp, err := h.Client.RunProductionCheck(context.Background(), productionRunRequest())

			// Assert
			if err != nil || !tc.got(resp.Msg.GetError()) {
				t.Fatalf("RunProductionCheck = %v, %v; want the %s arm", resp, err, tc.arm)
			}
		})
	}
}

func TestARunProductionCheckThatFailsIsATransportError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Merge.productionRunErr = errors.New("the mediator could not be readied")

	// Act
	_, err := h.Client.RunProductionCheck(context.Background(), productionRunRequest())

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("RunProductionCheck = %v, want Internal", err)
	}
}

func TestRunProductionCheckRefusesARequestWithNoRepository(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, err := h.Client.RunProductionCheck(context.Background(), connect.NewRequest(&agentreplv1.RunProductionCheckRequest{}))

	// Assert
	if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Merge.productionRunScopes) != 0 {
		t.Fatalf("RunProductionCheck = %v, runs %v; want InvalidArgument and nothing asked", err, h.Merge.productionRunScopes)
	}
}
