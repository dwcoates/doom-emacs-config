package server

import (
	"context"
	"errors"
	"strings"
	"testing"

	"connectrpc.com/connect"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/workspace"
	"zettel/daemon/internal/wsm"
)

// holdingBypass makes the test workspace hold its repository's queue bypass
// mode.
func holdingBypass(h *harness) {
	h.DB.bypass = map[ids.WorkspaceID]wsm.QueueBypass{testWorkspaceID: {Holds: true}}
}

// bypassOneShotCreate is a one-shot create the test workspace asks for.
func bypassOneShotCreate(h *harness) *zettelv1.CreateWorkspaceRequest {
	req := validCreate(func(r *zettelv1.CreateWorkspaceRequest) {
		r.Form = &zettelv1.CreateWorkspaceRequest_OneShot{OneShot: &zettelv1.CreateWorkspaceOneShot{
			Prompt: workspace.SaidText("fix the feed"), Relationship: peerRelationship()}}
		r.Requester = workspaceRequester(ref())
	})
	req.Repository = registeredRepoRef(h)
	return req
}

// bypassStandardCreate is a standard create the test workspace asks for,
// under RELATIONSHIP.
func bypassStandardCreate(h *harness, relationship *zettelv1.WorkspaceRelationship) *zettelv1.CreateWorkspaceRequest {
	req := validCreate(func(r *zettelv1.CreateWorkspaceRequest) {
		r.Form = &zettelv1.CreateWorkspaceRequest_Standard{Standard: &zettelv1.CreateWorkspaceStandard{
			InitialPrompt: workspace.SaidText("fix the feed"), Relationship: relationship}}
		r.Requester = workspaceRequester(ref())
	})
	req.Repository = registeredRepoRef(h)
	return req
}

// TestEveryCreateAskedWhileHoldingTheBypassModeIsRefused covers the owner's
// ruling (2026-12-21, reversing 2026-11-14's): a workspace in queue bypass
// mode does its own work, so no form of create it asks for is made.
func TestEveryCreateAskedWhileHoldingTheBypassModeIsRefused(t *testing.T) {
	tests := []struct {
		name string
		req  func(h *harness) *zettelv1.CreateWorkspaceRequest
	}{
		{name: "a peer", req: func(h *harness) *zettelv1.CreateWorkspaceRequest {
			return bypassStandardCreate(h, peerRelationship())
		}},
		{name: "a child", req: func(h *harness) *zettelv1.CreateWorkspaceRequest {
			return bypassStandardCreate(h, childRelationship(ref()))
		}},
		{name: "a one-shot", req: bypassOneShotCreate},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			holdingBypass(h)
			h.Verbs.createRec = wsm.Workspace{ID: "ws-created", Dir: "/tmp/ws", Name: "minted"}

			// Act
			resp, err := h.Client.CreateWorkspace(context.Background(), connect.NewRequest(tt.req(h)))

			// Assert
			if err != nil || resp.Msg.GetError().GetRequestedWhileBypassingQueue() == nil || len(h.Verbs.createSpecs) != 0 {
				t.Fatalf("CreateWorkspace = %v, %v (creates %d); want requested_while_bypassing_queue and no create", resp, err, len(h.Verbs.createSpecs))
			}
		})
	}
}

func TestAOneShotAskedWithoutTheBypassModeIsCreated(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Verbs.createRec = wsm.Workspace{ID: "ws-created", Dir: "/tmp/ws", Name: "minted"}

	// Act
	resp, err := h.Client.CreateWorkspace(context.Background(), connect.NewRequest(bypassOneShotCreate(h)))

	// Assert
	if err != nil || resp.Msg.GetSuccess() == nil {
		t.Fatalf("CreateWorkspace = %v, %v; want success", resp, err)
	}
}

func TestMarkingAWorkspaceHoldingTheBypassModeAOneShotIsRefused(t *testing.T) {
	// Arrange
	h := newHarness(t)
	holdingBypass(h)

	// Act
	_, err := h.Client.SetWorkspaceOneShot(context.Background(), connect.NewRequest(&zettelv1.SetWorkspaceOneShotRequest{
		Workspace: ref(), Requester: workspaceRequester(ref()), OneShot: true}))

	// Assert
	if err == nil || !strings.Contains(err.Error(), "queue bypass mode") || len(h.Verbs.api.oneShots) != 0 {
		t.Fatalf("err %v, marks %+v; want the bypass refusal and no mark", err, h.Verbs.api.oneShots)
	}
}

func TestAOneShotMarkWhoseStandingCannotBeReadFails(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.DB.bypassErr = errors.New("store down")

	// Act
	_, err := h.Client.SetWorkspaceOneShot(context.Background(), connect.NewRequest(&zettelv1.SetWorkspaceOneShotRequest{
		Workspace: ref(), Requester: workspaceRequester(ref()), OneShot: true}))

	// Assert
	if err == nil || len(h.Verbs.api.oneShots) != 0 {
		t.Fatalf("err %v, marks %+v; want the read's failure and no mark", err, h.Verbs.api.oneShots)
	}
}
