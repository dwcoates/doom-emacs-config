package server

import (
	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"
)

// The agent API's required choices, spelled once for every test request.

// userOrWorkspaceOriginator is the originator of every create the user or a
// workspace makes.
func userOrWorkspaceOriginator() *zettelv1.WorkspaceOriginator {
	return &zettelv1.WorkspaceOriginator{Originator: &zettelv1.WorkspaceOriginator_UserOrWorkspace{UserOrWorkspace: &zettelv1.WorkspaceOriginatorUserOrWorkspace{}}}
}

// emojiAckOriginator is the originator of a create the Slack emoji-ack system
// makes.
func emojiAckOriginator() *zettelv1.WorkspaceOriginator {
	return &zettelv1.WorkspaceOriginator{Originator: &zettelv1.WorkspaceOriginator_EmojiAck{EmojiAck: &zettelv1.WorkspaceOriginatorEmojiAck{}}}
}

func userRequester() *zettelv1.WorkspaceRequester {
	return &zettelv1.WorkspaceRequester{Asker: &zettelv1.WorkspaceRequester_User{User: &zettelv1.WorkspaceRequesterUser{}}}
}

func workspaceRequester(ws *workspacev1.WorkspaceRef) *zettelv1.WorkspaceRequester {
	return &zettelv1.WorkspaceRequester{Asker: &zettelv1.WorkspaceRequester_Workspace{Workspace: &zettelv1.WorkspaceRequesterWorkspace{Workspace: ws}}}
}

func freshContext() *zettelv1.WorkspaceContextOrigin {
	return &zettelv1.WorkspaceContextOrigin{Origin: &zettelv1.WorkspaceContextOrigin_Fresh{Fresh: &zettelv1.WorkspaceContextOriginFresh{}}}
}

func forkContext(ws *workspacev1.WorkspaceRef) *zettelv1.WorkspaceContextOrigin {
	return &zettelv1.WorkspaceContextOrigin{Origin: &zettelv1.WorkspaceContextOrigin_Fork{Fork: &zettelv1.WorkspaceContextOriginFork{Workspace: ws}}}
}

// peerRelationship is a peer, landing by default on the primary branch.
func peerRelationship() *zettelv1.WorkspaceRelationship {
	return &zettelv1.WorkspaceRelationship{Kind: &zettelv1.WorkspaceRelationship_Peer{Peer: &zettelv1.WorkspaceRelationshipPeer{}}}
}

// childRelationship is a child of PARENT.
func childRelationship(parent *workspacev1.WorkspaceRef) *zettelv1.WorkspaceRelationship {
	return &zettelv1.WorkspaceRelationship{Kind: &zettelv1.WorkspaceRelationship_Child{Child: &zettelv1.WorkspaceRelationshipChild{Parent: parent}}}
}

func backPlacement() *zettelv1.MergeQueuePlacement {
	return &zettelv1.MergeQueuePlacement{Place: &zettelv1.MergeQueuePlacement_Back{Back: &zettelv1.MergeQueuePlacementBack{}}}
}

func frontPlacement() *zettelv1.MergeQueuePlacement {
	return &zettelv1.MergeQueuePlacement{Place: &zettelv1.MergeQueuePlacement_Front{Front: &zettelv1.MergeQueuePlacementFront{}}}
}

// validCreate is a well-formed standard create in repo-1, changed by EDIT.
func validCreate(edit func(*zettelv1.CreateWorkspaceRequest)) *zettelv1.CreateWorkspaceRequest {
	req := &zettelv1.CreateWorkspaceRequest{
		Repository:    &workspacev1.RepositoryRef{Id: "repo-1"},
		Form:          &zettelv1.CreateWorkspaceRequest_Standard{Standard: &zettelv1.CreateWorkspaceStandard{Relationship: peerRelationship()}},
		Requester:     userRequester(),
		ContextOrigin: freshContext(),
		Originator:    userOrWorkspaceOriginator(),
	}
	if edit != nil {
		edit(req)
	}
	return req
}
