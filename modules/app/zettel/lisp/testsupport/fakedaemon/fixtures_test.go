package main

import (
	conversationv1 "zettel/proto/conversation/v1"
	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"
)

// workspaceRef is the one echo token the tests hand back verbatim.  Its id is
// opaque by contract: nothing here parses or constructs it from the dir.
var workspaceRef = workspacev1.WorkspaceRef{Id: "ws-test", Dir: "/tmp/ws-test"}

// completeSubmit is the smallest SubmitPromptRequest that satisfies the
// validation invariant: the workspace ref (landing 2), the said content, an
// idempotency key, and an origin that is not UNSPECIFIED.  `feed` stays
// unset — the root composer submits to the session, not to a sub-feed.
func completeSubmit(key string) *zettelv1.SubmitPromptRequest {
	return &zettelv1.SubmitPromptRequest{
		Workspace:      &workspaceRef,
		Said:           &conversationv1.UserSaid{Content: &conversationv1.UserContent{}},
		IdempotencyKey: key,
		Origin:         conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT,
	}
}

// emacsWatchDaemon is the WatchDaemon request Emacs sends: the client arm is
// REQUIRED, and the Emacs arm must state the elisp it has loaded and whether
// Emacs is focused.
func emacsWatchDaemon() *zettelv1.WatchDaemonRequest {
	return &zettelv1.WatchDaemonRequest{
		Client: &zettelv1.WatchDaemonRequest_Emacs{
			Emacs: &zettelv1.WatchDaemonEmacs{ElispBuild: "fixture-elisp-build", Focus: unfocused(), Instance: instance()},
		},
	}
}

// instance is the Emacs process identity every fixture Emacs states.
func instance() *zettelv1.EditorInstance {
	return &zettelv1.EditorInstance{Value: "fixture-emacs"}
}

// unfocused is the EditorFocus an unfocused Emacs states.
func unfocused() *zettelv1.EditorFocus {
	return &zettelv1.EditorFocus{Focus: &zettelv1.EditorFocus_Unfocused{Unfocused: &zettelv1.EditorFocusUnfocused{}}}
}

// emacsWatchDaemonJSON is emacsWatchDaemon's protojson spelling, for the tests
// that speak the wire by hand.
const emacsWatchDaemonJSON = `{"emacs":{"elispBuild":"fixture-elisp-build","focus":{"unfocused":{}},"instance":{"value":"fixture-emacs"}}}`
