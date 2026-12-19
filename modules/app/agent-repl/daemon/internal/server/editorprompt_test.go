package server

import (
	"context"
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
)

// editorPromptVerbs are every verb that relays an editor prompt, each called
// as the webapp calls it and answering whether it was refused `no_editor`
// and whether it succeeded, so one table asserts they all answer through
// relayEditorPrompt's shape.
var editorPromptVerbs = []struct {
	rpc    string
	prompt string
	call   func(h *harness) (noEditor, success bool, err error)
	pushed func(*agentreplv1.WatchDaemonResponse) bool
}{
	{
		rpc:    "RequestNewThread",
		prompt: "new-thread prompt",
		call: func(h *harness) (bool, bool, error) {
			resp, err := h.Client.RequestNewThread(context.Background(), connect.NewRequest(&agentreplv1.RequestNewThreadRequest{}))
			if err != nil {
				return false, false, err
			}
			return resp.Msg.GetError().GetNoEditor() != nil, resp.Msg.GetSuccess() != nil, nil
		},
		pushed: func(m *agentreplv1.WatchDaemonResponse) bool { return m.GetNewThreadRequested() != nil },
	},
	{
		rpc:    "RequestAddRepository",
		prompt: "repository picker",
		call: func(h *harness) (bool, bool, error) {
			resp, err := h.Client.RequestAddRepository(context.Background(), connect.NewRequest(&agentreplv1.RequestAddRepositoryRequest{}))
			if err != nil {
				return false, false, err
			}
			return resp.Msg.GetError().GetNoEditor() != nil, resp.Msg.GetSuccess() != nil, nil
		},
		pushed: func(m *agentreplv1.WatchDaemonResponse) bool { return m.GetAddRepositoryRequested() != nil },
	},
}

func TestEveryEditorPromptWithNoEditorIsRefusedThroughTheRelay(t *testing.T) {
	for _, verb := range editorPromptVerbs {
		t.Run(verb.rpc, func(t *testing.T) {
			// Arrange
			records := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: records} })

			// Act
			noEditor, success, err := verb.call(h)

			// Assert
			if err != nil || !noEditor || success {
				t.Fatalf("no_editor = %v, success = %v, err = %v, want no_editor alone", noEditor, success, err)
			}
			rec, err := records.Await(context.Background(), dlog.RecordQuery{Operation: verb.rpc, Match: func(r dlog.Record) bool { return r.Template == "answered a typed refusal" }})
			if err != nil {
				t.Fatalf("await the refusal's record: %v", err)
			}
			if rec.Context["arm"] != armNoEditor || rec.Context["reason"] != "no Emacs is connected to open the "+verb.prompt {
				t.Fatalf("record = %+v, want the no_editor refusal naming the %s", rec, verb.prompt)
			}
		})
	}
}

func TestEveryEditorPromptReachesTheEmacsStreamThroughTheRelay(t *testing.T) {
	for _, verb := range editorPromptVerbs {
		t.Run(verb.rpc, func(t *testing.T) {
			// Arrange
			records := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: records} })
			emacs := openDaemonWatch(t, h, emacsWatch("b"), "sync-emacs")

			// Act
			noEditor, success, err := verb.call(h)

			// Assert
			if err != nil || !success || noEditor {
				t.Fatalf("no_editor = %v, success = %v, err = %v, want success alone", noEditor, success, err)
			}
			rec, err := records.Await(context.Background(), dlog.RecordQuery{Operation: verb.rpc, Match: func(r dlog.Record) bool { return r.Template == "asked the editors to open the {prompt}" }})
			if err != nil {
				t.Fatalf("await the relay's record: %v", err)
			}
			if rec.Context["prompt"] != verb.prompt || rec.Context["editors"] != 1 {
				t.Fatalf("record = %+v, want the %s relayed to one editor", rec, verb.prompt)
			}
			for emacs.Receive() {
				if verb.pushed(emacs.Msg()) {
					return
				}
			}
			t.Fatalf("the Emacs stream ended without the push: %v", emacs.Err())
		})
	}
}

func TestAnEditorPromptIsNeverPushedToAWebview(t *testing.T) {
	// Arrange
	h := newHarness(t)
	openDaemonWatch(t, h, webviewWatch(), "sync-webview")

	// Act
	resp, err := h.Client.RequestAddRepository(context.Background(), connect.NewRequest(&agentreplv1.RequestAddRepositoryRequest{}))

	// Assert
	if err != nil || resp.Msg.GetError().GetNoEditor() == nil {
		t.Fatalf("resp = %v, err = %v, want no_editor: a webview opens no prompt", resp, err)
	}
}
