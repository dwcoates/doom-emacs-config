package server

import (
	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
)

// THE EDITOR PROMPTS: a sidebar button whose answer must be typed or picked,
// which the webapp cannot take, is relayed to every connected Emacs, which
// opens the prompt (the new-thread prompt, the repository picker). Every such
// verb answers the same way: success once an Emacs was asked, or `no_editor`
// when none is connected to ask.

// armNoEditor is the refusal arm of an editor prompt no Emacs was connected
// to open.
const armNoEditor = "no_editor"

// relayEditorPrompt pushes PUSH to every connected Emacs, asking it to open
// PROMPT, and answers whether an Emacs was reached. When none was, RESP is
// refused `no_editor` and the Connect error refuse answers is handed back.
func (s *server) relayEditorPrompt(rpc string, resp proto.Message, push *agentreplv1.WatchDaemonResponse, prompt string) (bool, *connect.Error) {
	reached := s.pushToEditors(rpc, push, everyEditor, nil)
	if reached == 0 {
		return false, s.refuse(s.log, rpc, resp, s.fill(refusal{Arm: armNoEditor, Reason: "no Emacs is connected to open the " + prompt}))
	}
	s.log.Info(rpc, "asked the editors to open the {prompt}", dlog.Context{"prompt": prompt, "editors": reached})
	return true, nil
}
