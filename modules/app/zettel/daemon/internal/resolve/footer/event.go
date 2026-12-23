package footer

import (
	"strings"

	"google.golang.org/protobuf/reflect/protoreflect"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/protoarm"
	"zettel/daemon/internal/textline"
)

// THE EVENTS THE STRIP DOES NOT DRAW: something the session just did or just
// learned (a hook started, a task moved, a setting changed, the API answered
// again). The activity cell shows one source per status and an event is none
// of them (owner ruling, 2026-12-22), so each one is RECORDED, in the words a
// reader needs, for an agent working out what a session did.

// The events, spelled as their records' `event` field spells them.
const (
	eventAPIRestored         = "api_restored"
	eventCompactionConcluded = "compaction_concluded"
	eventContextInjected     = "context_injected"
	eventFault               = "fault"
	eventHook                = "hook"
	eventNetworkResume       = "network_resume"
	eventPushNotification    = "push_notification"
	eventQueryDied           = "query_died"
	eventSessionChange       = "session_change"
	eventTask                = "task"
	eventUpdated             = "updated"
)

// noteEvent records an event of the session. AGENT is the label of the
// subagent whose work it was, empty for the main agent; SAID is what happened.
func (r *resolver) noteEvent(ws ids.WorkspaceID, s *wsState, event, agent, said string) {
	r.logOf(ws, s).Debug("daemon.footer.event", "{event}: {said}; the strip draws no line for it",
		dlog.Context{"event": event, "agent": agent, "said": said})
}

// agentLabel is the label an event carries for work the agent `id` did:
// the subagent's label as the agents panel names it when a subagent row claims
// the agent, and empty for the main agent (and for any agent no row claims).
func (s *wsState) agentLabel(id string) string {
	row := s.subagentRow(id)
	if row == nil {
		return ""
	}
	return rowAgentLabel(row)
}

// rowAgentLabel is a subagent row's label for an event: its description,
// which is how the agents panel names the commission, or its type when the
// spawn carried none.
func rowAgentLabel(row *agentRow) string {
	if row.description != "" {
		return truncate(row.description, 48)
	}
	return row.label
}

// stageName names a submission stage for the record, and reports false for a
// stage the footer does not declare.
func stageName(stage SubmissionStage) (string, bool) {
	switch stage {
	case StageHeld:
		return "held", true
	case StageClassifying:
		return "classifying", true
	case StageInterjecting:
		return "interjecting", true
	case StageCoalesced:
		return "coalesced", true
	case StageAfterToolCall:
		return "after_tool_call", true
	default:
		return "unknown", false
	}
}

// taskCounts is the tracker's completed and total task counts, the same
// figures the ☑ chip draws.
func (s *wsState) taskCounts() (done, total uint32) {
	for _, row := range s.tasks {
		if row.status == taskCompleted {
			done++
		}
	}
	return done, uint32(len(s.tasks))
}

// ---- session changes -------------------------------------------------------

// sessionChangeText words a SessionUpdate arm
// that changes a session setting, and reports false for every other arm.
func sessionChangeText(update *conversationv1.SessionUpdate) (string, bool) {
	switch u := update.GetUpdate().(type) {
	case *conversationv1.SessionUpdate_ModelChanged:
		if name := u.ModelChanged.GetEffectiveModel().GetName(); name != "" {
			return "model → " + name, true
		}
		return "model changed", true
	case *conversationv1.SessionUpdate_PermissionModeChanged:
		return "permission mode → " + permissionModeName(u.PermissionModeChanged.GetPermissionMode()), true
	case *conversationv1.SessionUpdate_McpServer:
		return mcpServerText(u.McpServer), true
	default:
		return "", false
	}
}

// permissionModeName is the mode's arm name, rendered lowercase with spaces as
// every status cell renders an arm name. An unset mode reads "unstated".
func permissionModeName(mode *conversationv1.AgentPermissionMode) string {
	arm, ok := protoarm.Name(mode.ProtoReflect(), "mode")
	if !ok {
		return "unstated"
	}
	return armWords(arm)
}

// mcpServerText composes an MCP server's health change.
func mcpServerText(server *conversationv1.SessionMcpServer) string {
	lead := "mcp " + server.GetName()
	switch health := server.GetHealth().(type) {
	case *conversationv1.SessionMcpServer_Connected:
		return lead + " connected"
	case *conversationv1.SessionMcpServer_Failed:
		if why := health.Failed.GetError(); why != "" {
			return truncate(lead+" failed — "+textline.FirstNonBlank(why), DefaultWarningRowWidth)
		}
		return lead + " failed"
	case *conversationv1.SessionMcpServer_NeedsAuth:
		return lead + " needs auth"
	case *conversationv1.SessionMcpServer_Pending:
		return lead + " connecting"
	case *conversationv1.SessionMcpServer_Disabled:
		return lead + " disabled"
	default:
		return lead + " changed"
	}
}

// armWords renders an arm name lowercase with spaces, never underscores.
func armWords(name protoreflect.Name) string {
	return strings.ReplaceAll(string(name), "_", " ")
}
