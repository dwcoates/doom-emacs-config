package feed

import (
	frontendv1 "agentrepl/proto/frontend/v1"
)

// A HOVERED BUBBLE SHOWS WHAT IT IS, HOW LONG IT TOOK AND HOW LONG AGO IT WAS
// SENT OR SETTLED, IN THE FOOTER'S ACTIVITY CELL (owner request, 2026-11-19).
// The daemon states it as FeedRow.hover, by ONE rule over the row's kind,
// stamped on every publication by `upsert`, so every hoverable kind is
// stamped the same way and the client derives nothing per kind.
//
// Every instant is one the row already states (a card's clock, a merge's
// runtime, a response's usage stamp) or, for a prompt, the conversation place
// of the first entry that drew it (`recordPromptSent`), so a replay serves the
// same stamp. A prompt's instant is recorded HERE, on the one write path, for
// every site that draws a prompt (a delivered prompt, a subagent's
// commission, a message one agent sent another, the prompt queue's mirror),
// exactly as order.go mints a row's order key from the entry that first drew
// it; the mirror draws outside any entry, so its row has no instant until the
// conversation's own entry draws it.

// The labels a hover stamp opens with, one per hoverable kind.
const (
	hoverPrompt     = "Prompt"
	hoverResponse   = "Response"
	hoverToolCall   = "Tool call"
	hoverSkill      = "Skill"
	hoverHook       = "Hook"
	hoverPermission = "Permission"
	hoverQuestion   = "Question"
	hoverShell      = "Shell"
	hoverSubagent   = "Subagent"
	hoverMerge      = "Merge"
	hoverFixGate    = "Testing the fix"
	hoverTurnEnded  = "Turn ended"
	hoverChild      = "Child"
	hoverThinking   = "Thinking"
)

// The labels of the kinds that state no instant of their own, whose stamp
// reads the instant their row was drawn (`withDrawnInstant`).
const (
	hoverSeparation     = "Context change"
	hoverArtifact       = "Artifact"
	hoverPlan           = "Plan"
	hoverFindings       = "Findings"
	hoverSubagentResult = "Subagent result"
	hoverChessBoard     = "Chess board"
	hoverHotReload      = "Hot reload"
	hoverDetachedShell  = "Shell output"
	hoverColdGate       = "Cold gate"
	hoverMergeTab       = "Merge tab"
	hoverCommandPanel   = "Command"
	hoverCommandRefused = "Command refused"
	hoverPeerMessage    = "Agent message"
	hoverSubagentBadge  = "Subagent reported back"
	hoverMergeBadge     = "Merge reported back"
)

// stampHover states ROW's hover stamp from the row itself and, for a prompt,
// the instant F recorded for row ID, first recording the place of the entry S
// is drawing when none is known yet. EVERY row kind but a removal and the
// earlier-steps spinner is stamped (owner request, 2026-12-19), so a hover on
// any feed item shows when it happened.
func stampHover(s *wsState, f *feedState, id string, nowMs int64, row *frontendv1.FeedRow) {
	if row.GetRemoved() == nil {
		recordPromptSent(f, id, s.entryPlace.GetAtMs())
		recordPromptDrawn(f, id, nowMs)
	}
	row.Hover = hoverOf(row, f.sentAtMs[id])
}

// hoverOf answers ROW's hover stamp, SENT being the instant its row was first
// drawn (zero when none is known), or nil for a row that shows nothing when
// hovered. A stamp that states no instant of its own, neither a start nor an
// end, reads SENT, so a kind with no clock of its own (a compaction, a
// thinking bubble) still shows when it happened.
func hoverOf(row *frontendv1.FeedRow, sent int64) *frontendv1.FeedHoverStamp {
	stamp := ownHoverOf(row, sent)
	if stamp == nil {
		stamp = unclockedHoverOf(row)
	}
	if stamp != nil && stamp.StartedAtMs == 0 && stamp.AtMs == 0 {
		stamp.AtMs = sent
	}
	return stamp
}

// ownHoverOf answers the stamp of ROW's kinds that state their own instants.
func ownHoverOf(row *frontendv1.FeedRow, sent int64) *frontendv1.FeedHoverStamp {
	switch {
	case isPromptRow(row):
		return hoverStamp(hoverPrompt, 0, sent)
	case row.GetShellHead() != nil:
		shell := row.GetShellHead()
		return hoverStamp(hoverShell, shell.GetRuntime().GetStartedAtMs(), shell.GetSettled().GetEndedAtMs())
	case row.GetDetachedSubagent() != nil:
		return subagentHover(row.GetDetachedSubagent().GetSubagent())
	case row.GetPermission() != nil:
		return clockHover(hoverPermission, row.GetPermission().GetClock())
	case row.GetQuestion() != nil:
		return clockHover(hoverQuestion, row.GetQuestion().GetClock())
	case row.GetActivity() != nil:
		return activityHover(row.GetActivity())
	case row.GetTurnEnded() != nil:
		return hoverStamp(hoverTurnEnded, 0, row.GetTurnEnded().GetEndedAtMs())
	case row.GetChild() != nil:
		runtime := row.GetChild().GetHead().GetRuntime()
		return hoverStamp(hoverChild, runtime.GetStartedAtMs(), runtime.GetEndedAtMs())
	}
	return nil
}

// unclockedHoverOf answers the label-only stamp of ROW's kinds that state no
// instant of their own, or nil for a removal and the earlier-steps spinner,
// which draw no bubble to hover.
func unclockedHoverOf(row *frontendv1.FeedRow) *frontendv1.FeedHoverStamp {
	switch {
	case row.GetSeparation() != nil:
		return hoverStamp(hoverSeparation, 0, 0)
	case row.GetDetachedShell() != nil:
		return hoverStamp(hoverDetachedShell, 0, 0)
	case row.GetColdGate() != nil:
		return hoverStamp(hoverColdGate, 0, 0)
	case row.GetMergeTab() != nil:
		return hoverStamp(hoverMergeTab, 0, 0)
	case row.GetCommandPanel() != nil:
		return hoverStamp(hoverCommandPanel, 0, 0)
	case row.GetCommandRefused() != nil:
		return hoverStamp(hoverCommandRefused, 0, 0)
	case row.GetPeerMessage() != nil:
		return hoverStamp(hoverPeerMessage, 0, 0)
	case row.GetSubagentHandback() != nil:
		return hoverStamp(hoverSubagentBadge, 0, 0)
	case row.GetMergeHandback() != nil:
		return hoverStamp(hoverMergeBadge, 0, 0)
	case row.GetActivity() != nil:
		return unclockedActivityHover(row.GetActivity())
	}
	return nil
}

// unclockedActivityHover answers the label-only stamp of one unit of a turn's
// progress that states no instant of its own, or nil for a unit it does not
// know.
func unclockedActivityHover(act *frontendv1.FeedTurnActivity) *frontendv1.FeedHoverStamp {
	switch {
	case act.GetArtifact() != nil:
		return hoverStamp(hoverArtifact, 0, 0)
	case act.GetPlan() != nil:
		return hoverStamp(hoverPlan, 0, 0)
	case act.GetFindings() != nil:
		return hoverStamp(hoverFindings, 0, 0)
	case act.GetSubagentResult() != nil:
		return hoverStamp(hoverSubagentResult, 0, 0)
	case act.GetChessBoard() != nil:
		return hoverStamp(hoverChessBoard, 0, 0)
	case act.GetHotReload() != nil:
		return hoverStamp(hoverHotReload, 0, 0)
	}
	return nil
}

// activityHover answers the hover stamp of one unit of a turn's progress, or
// nil for a unit that shows nothing when hovered.
func activityHover(act *frontendv1.FeedTurnActivity) *frontendv1.FeedHoverStamp {
	switch {
	case act.GetResponse() != nil:
		return responseHover(act.GetResponse().GetUsage(), act.GetResponse().GetThinking())
	case act.GetSimpleToolCall() != nil:
		call := act.GetSimpleToolCall()
		return clockHover(named(hoverToolCall, call.GetName().GetText()), call.GetClock())
	case act.GetSkill() != nil:
		skill := act.GetSkill()
		return clockHover(named(hoverSkill, skill.GetInvocation().GetText()), skill.GetClock())
	case act.GetHook() != nil:
		return clockHover(hoverHook, act.GetHook().GetClock())
	case act.GetSubagent() != nil:
		return subagentHover(act.GetSubagent())
	case act.GetMerge() != nil:
		return mergeHover(act.GetMerge())
	case act.GetFixGate() != nil:
		return fixGateHover(act.GetFixGate())
	}
	return nil
}

// responseHover restates a response's usage stamp: its figure in its heat,
// and the span the figure counts. A response that has stated no usage yet
// shows its label alone.
func responseHover(usage *frontendv1.FeedResponseUsageStamp, thinking bool) *frontendv1.FeedHoverStamp {
	label := hoverResponse
	if thinking {
		label = hoverThinking
	}
	stamp := hoverStamp(label, usage.GetStartedAtMs(), usage.GetAtMs())
	if usage != nil {
		stamp.Tokens = &frontendv1.FeedHoverStampTokens{Text: usage.GetText(), Heat: usage.GetHeat()}
	}
	return stamp
}

// clockHover answers LABEL over a card's head clock: its start, and its end
// once it stopped. A card whose producer stated no clock shows its label alone.
func clockHover(label string, clock *frontendv1.FeedToolCardClock) *frontendv1.FeedHoverStamp {
	return hoverStamp(label, clock.GetStartedAtMs(), clock.GetStopped().GetEndedAtMs())
}

// subagentHover answers a subagent card's stamp, named by its label.
func subagentHover(sub *frontendv1.FeedSubagent) *frontendv1.FeedHoverStamp {
	return hoverStamp(named(hoverSubagent, sub.GetLabel().GetText()),
		sub.GetRuntime().GetStartedAtMs(), sub.GetSettled().GetEndedAtMs())
}

// mergeHover answers a merge bubble's stamp: its runtime, ended by whichever
// way it ended.
func mergeHover(merge *frontendv1.FeedMerge) *frontendv1.FeedHoverStamp {
	ended := merge.GetSuccess().GetEndedAtMs()
	if failed := merge.GetError(); failed != nil {
		ended = failed.GetEndedAtMs()
	}
	return hoverStamp(hoverMerge, merge.GetHead().GetRuntime().GetStartedAtMs(), ended)
}

// fixGateHover answers a fix gate's stamp: the run's start, and its end once
// it settled.
func fixGateHover(gate *frontendv1.FeedFixGate) *frontendv1.FeedHoverStamp {
	if settled := gate.GetSettled(); settled != nil {
		return hoverStamp(hoverFixGate, settled.GetStartedAtMs(), settled.GetEndedAtMs())
	}
	return hoverStamp(hoverFixGate, gate.GetLive().GetStartedAtMs(), 0)
}

// hoverStamp is the one composition of a stamp: LABEL, the span's start
// STARTED and the sent-or-settled instant AT, zero for either unknown.
func hoverStamp(label string, started, at int64) *frontendv1.FeedHoverStamp {
	return &frontendv1.FeedHoverStamp{
		Label:       &frontendv1.FeedHoverStampLabel{Text: label},
		StartedAtMs: started,
		AtMs:        at,
	}
}

// named answers LABEL followed by NAME, or LABEL alone when NAME is empty.
func named(label, name string) string {
	if name == "" {
		return label
	}
	return label + " " + name
}

// recordPromptSent records that the prompt row ID of feed F was sent at AT,
// epoch ms, the conversation place of the entry drawing it (zero outside any
// entry, which records nothing). The first known instant stays: a prompt
// restated by another store plane, re-drawn by a replay, or re-published
// while a later entry is drawn names the entry that first drew it.
func recordPromptSent(f *feedState, id string, at int64) {
	if at == 0 || (f.sentAtMs[id] != 0 && !f.sentDrawn[id]) {
		return
	}
	f.sentAtMs[id] = at
	delete(f.sentDrawn, id)
}

// recordRestoredDrawn gives the durable row ID of feed F, drawn again by a new
// daemon, the instant ROW's recorded hover stamp states, so the redraw shows
// when the row was first drawn rather than when this daemon drew it again. A
// stamp stating no instant records nothing. A stamp whose instant is the row's
// own restates it on every draw anyway, so the recorded instant matters only
// where the stamp reads the drawn one, and there it is exactly that instant.
// Like recordPromptDrawn's, it is a stand-in a conversation entry's place
// replaces.
func recordRestoredDrawn(f *feedState, id string, row *frontendv1.FeedRow) {
	if at := row.GetHover().GetAtMs(); at != 0 {
		recordPromptDrawn(f, id, at)
	}
}

// recordPromptDrawn gives the prompt row ID of feed F, drawn outside any
// conversation entry (the prompt queue's mirror of an accepted prompt), the
// instant NOW it was first drawn, so a hover over it shows a time at once. It
// is a stand-in: the place of the entry that later draws the prompt replaces
// it (`recordPromptSent`).
func recordPromptDrawn(f *feedState, id string, nowMs int64) {
	if f.sentAtMs[id] != 0 {
		return
	}
	f.sentAtMs[id] = nowMs
	f.sentDrawn[id] = true
}
