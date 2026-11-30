package workspace

import (
	"context"
	"fmt"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/lifecycle/remote"
	"agent-repld/internal/shimclient"
	"agent-repld/internal/shimlife"
	"agent-repld/internal/wsm"
)

// opRemoteLifecycle is the operation the fleet's acts for the remote lifecycle
// record under.
const opRemoteLifecycle = "daemon.workspace.remote_lifecycle"

// A WORKSPACE IN REMOTE CONTROL IS COMPACTED WHERE AN ORDINARY ONE IS GATED
// (owner ruling, 2026-11-27). The remote lifecycle (lifecycle/remote) has no
// gate and no park, so the two places the fleet would stand a cold gate are
// answered here instead, by the compaction an agent's pass of a gate makes (the
// default summarizer, Haiku, the whole context):
//
//   - a start the shim refuses cold (askToStartSession): compactInPlaceOfGate
//     retries the same start with the compaction as its remediation, on the
//     same shim;
//   - a live session whose cache lapsed (CompactInSession): the shim is
//     replaced by one that resumes the conversation compacted, which puts the
//     bridge back (reapplyRemoteControl) and so keeps claude.ai's session.
//
// Both run when the gate would have been raised, never when a remote prompt
// arrives: the vendor CLI runs a claude.ai prompt the moment it arrives.

// autoCompactRemediation is the remediation of every automatic compaction.
func autoCompactRemediation(log dlog.Logger) (*conversationv1.SessionColdRemediation, error) {
	compact, _ := coldCompactMenu()
	return compactRemediation(log, ServedColdGate{Compact: compact}, defaultSummarizerAnswer())
}

// compactInPlaceOfGate answers a cold refusal of the remote-control workspace
// WS by starting again with the compaction as its remediation.
func (f *Fleet) compactInPlaceOfGate(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, client shimclient.Client, src source, session wsm.Session, configDir string, cold *conversationv1.SessionCold, life *remote.Lifecycle) (*conversationv1.SessionStarted, error) {
	fields := dlog.Context{"vendor_session_id": src.VendorSessionID, "context_tokens": cold.GetContextTokens()}
	if src.ColdRemediation != nil {
		// A RESUME THAT ALREADY CARRIES A REMEDIATION WAS REFUSED COLD DESPITE
		// IT, and the remote lifecycle has no gate to state again.
		log.Error(opRemoteLifecycle, "the shim refused the remote-control workspace's compacting resume as cold again, and the remote lifecycle has no cold gate to stand", dlog.Merge(fields, dlog.Context{
			"invariant_violation": "a remediated resume is never refused cold", "remediation": remediationName(src.ColdRemediation),
		}))
		return nil, fmt.Errorf("start session for %q: the shim refused the compacting resume as cold again", ws)
	}
	remediation, err := autoCompactRemediation(log)
	if err != nil {
		return nil, fmt.Errorf("start session for %q: %w", ws, err)
	}
	log.Info(opRemoteLifecycle, "the shim refused the remote-control workspace's resume cold; it has no gate, so the resume is compacted by Haiku instead", fields)
	src.ColdRemediation = remediation
	return f.askToStartSession(ctx, log, ws, client, src, session, configDir)
}

// CompactInSession implements remote.Session: it replaces the shim of the
// remote-control workspace WS, whose cache lapsed, by one that resumes its
// conversation compacted by Haiku. It answers remote.ErrBusy, doing nothing,
// while the session is busy (Fleet.busy): a turn or live detached work runs on
// it, or its vendor states itself busy, as it does while a vendor-error retry
// is owed.
func (f *Fleet) CompactInSession(ctx context.Context, ws ids.WorkspaceID, cold *conversationv1.SessionCold) error {
	log := f.logFor(ctx, ws)
	gate := f.startGate(ws)
	gate.Lock()
	defer gate.Unlock()
	if f.busy(ws) {
		return remote.ErrBusy
	}
	session, found, err := f.deps.DB.Session(ctx, ws)
	if err != nil {
		return fmt.Errorf("read the session record: %w", err)
	}
	if !found || session.VendorSessionID == "" {
		log.Info(opRemoteLifecycle, "the remote-control workspace has no recorded conversation to compact", nil)
		return nil
	}
	record, err := f.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return fmt.Errorf("read the workspace: %w", err)
	}
	remediation, err := autoCompactRemediation(log)
	if err != nil {
		return err
	}
	f.mu.Lock()
	entry, held := f.sessions[ws]
	if held {
		f.removeStoodDownLocked(ws)
	}
	f.mu.Unlock()
	if !held {
		log.Info(opRemoteLifecycle, "the remote-control workspace holds no shim; its next bring-up resumes the conversation and compacts it if it is cold", nil)
		return nil
	}
	if err := f.teardown(shimlife.WithStandDown(ctx, shimlife.StandDownColdGate), ws, entry, false, "the remote-control session's cache lapsed; its shim is replaced by one that resumes the conversation compacted"); err != nil {
		return fmt.Errorf("stand the shim down for the compaction: %w", err)
	}
	src := source{VendorSessionID: session.VendorSessionID, ColdRemediation: remediation}.withRecord(record)
	next, err := f.spawnAtGate(ctx, log, ws, record, session, src, "CompactAtLapse")
	if err != nil {
		return fmt.Errorf("bring up the shim that compacts the conversation: %w", err)
	}
	return f.resumeThrough(ctx, log, ws, next, record, session, ColdResume{VendorSessionID: session.VendorSessionID, Remediation: remediation})
}
