package workspace

import (
	"context"
	"fmt"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/wsm"
)

// opRemoteLifecycle is the operation the fleet's acts for the remote lifecycle
// record under.
const opRemoteLifecycle = "daemon.workspace.remote_lifecycle"

// A WORKSPACE IN REMOTE CONTROL PAYS THE COLD READ WHERE AN ORDINARY ONE IS
// GATED (owner ruling, 2026-12-19, reversing the compaction of 2026-11-27): it
// resumes with its whole conversation and is never compacted automatically.
// The remote lifecycle (lifecycle/remote) has no gate and no park, so:
//
//   - a start the shim refuses cold (askToStartSession): payInPlaceOfGate
//     retries the same start with the pay remediation, on the same shim;
//   - a live session whose cache lapsed is left as it is: the vendor CLI keeps
//     it, and the next claude.ai prompt pays the read the moment it arrives.

// payInPlaceOfGate answers a cold refusal of the remote-control workspace WS
// by starting again with the pay remediation, the one a cold gate's pay answer
// sends.
func (f *Fleet) payInPlaceOfGate(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, client shimclient.Client, src source, session wsm.Session, configDir string, cold *conversationv1.SessionCold) (*conversationv1.SessionStarted, error) {
	fields := dlog.Context{"vendor_session_id": src.VendorSessionID, "context_tokens": cold.GetContextTokens()}
	if src.ColdRemediation != nil {
		// A RESUME THAT ALREADY CARRIES A REMEDIATION WAS REFUSED COLD DESPITE
		// IT, and the remote lifecycle has no gate to state again.
		log.Error(opRemoteLifecycle, "the shim refused the remote-control workspace's paying resume as cold again, and the remote lifecycle has no cold gate to stand", dlog.Merge(fields, dlog.Context{
			"invariant_violation": "a remediated resume is never refused cold", "remediation": remediationName(src.ColdRemediation),
		}))
		return nil, fmt.Errorf("start session for %q: the shim refused the paying resume as cold again", ws)
	}
	log.Info(opRemoteLifecycle, "the shim refused the remote-control workspace's resume cold; it has no gate, so the resume pays the cold read", fields)
	src.ColdRemediation = payRemediation()
	return f.askToStartSession(ctx, log, ws, client, src, session, configDir)
}
