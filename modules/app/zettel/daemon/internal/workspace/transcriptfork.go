package workspace

import (
	"errors"
	"fmt"

	"zettel/daemon/internal/account"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/namingdigest"
)

// A TRANSCRIPT FORK (zettel.v1.WorkspaceContextOriginTranscript) forks a
// conversation no workspace holds any more, by its file. It is an OWN fork of
// the new workspace (wsm.PendingFork.Transcript): the bring-up copies the
// whole file through the vendor's fork exactly as it copies a workspace's own
// parked conversation (Fleet.makeOwnFork), so the cwd and project remapping,
// the compaction boundary repair and the import across account roots are the
// shim's one fork path, never a second one.

// transcriptRefusalArms is the create's arm for each reason a path is no
// transcript to fork.
var transcriptRefusalArms = map[account.TranscriptSourceRefusal]string{
	account.TranscriptMissing:    ArmTranscriptMissing,
	account.TranscriptUnreadable: ArmTranscriptUnreadable,
	account.NotATranscript:       ArmNotATranscript,
}

// readForkTranscript reads PATH as the transcript a create forks, refusing a
// path that is no transcript on its arm (recorded at INFO by refuseWith).
func readForkTranscript(log dlog.Logger, path string) (account.TranscriptSource, error) {
	source, err := account.ReadTranscriptSource(path, namingdigest.MaxPrompts)
	var refused *account.TranscriptSourceError
	if errors.As(err, &refused) {
		arm, known := transcriptRefusalArms[refused.Refusal]
		if !known {
			panic(fmt.Sprintf("workspace: the transcript refusal %d has no create arm", refused.Refusal))
		}
		fields := map[string]any{"path": refused.Path}
		if refused.Refusal != account.TranscriptMissing {
			fields["detail"] = refused.Detail
		}
		return account.TranscriptSource{}, refuseWith(log, "CreateWorkspace", arm, refused.Error(), refused.Refusal == account.TranscriptMissing, fields)
	}
	if err != nil {
		// Every failure of the read is a refusal it names, so any other error
		// is a breach of ReadTranscriptSource's contract.
		panic(fmt.Sprintf("workspace: reading the transcript %q answered an error that names no refusal: %v", path, err))
	}
	log.Info(opCreate, "read the transcript the workspace forks", dlog.Context{
		"fork_transcript": source.Path, "vendor_session_id": source.VendorSessionID,
		"parent_dir": source.Dir, "parent_account_root": source.AccountRoot, "prompts": len(source.Prompts),
	})
	return source, nil
}

// transcriptNamingConversation is the digest a fork of SOURCE is named from:
// its most recent typed requests, as a workspace fork is named from its
// parent's (forkNamingConversation), or nothing when it holds none.
func transcriptNamingConversation(log dlog.Logger, source account.TranscriptSource) string {
	if len(source.Prompts) == 0 {
		log.Info(opCreate, "the transcript holds no typed request to name the fork from", dlog.Context{"fork_transcript": source.Path})
		return ""
	}
	return namingdigest.Compose(source.Prompts)
}
