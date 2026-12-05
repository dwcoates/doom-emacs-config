package workspace

import (
	"context"
	"errors"
	"fmt"

	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// opFileIntoSpace is the operation a filing's records carry.
const opFileIntoSpace = "daemon.workspace.file_into_space"

// The arms a filing refuses under beside the retarget's own
// (agentrepl.v1.SetWorkspaceParentError).
const (
	// ArmLeadsASpace is a filing of a workspace that leads a space.
	ArmLeadsASpace = "leads_a_space"
	// ArmMergeQueueSpace is a filing into the merge queue's space.
	ArmMergeQueueSpace = "merge_queue_space"
	// ArmSubsectionExists is a new subsection whose name an open subsection
	// carries. The arm carries `subsection`, that subsection's lead.
	ArmSubsectionExists = "subsection_exists"
)

// FileIntoSpace files workspace WS into a space, or into a new subsection
// made with it (wsm.FileIntoSpace), and republishes the roster.
//
// IT TELLS NOBODY. Filing never changes where the workspace's merge lands, so
// there is no new target to tell it of, and the space's lead is never told of
// a workspace filed into its space (ruling B35).
func (v *verbs) FileIntoSpace(ctx context.Context, ws ids.WorkspaceID, filing wsm.Filing) error {
	_, log, err := v.owned(ctx, rpcSetParent, ws)
	if err != nil {
		return err
	}
	fields := dlog.Context{"filing": filing.String()}
	lead, err := v.deps.DB.FileIntoSpace(ctx, ws, filing)
	var exists *wsm.SubsectionExistsError
	switch {
	case errors.Is(err, wsm.ErrLeadsASpace):
		return refuse(log, rpcSetParent, ArmLeadsASpace, err.Error(), false)
	case errors.Is(err, wsm.ErrMergeQueueSpace):
		return refuse(log, rpcSetParent, ArmMergeQueueSpace, err.Error(), false)
	case errors.As(err, &exists):
		return refuseWith(log, rpcSetParent, ArmSubsectionExists, err.Error(), false,
			map[string]any{"subsection": &workspacev1.WorkspaceRef{Id: string(exists.Lead)}})
	case errors.Is(err, wsm.ErrOtherRepository):
		return refuse(log, rpcSetParent, ArmUnknownParent, "a space holds only workspaces of its own repository: "+err.Error(), true)
	case refusedByFamily(log, opFileIntoSpace, err):
		return err
	case errors.Is(err, wsm.ErrNotFound):
		// owned() read the record a moment ago: a forget raced the filing.
		return refuse(log, rpcSetParent, ArmUnknownWorkspace,
			fmt.Sprintf("workspace %q was forgotten before its filing was recorded", ws), true)
	case err != nil:
		log.Error(opFileIntoSpace, "could not file the workspace into its space", dlog.WithCause(fields, err))
		return fmt.Errorf("file %q into a space: %w", ws, err)
	}
	fields["space"] = string(lead)
	log.Info(opFileIntoSpace, "filed the workspace into its space; its merge lands where it did", fields)
	v.republishRegistry(ctx, log, opFileIntoSpace)
	return nil
}
