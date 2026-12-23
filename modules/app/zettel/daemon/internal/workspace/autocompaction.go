package workspace

import (
	"context"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
	shimv1 "zettel/proto/shim/v1"
)

// opAutoCompaction is the operation every record of a workspace's
// auto-compaction change carries.
const opAutoCompaction = "daemon.workspace.auto_compaction"

// SetAutoCompaction implements Verbs: records whether WS's session never
// compacts itself (wsm.SetAutoCompactionOff), then switches a live session to
// it off the caller's goroutine. Every session start takes the setting from
// the record (agentProfile), so a session the switch misses, or one started
// later, still runs as recorded: nothing is put back after a start.
func (v *verbs) SetAutoCompaction(ctx context.Context, ws wsm.WorkspaceID, off bool) error {
	_, log, err := v.owned(ctx, "SetAutoCompaction", ws)
	if err != nil {
		return err
	}
	fields := dlog.Context{"off": off}
	changed, err := v.deps.DB.SetAutoCompactionOff(ctx, ws, off)
	if err != nil {
		log.Error(opAutoCompaction, "could not record the workspace's auto-compaction; its session is not switched", dlog.WithCause(fields, err))
		return fmt.Errorf("set the auto-compaction of %q: %w", ws, err)
	}
	if !changed {
		log.Debug(opAutoCompaction, "the workspace's auto-compaction already stood so; nothing is switched", fields)
		return nil
	}
	log.Info(opAutoCompaction, "recorded the workspace's auto-compaction; its live session is switched to it", fields)
	v.deps.Sessions.SwitchAutoCompaction(log, ws, off)
	return nil
}

// SwitchAutoCompaction switches WS's live session to OFF, or on, OFF THE
// CALLER'S GOROUTINE, under the fleet's lifetime (Detach), and answers at
// once. The caller has recorded the setting first, so every outcome leaves the
// session at it from its next start on: a session that is not up takes it from
// its profile. A refusal is recorded at ERROR.
func (f *Fleet) SwitchAutoCompaction(log dlog.Logger, ws ids.WorkspaceID, off bool) {
	f.Detach(ws, func(ctx context.Context) {
		fields := dlog.Context{"off": off}
		client, ok := f.Client(ws)
		if !ok {
			log.Info(opAutoCompaction, "the workspace has no live session; its next session starts with the recorded auto-compaction", fields)
			return
		}
		resp, err := client.SetSessionAutoCompaction(ctx, &shimv1.SetSessionAutoCompactionRequest{AutoCompaction: AutoCompactionOf(off)})
		switch {
		case switchFoundNoShim(err) || ctx.Err() != nil:
			log.Info(opAutoCompaction, "the auto-compaction switch found no shim to take it; the next session starts with the recorded setting", dlog.WithCause(fields, err))
			return
		case err != nil:
			log.Error(opAutoCompaction, "the shim could not be asked to switch the session's auto-compaction", dlog.WithCause(fields, err))
			return
		}
		if failure := resp.GetFailure(); failure != nil {
			if failure.GetNoSession() != nil {
				log.Info(opAutoCompaction, "the workspace's shim holds no session; its next session starts with the recorded auto-compaction", fields)
				return
			}
			log.Error(opAutoCompaction, "the shim refused to switch the session's auto-compaction", dlog.WithCause(fields, fmt.Errorf("%s", failure.GetDetail())))
			return
		}
		if resp.GetSuccess() == nil {
			log.Error(opAutoCompaction, "the shim answered the auto-compaction switch with no outcome", fields)
			return
		}
		log.Info(opAutoCompaction, "switched the session's auto-compaction", fields)
	})
}
