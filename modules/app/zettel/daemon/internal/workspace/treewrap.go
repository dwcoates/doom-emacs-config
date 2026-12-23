package workspace

import (
	"context"
	"errors"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

const opTreeWrap = "daemon.workspace.tree_wrap_columns"

// UpdateTreeWrapColumns records the width workspace WS's response trees wrap
// to (nil clears it); the prompt handler tells the agent the standing width. A
// width outside the accepted range is a *wsm.TreeWrapRangeError, logged by the
// store, and nothing is recorded.
func (v *verbs) UpdateTreeWrapColumns(ctx context.Context, ws ids.WorkspaceID, columns *uint32) error {
	const rpc = "UpdateTreeWrapColumns"
	_, log, err := v.owned(ctx, rpc, ws)
	if err != nil {
		return err
	}
	if err := v.deps.DB.SetTreeWrapColumns(ctx, ws, columns); err != nil {
		if _, refused := asTreeWrapRange(err); refused {
			return err
		}
		log.Error(opTreeWrap, "could not record the workspace's tree-wrap width", dlog.WithCause(treeWrapFields(columns), err))
		return fmt.Errorf("update tree wrap columns on %q: %w", ws, err)
	}
	log.Info(opTreeWrap, "recorded the workspace's tree-wrap width", treeWrapFields(columns))
	return nil
}

func treeWrapFields(columns *uint32) dlog.Context {
	fields := dlog.Context{"set": columns != nil}
	if columns != nil {
		fields["columns"] = *columns
	}
	return fields
}

// asTreeWrapRange reads err as the store's range refusal.
func asTreeWrapRange(err error) (*wsm.TreeWrapRangeError, bool) {
	var out *wsm.TreeWrapRangeError
	if errors.As(err, &out) {
		return out, true
	}
	return nil, false
}
