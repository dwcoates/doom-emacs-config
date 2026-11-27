package topbar

import (
	"fmt"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// THE TREE-WRAP SELECTOR IS A WORKSPACE FACT, never a session one: the width
// is the daemon's, kept in wsm (wsm.TreeWrapColumns), so every strip draws it.
// It rides the naming (Naming.TreeWrapColumns) for the same reason the
// remote-control chip does: no view is published before the setting was
// stated, which is what makes the element ALWAYS SET (topbar.proto). A change
// is stated alone (SetTreeWrapColumns) and publishes at once.

const (
	treeWrapAutoTooltip    = "Response trees wrap to the width of the bubble · choose a column count to narrow them, such as for a phone"
	treeWrapColumnsTooltip = "Response trees wrap to at most %d columns, and the agent is told so · choose automatic to wrap to the bubble's width"
)

// SetTreeWrapColumns replaces the workspace's tree-wrap width, leaving the
// rest of the naming as it is; nil is no width. Its sole producer is the
// workspace verbs, on every UpdateTreeWrapColumns.
func (r *resolver) SetTreeWrapColumns(ws ids.WorkspaceID, columns *uint32) {
	fields := dlog.Context{"set": columns != nil}
	if columns != nil {
		fields["columns"] = *columns
	}
	r.mutate(ws, "daemon.topbar.set_tree_wrap_columns", "the topbar took the workspace's tree-wrap width", fields,
		func(s *wsState) {
			s.naming.TreeWrapColumns = columns
		})
}

// treeWrapSelector projects the width onto the selector: the arm standing, the
// daemon's presets, and the hover text.
func treeWrapSelector(columns *uint32) *frontendv1.TopbarTreeWrap {
	out := &frontendv1.TopbarTreeWrap{}
	for _, preset := range wsm.TreeWrapPresets {
		out.Options = append(out.Options, &frontendv1.TopbarTreeWrapOption{Columns: preset})
	}
	if columns == nil {
		out.Width = &frontendv1.TopbarTreeWrap_Auto{Auto: &frontendv1.TopbarTreeWrapAuto{}}
		out.Tooltip = &frontendv1.TopbarTreeWrapTooltip{Text: treeWrapAutoTooltip}
		return out
	}
	out.Width = &frontendv1.TopbarTreeWrap_Columns{Columns: &frontendv1.TopbarTreeWrapColumns{Columns: *columns}}
	out.Tooltip = &frontendv1.TopbarTreeWrapTooltip{Text: fmt.Sprintf(treeWrapColumnsTooltip, *columns)}
	return out
}
