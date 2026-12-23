package sidebar

import (
	"slices"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// dropIdleSubsections answers SPACES without the subsection headers a folded
// repository has no reason to draw: a subsection under a folded repository is
// drawn only while something in it is visible, its lead or any workspace of
// its family (VISIBLE, the render's own derivation, resolveVisibility). An
// unfolded repository draws every subsection, empty ones included, so a
// workspace can be dragged into one (repositoryView). The one-shots space and
// the merge queue's have their own rules for standing at all.
func dropIdleSubsections(spaces []openNode, visible map[ids.WorkspaceID]wsm.Visibility) []openNode {
	for i := range spaces {
		if !spaces[i].ws.ChildrenFolded {
			continue
		}
		spaces[i].children = slices.DeleteFunc(slices.Clone(spaces[i].children), func(child openNode) bool {
			return child.space != nil && child.space.kind == wsm.SpaceSubsection && !anyVisible(child, visible)
		})
	}
	return spaces
}

// anyVisible reports whether NODE's workspace or any workspace of its family
// is visible.
func anyVisible(node openNode, visible map[ids.WorkspaceID]wsm.Visibility) bool {
	if visible[node.ws.ID].Visible() {
		return true
	}
	return slices.ContainsFunc(flatten(node.children, node.blocks), func(child openNode) bool { return anyVisible(child, visible) })
}
