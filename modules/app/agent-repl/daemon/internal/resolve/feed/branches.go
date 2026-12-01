package feed

import (
	"strings"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/ids"
)

// RESPONSE BRANCHES AS WORDS. A prompt that updates a response from its
// entries (agentrepl.v1.SUBMIT_PROMPT_DELIVERY_UPDATE_RESPONSE) names the
// branches it answers by label; the revision wants them as the words a reader
// would have highlighted. They are drawn as the tree the response draws them
// in: each named branch under the branches it hangs from, in the response's
// own order, with the unicode connectors the response is written with.

// ResponseBranches answers the words of the branches LABELS name in the
// root-feed response row ID, as the tree they make with their ancestors. ok is
// false when the row is no settled response of the workspace, LABELS is empty,
// or one of LABELS names no node of the response's trees.
func (r *resolver) ResponseBranches(ws ids.WorkspaceID, id *frontendv1.FeedId, labels []string) (string, bool) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	f := r.rootFeedState(ws)
	if f == nil || len(labels) == 0 {
		return "", false
	}
	row, ok := f.rows[id.GetValue()]
	if !ok {
		return "", false
	}
	blocks := row.GetActivity().GetResponse().GetSuccess().GetProse().GetProse().GetBlocks()
	var drawn []string
	found := map[string]bool{}
	for _, block := range blocks {
		if tree := block.GetTree(); tree != nil {
			if text, named := branchesTree(tree, labels); len(named) > 0 {
				drawn = append(drawn, text)
				for _, label := range named {
					found[label] = true
				}
			}
		}
	}
	for _, label := range labels {
		if !found[label] {
			return "", false
		}
	}
	return strings.Join(drawn, "\n"), true
}

// branchesTree draws the nodes of TREE named by LABELS, with their ancestors,
// as a unicode tree, and answers the labels it found. It answers no text when
// TREE holds none of them.
func branchesTree(tree *frontendv1.ProseTree, labels []string) (string, []string) {
	nodes := tree.GetNodes()
	parent := make([]int, len(nodes))
	children := map[int][]int{}
	keep := make([]bool, len(nodes))
	var found []string
	for i, n := range nodes {
		parent[i] = -1
		if b := n.GetBranch(); b != nil {
			parent[i] = int(b.GetParent().GetIndex())
		}
		for _, label := range labels {
			if n.GetLabel().GetText() == label {
				found = append(found, label)
				for k := i; k >= 0 && !keep[k]; k = parent[k] {
					keep[k] = true
				}
			}
		}
	}
	for i := range nodes {
		if keep[i] {
			children[parent[i]] = append(children[parent[i]], i)
		}
	}
	if len(found) == 0 {
		return "", nil
	}
	var lines []string
	var draw func(i int, prefix, connector, childPrefix string)
	draw = func(i int, prefix, connector, childPrefix string) {
		lines = append(lines, prefix+connector+nodeLine(nodes[i]))
		kids := children[i]
		for k, c := range kids {
			if k == len(kids)-1 {
				draw(c, childPrefix, "└── ", childPrefix+"    ")
			} else {
				draw(c, childPrefix, "├── ", childPrefix+"│   ")
			}
		}
	}
	for _, root := range children[-1] {
		draw(root, "", "", "")
	}
	return strings.Join(lines, "\n"), found
}

// nodeLine is NODE as its line reads: label, a root's marker, and text.
func nodeLine(n *frontendv1.ProseTreeNode) string {
	parts := []string{n.GetLabel().GetText()}
	if marker := n.GetRoot().GetMarker().GetText(); marker != "" {
		parts = append(parts, marker)
	}
	parts = append(parts, n.GetText().GetMarkdown())
	return strings.Join(parts, " ")
}
