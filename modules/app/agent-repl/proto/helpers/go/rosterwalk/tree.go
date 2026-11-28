package rosterwalk

import (
	"fmt"

	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"

	frontendv1 "agentrepl/proto/frontend/v1"
)

// RowID answers the workspace id a row is keyed by on the wire
// (frontend.v1.RosterRow.workspace): the identity alone a tree row carries.
func RowID(row *frontendv1.RosterRow) string {
	return row.GetWorkspace().GetWorkspace().GetId()
}

// RowsByID indexes ROWS by workspace id. A later row of the same id replaces
// an earlier one.
func RowsByID(rows []*frontendv1.RosterRow) map[string]*frontendv1.RosterRow {
	out := make(map[string]*frontendv1.RosterRow, len(rows))
	for _, row := range rows {
		out[RowID(row)] = row
	}
	return out
}

// Rows lists every open and backlogged row of a workspaces tree in the tree's
// order: the Open section's walk, then the backlog, each row before its
// family. The rows are the tree's own, whole or identity-only as it holds them.
func Rows(tree *frontendv1.WorkspaceRoster) []*frontendv1.RosterRow {
	var out []*frontendv1.RosterRow
	mapRows(tree, func(row *frontendv1.RosterRow) *frontendv1.RosterRow {
		out = append(out, row)
		return row
	})
	return out
}

// Split answers TREE as the wire carries it: the tree with every open and
// backlogged row reduced to its identity alone, and the rows' whole content
// in the tree's order. TREE is not changed, and the answer shares with it
// everything it does not reduce.
func Split(tree *frontendv1.WorkspaceRoster) (*frontendv1.WorkspaceRoster, []*frontendv1.RosterRow) {
	var rows []*frontendv1.RosterRow
	stripped := mapRows(tree, func(row *frontendv1.RosterRow) *frontendv1.RosterRow {
		rows = append(rows, row)
		return &frontendv1.RosterRow{Workspace: row.GetWorkspace()}
	})
	return stripped, rows
}

// StripRows answers TREE with every open and backlogged row reduced to its
// identity alone.
func StripRows(tree *frontendv1.WorkspaceRoster) *frontendv1.WorkspaceRoster {
	stripped, _ := Split(tree)
	return stripped
}

// Join answers TREE with every open and backlogged row replaced by ROWS'
// content for its identity. A node whose identity ROWS holds no content for is
// an error: a tree is never joined partway.
func Join(tree *frontendv1.WorkspaceRoster, rows map[string]*frontendv1.RosterRow) (*frontendv1.WorkspaceRoster, error) {
	var missing []string
	joined := mapRows(tree, func(row *frontendv1.RosterRow) *frontendv1.RosterRow {
		content, ok := rows[RowID(row)]
		if !ok {
			missing = append(missing, RowID(row))
			return row
		}
		return content
	})
	if len(missing) > 0 {
		return nil, fmt.Errorf("the tree lists %d workspaces whose row content no push carried: %v", len(missing), missing)
	}
	return joined, nil
}

// mapRows answers TREE with every open and backlogged row replaced by what F
// answers for it, visited in the tree's order. Only the messages on the path
// to a row are copied; everything else is shared with TREE.
func mapRows(tree *frontendv1.WorkspaceRoster, f func(*frontendv1.RosterRow) *frontendv1.RosterRow) *frontendv1.WorkspaceRoster {
	out := shallow(tree)
	if repository := tree.GetRepository(); repository != nil {
		view := shallow(repository)
		view.Sections = nil
		for _, section := range repository.GetSections() {
			next := shallow(section)
			next.Entries = nil
			for _, entry := range section.GetEntries() {
				switch e := entry.GetEntry().(type) {
				case *frontendv1.RosterRepoEntry_Row:
					next.Entries = append(next.Entries, &frontendv1.RosterRepoEntry{
						Entry: &frontendv1.RosterRepoEntry_Row{Row: mapOpenRow(e.Row, f)},
					})
				case *frontendv1.RosterRepoEntry_Subsection:
					sub := shallow(e.Subsection)
					rows := shallow(e.Subsection.GetOpenRows())
					rows.Rows = mapOpenRows(e.Subsection.GetOpenRows().GetRows(), f)
					sub.OpenRows = rows
					next.Entries = append(next.Entries, &frontendv1.RosterRepoEntry{
						Entry: &frontendv1.RosterRepoEntry_Subsection{Subsection: sub},
					})
				default:
					panic(fmt.Sprintf("rosterwalk: a repository section entry has no arm (%T)", e))
				}
			}
			view.Sections = append(view.Sections, next)
		}
		out.Repository = view
	}
	if backlog := tree.GetBacklog(); backlog != nil {
		section := shallow(backlog)
		rows := shallow(backlog.GetBacklogRows())
		rows.Rows = mapBacklogRows(backlog.GetBacklogRows().GetRows(), f)
		section.BacklogRows = rows
		out.Backlog = section
	}
	return out
}

func mapOpenRows(rows []*frontendv1.RosterOpenRow, f func(*frontendv1.RosterRow) *frontendv1.RosterRow) []*frontendv1.RosterOpenRow {
	var out []*frontendv1.RosterOpenRow
	for _, row := range rows {
		out = append(out, mapOpenRow(row, f))
	}
	return out
}

func mapOpenRow(row *frontendv1.RosterOpenRow, f func(*frontendv1.RosterRow) *frontendv1.RosterRow) *frontendv1.RosterOpenRow {
	out := shallow(row)
	out.Row = f(row.GetRow())
	out.Children = mapOpenRows(row.GetChildren(), f)
	out.RepositoryBlocks = nil
	for _, block := range row.GetRepositoryBlocks() {
		next := shallow(block)
		next.Rows = mapOpenRows(block.GetRows(), f)
		out.RepositoryBlocks = append(out.RepositoryBlocks, next)
	}
	return out
}

func mapBacklogRows(rows []*frontendv1.RosterBacklogRow, f func(*frontendv1.RosterRow) *frontendv1.RosterRow) []*frontendv1.RosterBacklogRow {
	var out []*frontendv1.RosterBacklogRow
	for _, row := range rows {
		next := shallow(row)
		next.Row = f(row.GetRow())
		next.Children = mapBacklogRows(row.GetChildren(), f)
		out = append(out, next)
	}
	return out
}

// shallow answers a copy of M whose set fields are M's own values, so a field
// a caller then replaces does not touch M and a field it leaves is shared.
func shallow[T proto.Message](m T) T {
	copied := m.ProtoReflect().New()
	m.ProtoReflect().Range(func(fd protoreflect.FieldDescriptor, v protoreflect.Value) bool {
		copied.Set(fd, v)
		return true
	})
	return copied.Interface().(T)
}
