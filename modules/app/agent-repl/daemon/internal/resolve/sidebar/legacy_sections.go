package sidebar

import (
	"fmt"

	"google.golang.org/protobuf/proto"

	frontendv1 "agentrepl/proto/frontend/v1"
	"agentrepl/protohelpers/rosterwalk"
)

// legacySections projects the Open tree SPACES (repositoryView's, one row per
// repository) onto THE SHAPE THE BUILD BEFORE SPACES READS
// (frontend.v1.RosterRepositoryView.sections), so a page or an Emacs still
// running that build draws the Open section and folds it through a handover
// of any length. It is a pure projection of the one tree the roster already
// drew, so the two shapes cannot disagree about a row, a fold or a selection:
//
//   - a repository's lead is an ordinary row of its section, ahead of its
//     members, keeping its own repository blocks;
//   - a subsection's and the one-shots' leads are their subsection's header,
//     keyed by the lead's id, their children its rows;
//   - the merge queue's lead is an ordinary row holding its children;
//   - every row's tab is renumbered in this shape's own walk (legacyTabs).
//
// SPACES is left untouched: the projection works on clones. Retired with the
// field once no build before spaces can be an incumbent.
func legacySections(spaces []*frontendv1.RosterOpenRow) []*frontendv1.RosterRepoSection {
	numbers := &tabNumberer{}
	out := make([]*frontendv1.RosterRepoSection, 0, len(spaces))
	for _, space := range spaces {
		out = append(out, legacySection(proto.Clone(space).(*frontendv1.RosterOpenRow), numbers))
	}
	return out
}

// legacySection is one repository's section from its header LEAD, a clone
// the projection owns, numbering its rows' tabs on NUMBERS in the section's
// walk. A root that is not a repository's header, or a member drawn as a
// header of a kind no repository holds, is a resolver defect, and panics.
func legacySection(lead *frontendv1.RosterOpenRow, numbers *tabNumberer) *frontendv1.RosterRepoSection {
	repo := lead.GetSpace().GetRepository()
	if repo == nil {
		panic(fmt.Sprintf("sidebar: an Open tree root %s is no repository's header", lead.GetRow().GetWorkspace().GetWorkspace().GetId()))
	}
	name, members, fold, hides := lead.GetSpace().GetName().GetText(), rosterwalk.Members(lead), lead.GetChildrenFold(), lead.GetFoldHides()
	// THE LEAD IS AN ORDINARY ROW: its space's fold is the section's, so its
	// children fold stands only over its own repository blocks.
	lead.Space, lead.Children, lead.FoldHides = nil, nil, nil
	if len(lead.GetRepositoryBlocks()) == 0 {
		lead.ChildrenFold = nil
	}
	section := &frontendv1.RosterRepoSection{Key: repo.GetKey(), Divergence: repo.GetDivergence()}
	section.Entries = append(section.Entries, legacyRowEntry(lead))
	for _, member := range members {
		if member.GetSpace() == nil {
			section.Entries = append(section.Entries, legacyRowEntry(member))
			continue
		}
		switch kind := member.GetSpace().GetKind().(type) {
		case *frontendv1.RosterOpenRowSpace_MergeQueue:
			member.Space = nil
			section.Entries = append(section.Entries, legacyRowEntry(member))
		case *frontendv1.RosterOpenRowSpace_Subsection:
			section.Entries = append(section.Entries, legacySubsection(member, kind.Subsection.GetKey()))
		case *frontendv1.RosterOpenRowSpace_OneShots:
			section.Entries = append(section.Entries, legacySubsection(member, kind.OneShots.GetKey()))
		default:
			panic(fmt.Sprintf("sidebar: a repository's member %s is drawn as a header of kind %T", member.GetRow().GetWorkspace().GetWorkspace().GetId(), kind))
		}
	}
	// THE SECTION'S ROWS ARE NUMBERED IN ITS WALK, entry by entry, a
	// subsection's rows where the subsection stands; the header counts them.
	var rows []*frontendv1.RosterOpenRow
	for _, entry := range section.Entries {
		if row := entry.GetRow(); row != nil {
			legacyTabs([]*frontendv1.RosterOpenRow{row}, numbers)
			rows = append(rows, row)
			continue
		}
		sub := entry.GetSubsection()
		legacyTabs(sub.GetOpenRows().GetRows(), numbers)
		sub.Header.Count = openCount(sub.GetOpenRows().GetRows())
		rows = append(rows, sub.GetOpenRows().GetRows()...)
	}
	section.Header = &frontendv1.RosterOpenHeader{Label: &frontendv1.RosterLabel{Text: name}, Count: openCount(rows), FoldHides: hides}
	if fold.GetCollapsed() != nil {
		section.Fold = &frontendv1.RosterRepoSection_Collapsed{Collapsed: &frontendv1.RosterRepoSectionCollapsed{}}
	} else {
		section.Fold = &frontendv1.RosterRepoSection_Expanded{Expanded: &frontendv1.RosterRepoSectionExpanded{
			Collapse: &frontendv1.RosterRepoSectionExpanded_Collapsible{Collapsible: &frontendv1.RosterRepoSectionCollapsible{}}}}
	}
	return section
}

// legacyRowEntry is ROW as an entry of its section's body.
func legacyRowEntry(row *frontendv1.RosterOpenRow) *frontendv1.RosterRepoEntry {
	return &frontendv1.RosterRepoEntry{Entry: &frontendv1.RosterRepoEntry_Row{Row: row}}
}

// legacySubsection is the subsection keyed KEY whose header LEAD is, its
// rows the lead's children and then its repository blocks' rows, folded as
// the lead's children are. The header's count is set when the section's
// walk numbers the rows (legacySection).
func legacySubsection(lead *frontendv1.RosterOpenRow, key *frontendv1.RosterSubsectionKey) *frontendv1.RosterRepoEntry {
	rows := append([]*frontendv1.RosterOpenRow(nil), rosterwalk.Members(lead)...)
	for _, block := range lead.GetRepositoryBlocks() {
		rows = append(rows, block.GetRows()...)
	}
	sub := &frontendv1.RosterSubsection{
		Kind:     &frontendv1.RosterSubsection_Named{Named: &frontendv1.RosterSubsectionNamed{Key: key}},
		Header:   &frontendv1.RosterOpenHeader{Label: &frontendv1.RosterLabel{Text: lead.GetSpace().GetName().GetText()}, FoldHides: lead.GetFoldHides()},
		OpenRows: &frontendv1.RosterOpenRows{Rows: rows},
	}
	if lead.GetChildrenFold().GetCollapsed() != nil {
		sub.Fold = &frontendv1.RosterSubsection_Collapsed{Collapsed: &frontendv1.RosterSubsectionCollapsed{}}
	} else {
		sub.Fold = &frontendv1.RosterSubsection_Expanded{Expanded: &frontendv1.RosterSubsectionExpanded{
			Collapse: &frontendv1.RosterSubsectionExpanded_Collapsible{Collapsible: &frontendv1.RosterSubsectionCollapsible{}}}}
	}
	return &frontendv1.RosterRepoEntry{Entry: &frontendv1.RosterRepoEntry_Subsection{Subsection: sub}}
}

// legacyTabs renumbers ROWS and their families in walk order on NUMBERS, as
// the build before spaces numbers its tabs: a folded tab stays folded, and
// every other row, a lead drawn as an ordinary row included, takes the next
// number. A row with no tab arm is a resolver that skipped its numbering, and
// panics.
func legacyTabs(rows []*frontendv1.RosterOpenRow, numbers *tabNumberer) {
	for _, row := range rosterwalk.FlattenOpen(rows) {
		switch tab := row.GetTab().GetTab().(type) {
		case *frontendv1.RosterOpenRowTab_Folded:
		case *frontendv1.RosterOpenRowTab_Numbered, *frontendv1.RosterOpenRowTab_Untabbed, *frontendv1.RosterOpenRowTab_Unnumbered:
			row.Tab = numbers.tab(false)
		default:
			panic(fmt.Sprintf("sidebar: open row %s carries no tab arm (%T)", row.GetRow().GetWorkspace().GetWorkspace().GetId(), tab))
		}
	}
}
