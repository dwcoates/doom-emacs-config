package workspace

import (
	"context"
	"fmt"

	"agent-repld/internal/dlog"
	"agent-repld/internal/wsm"
)

// The operations UpdateSidebarView's records carry, one per change.
const (
	opFoldMergedSection     = "daemon.workspace.fold_merged_section"
	opFoldMergeQueueSection = "daemon.workspace.fold_merge_queue_section"
	opFoldBacklog           = "daemon.workspace.fold_backlog"
	opFoldOpenSection       = "daemon.workspace.fold_open_section"
	opShowSection           = "daemon.workspace.show_section"
	opSizeSections          = "daemon.workspace.size_sections"
)

// FoldMergedSection records whether the Recently Merged section is
// collapsed, then republishes the roster to every page. There is nothing to
// refuse: the roster carries exactly one.
func (v *verbs) FoldMergedSection(ctx context.Context, folded bool) error {
	return v.foldSingletonSection(ctx, opFoldMergedSection, "recently merged section", v.deps.DB.SetMergedSectionFolded, folded)
}

// FoldMergeQueueSection records whether the Merge Queue section is
// collapsed, then republishes the roster to every page. There is nothing to
// refuse: the roster carries exactly one.
func (v *verbs) FoldMergeQueueSection(ctx context.Context, folded bool) error {
	return v.foldSingletonSection(ctx, opFoldMergeQueueSection, "merge queue section", v.deps.DB.SetMergeQueueSectionFolded, folded)
}

// FoldBacklog records whether the backlog is
// collapsed, then republishes the roster to every page. There is nothing to
// refuse: the roster carries exactly one backlog.
func (v *verbs) FoldBacklog(ctx context.Context, folded bool) error {
	return v.foldSingletonSection(ctx, opFoldBacklog, "backlog", v.deps.DB.SetBacklogFolded, folded)
}

// FoldOpenSection records whether the open-workspaces section is collapsed,
// then republishes the roster to every page. There is nothing to refuse: the
// roster carries exactly one open section.
func (v *verbs) FoldOpenSection(ctx context.Context, folded bool) error {
	return v.foldSingletonSection(ctx, opFoldOpenSection, "open section", v.deps.DB.SetOpenSectionFolded, folded)
}

// ShowSection records SECTION as the one the section heading shows, then
// republishes the roster to every page. There is nothing to refuse: the
// heading shows exactly one of three, and showing the one shown is success.
func (v *verbs) ShowSection(ctx context.Context, section wsm.ShownSection) error {
	return v.recordView(ctx, opShowSection, "the section the heading shows", dlog.Context{"section": section.String()},
		func(ctx context.Context) error { return v.deps.DB.SetShownSection(ctx, section) })
}

// SizeSections records the heights of the band sections CHANGES names, in
// one write, then republishes the roster to every page. There is nothing to
// refuse: the roster carries exactly one of each band section.
func (v *verbs) SizeSections(ctx context.Context, changes []wsm.SectionHeightChange) error {
	return v.recordView(ctx, opSizeSections, "the band sections' heights", wsm.SectionHeightFields(changes),
		func(ctx context.Context) error { return v.deps.DB.SetSectionHeights(ctx, changes) })
}

// foldSingletonSection records the fold of a section the roster carries
// exactly one of (no key, so nothing to refuse), then republishes the roster
// to every page (recordView).
func (v *verbs) foldSingletonSection(ctx context.Context, op, section string, write func(context.Context, bool) error, folded bool) error {
	return v.recordView(ctx, op, "the "+section+"'s fold", dlog.Context{"folded": folded, "section": section},
		func(ctx context.Context) error { return write(ctx, folded) })
}

// recordView records one piece of the sidebar's view state that belongs to
// no keyed section, WHAT naming it, then republishes the roster to every
// page. A failed write is recorded at error under OP with FIELDS, and
// nothing is republished.
func (v *verbs) recordView(ctx context.Context, op, what string, fields dlog.Context, write func(context.Context) error) error {
	log := v.deps.Log.Global().With(fields)
	if err := write(ctx); err != nil {
		log.Error(op, "could not record {what}", dlog.Context{"what": what, "cause": err.Error()})
		return fmt.Errorf("record %s: %w", what, err)
	}
	log.Info(op, "recorded {what}", dlog.Context{"what": what})
	v.republishRegistry(ctx, log, op)
	return nil
}
