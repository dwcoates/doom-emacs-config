package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"math"

	"agent-repld/internal/dlog"
)

// sidebarViewDDL is the layout-23 addition (docs/protobuf-design/
// sidebar-folds-global.md): the sidebar's DURABLE view state, which the owner
// ruled is no workspace's own (2026-10-06) — every workspace's page draws the
// same sidebar. A repository's fold already lives on its row
// (repositoriesFoldedDDL); this adds a task's fold on its row and the two
// view facts that belong to no row: the recently-merged band's fold and which
// grouping is shown.
//
// Every existing task is expanded (0), which is how every task section drew
// by default. sidebar_view is a SINGLETON like feed_text_scale: the CHECK
// (id = 1) makes "one view" structural, and an ABSENT row is the view nobody
// has changed, which is DefaultSidebarView.
//
// Like the other column-add steps it is an ALTER, applied after the tasks
// table on a fresh file and as its own step on a migrated one.
const sidebarViewDDL = `
ALTER TABLE tasks ADD COLUMN folded INTEGER NOT NULL DEFAULT 0;

CREATE TABLE sidebar_view (
  id            INTEGER PRIMARY KEY CHECK (id = 1),
  merged_folded INTEGER NOT NULL,
  grouping      TEXT NOT NULL
);
`

// maturityFoldsDDL is the layout-29 addition: each maturity stage's section
// fold, for the stage grouping retired on 2026-10-15. Layout 140 drops them
// (retiredColumnsDDL).
//
// Like the other column-add steps it is an ALTER, applied after sidebar_view
// on a fresh file and as its own step on a migrated one.
const maturityFoldsDDL = `
ALTER TABLE sidebar_view ADD COLUMN backlog_folded INTEGER NOT NULL DEFAULT 0;
ALTER TABLE sidebar_view ADD COLUMN in_progress_folded INTEGER NOT NULL DEFAULT 0;
ALTER TABLE sidebar_view ADD COLUMN merging_folded INTEGER NOT NULL DEFAULT 0;
`

// hiddenWorkspacesDDL is the layout-32 addition: whether each workspace sits
// in the roster's backlog (frontend.v1.WorkspaceRoster.backlog), and
// that section's fold on the sidebar_view singleton beside the merged band's.
// Every existing workspace is shown (0) and the section is expanded (0) until
// someone changes either.
//
// Like the other column-add steps it is an ALTER, applied after sidebar_view
// on a fresh file and as its own step on a migrated one.
const hiddenWorkspacesDDL = `
ALTER TABLE workspaces ADD COLUMN hidden INTEGER NOT NULL DEFAULT 0;
ALTER TABLE sidebar_view ADD COLUMN hidden_folded INTEGER NOT NULL DEFAULT 0;
`

// openFoldedDDL is the layout-46 addition: the open-workspaces section's fold
// (frontend.v1.WorkspaceRoster.open) on the sidebar_view singleton beside the
// backlog's. The section is expanded (0) until someone folds it.
//
// Like the other column-add steps it is an ALTER, applied after sidebar_view
// on a fresh file and as its own step on a migrated one.
const openFoldedDDL = `
ALTER TABLE sidebar_view ADD COLUMN open_folded INTEGER NOT NULL DEFAULT 0;
`

// mergeQueueFoldedDDL is the layout-97 addition: the Merge Queue section's
// fold (frontend.v1.WorkspaceRoster.merge_queue, owner request 2026-11-01:
// the queues split out of the Deploys section, whose fold merged_folded
// stays the Recently Merged section's) on the sidebar_view singleton. The
// section is expanded (0) until someone folds it.
//
// Like the other column-add steps it is an ALTER, applied after sidebar_view
// on a fresh file and as its own step on a migrated one. IT IS ADDITIVE: the
// previous build names no such column.
const mergeQueueFoldedDDL = `
ALTER TABLE sidebar_view ADD COLUMN merge_queue_folded INTEGER NOT NULL DEFAULT 0;
`

// sectionHeightsDDL is the layout-172 addition: the lines each band section
// below the Open section shows (agentrepl.v1.UpdateSidebarView's
// size_sections, owner request 2026-11-11: the rules between the sections are
// dragged). NULL is FITTED, the height of a section nobody has sized, which
// is how every section drew before.
//
// Like the other column-add steps it is an ALTER, applied after sidebar_view
// on a fresh file and as its own step on a migrated one. IT IS ADDITIVE: the
// previous build names no such column.
const sectionHeightsDDL = `
ALTER TABLE sidebar_view ADD COLUMN merge_queue_lines INTEGER;
ALTER TABLE sidebar_view ADD COLUMN merged_lines INTEGER;
ALTER TABLE sidebar_view ADD COLUMN hidden_lines INTEGER;
`

// openShowsDDL is the layout-76 addition, kept as shipped because deployed
// files carry it: what the open-workspaces section's repository sections
// showed, their open workspaces (0) or their merge queues (1). THE TOGGLE WAS
// RETIRED (owner request, 2026-10-26): the merge queues are drawn in the merge
// queue section. Layout 140 drops the column (retiredColumnsDDL).
//
// Like the other column-add steps it is an ALTER, applied after sidebar_view
// on a fresh file and as its own step on a migrated one. IT IS ADDITIVE: the
// previous build names no such column.
const openShowsDDL = `
ALTER TABLE sidebar_view ADD COLUMN open_shows_merge_queues INTEGER NOT NULL DEFAULT 0;
`

// hiddenAndDweltAtDDL is the layout-43 addition (owner requests, 2026-10-13):
//
//   - workspaces.hidden_at, when the workspace was moved into the backlog,
//     set exactly while `hidden` is: the hidden band orders by it,
//     newest first, and its rows' when-column counts from it. A row already
//     backlogged when the column lands has no recorded instant, so the step
//     stamps it with the migration's own instant, the earliest moment this
//     build can vouch for: from here on `hidden` and `hidden_at` stand and
//     fall together.
//   - workspaces.dwelt_at, the last instant the user LEFT the workspace after
//     looking at it for five seconds, which hiding the workspace the user
//     stood on once landed by. RETIRED 2026-10-14: hiding now lands on the
//     tab bar's neighbour, and no build reads or writes the column; a later
//     breaking step drops it (MigrationKind's two deploys).
//
// IT IS ADDITIVE: the previous build names neither column.
const hiddenAndDweltAtDDL = `
ALTER TABLE workspaces ADD COLUMN hidden_at INTEGER;
ALTER TABLE workspaces ADD COLUMN dwelt_at INTEGER;
UPDATE workspaces SET hidden_at = CAST(strftime('%s', 'now') AS INTEGER) * 1000000000 WHERE hidden = 1;
`

// viewedWorkspacesDDL is the layout-40 addition, kept as shipped because
// deployed files carry it: when each workspace's last turn result was read
// (workspaces.result_read_at) and the fold of the roster's viewed band
// (sidebar_view.viewed_folded). THE BAND WAS RETIRED: viewed workspaces stay
// in their grouping, so this build neither reads nor writes either column.
// Layout 140 drops viewed_folded (retiredColumnsDDL); result_read_at stands.
const viewedWorkspacesDDL = `
ALTER TABLE workspaces ADD COLUMN result_read_at INTEGER;
ALTER TABLE sidebar_view ADD COLUMN viewed_folded INTEGER NOT NULL DEFAULT 0;
`

// keysNarrowedToDDL is the layout-253 addition: the space the number keys
// are narrowed to (docs/protobuf-design/2026-12-05-narrowed-keys.md), named
// by its lead's workspace id, written in each select's own transaction
// (Select). NULL is no narrowing, which is how every build before it numbers
// the keys. It names a workspace without a foreign key: the roster narrows by
// it only while the selection sits in that workspace's space, so a forgotten
// one narrows nothing.
//
// IT IS ADDITIVE: the previous build names no such column.
const keysNarrowedToDDL = `
ALTER TABLE sidebar_view ADD COLUMN keys_narrowed_to TEXT;
`

// shownSectionDDL is the layout-254 addition: which of Open, Recently Merged
// and Backlog the one section heading shows
// (docs/protobuf-design/2026-12-05-section-heading-menu.md). 'open' is how
// every build before it draws the rail.
//
// IT IS ADDITIVE: the previous build names no such column.
const shownSectionDDL = `
ALTER TABLE sidebar_view ADD COLUMN shown_section TEXT NOT NULL DEFAULT 'open' CHECK (shown_section IN ('open', 'recently_merged', 'backlog'));
`

// ShownSection is which of Open, Recently Merged and Backlog the section
// heading shows (frontend.v1.RosterShownSection). The zero value is Open.
type ShownSection int

const (
	// ShowsOpen shows the Open section, the space tree.
	ShowsOpen ShownSection = iota
	// ShowsRecentlyMerged shows the Recently Merged section.
	ShowsRecentlyMerged
	// ShowsBacklog shows the Backlog.
	ShowsBacklog
)

// column is the section as sidebar_view.shown_section stores it.
func (s ShownSection) column() string {
	switch s {
	case ShowsOpen:
		return "open"
	case ShowsRecentlyMerged:
		return "recently_merged"
	case ShowsBacklog:
		return "backlog"
	}
	panic(fmt.Sprintf("wsm: unknown shown section %d", int(s)))
}

// String names the section for a record.
func (s ShownSection) String() string { return s.column() }

// shownSectionOf reads a stored shown_section back. A value no build writes
// is a broken store, answered as an error.
func shownSectionOf(stored string) (ShownSection, error) {
	for _, s := range []ShownSection{ShowsOpen, ShowsRecentlyMerged, ShowsBacklog} {
		if s.column() == stored {
			return s, nil
		}
	}
	return 0, fmt.Errorf("wsm: sidebar_view.shown_section holds %q, which names no section", stored)
}

// SetShownSection records SECTION as the one the section heading shows.
func (s *store) SetShownSection(ctx context.Context, section ShownSection) error {
	return s.updateSidebarView(ctx, "daemon.wsm.set_shown_section", dlog.Context{"section": section.String()},
		`UPDATE sidebar_view SET shown_section = ? WHERE id = 1`, section.column())
}

// SidebarView is the sidebar's durable view state that belongs to no row.
type SidebarView struct {
	// MergedFolded is whether the Recently Merged section is collapsed.
	MergedFolded bool
	// MergeQueueFolded is whether the Merge Queue section is collapsed.
	MergeQueueFolded bool
	// BacklogFolded is whether the backlog is collapsed.
	BacklogFolded bool
	// OpenFolded is whether the open-workspaces section is collapsed.
	OpenFolded bool
	// MergeQueueHeight is the Merge Queue section's height.
	MergeQueueHeight SectionHeight
	// MergedHeight is the Recently Merged section's height.
	MergedHeight SectionHeight
	// BacklogHeight is the backlog's height.
	BacklogHeight SectionHeight
	// Shown is which of Open, Recently Merged and Backlog the section heading
	// shows.
	Shown ShownSection
	// KeysNarrowedTo is the lead of the space the number keys were last
	// narrowed to by a select, nil for none. The roster narrows by it only
	// while the selection sits in that space and the space is unfolded with
	// members.
	KeysNarrowedTo *WorkspaceID
}

// SectionHeight is a band section's height: FITTED by the page (the zero
// value), or SIZED to a number of lines by a drag of the rules beside it. The
// fields are unexported so a line count without the sized mark, or the mark
// without its count, cannot be built.
type SectionHeight struct {
	sized bool
	lines uint32
}

// FittedHeight is the height of a section the page fits by its share of the
// rail.
func FittedHeight() SectionHeight { return SectionHeight{} }

// SizedHeight is the height of a section sized to show LINES lines.
func SizedHeight(lines uint32) SectionHeight { return SectionHeight{sized: true, lines: lines} }

// Lines is the sized height's line count, and false for a fitted height.
func (h SectionHeight) Lines() (uint32, bool) { return h.lines, h.sized }

// BandSection names a band section a height is recorded for.
type BandSection string

// The band sections, each named by its sidebar_view column.
const (
	BandMergeQueue BandSection = "merge_queue_lines"
	BandMerged     BandSection = "merged_lines"
	BandBacklog    BandSection = "backlog_section_lines"
)

// SectionHeightChange is one band section's new height.
type SectionHeightChange struct {
	Section BandSection
	Height  SectionHeight
}

// column is the sidebar_view column SECTION's height lives in. A section no
// constant names is a caller's bug.
func (b BandSection) column() string {
	switch b {
	case BandMergeQueue, BandMerged, BandBacklog:
		return string(b)
	}
	panic(fmt.Sprintf("wsm: %q names no band section", string(b)))
}

// heightValue is HEIGHT as its column stores it: NULL for fitted.
func heightValue(h SectionHeight) any {
	if lines, sized := h.Lines(); sized {
		return int64(lines)
	}
	return nil
}

// heightOf reads a height column back: NULL is fitted.
func heightOf(lines sql.NullInt64) (SectionHeight, error) {
	if !lines.Valid {
		return FittedHeight(), nil
	}
	if lines.Int64 < 0 || lines.Int64 > math.MaxUint32 {
		return SectionHeight{}, fmt.Errorf("sidebar_view: a section height of %d lines is out of range", lines.Int64)
	}
	return SizedHeight(uint32(lines.Int64)), nil
}

// DefaultSidebarView is the view nobody has changed: the recently-merged band
// EXPANDED, so a just-merged workspace is in sight until the user folds the
// band away (owner ruling 2026-10-08).
var DefaultSidebarView = SidebarView{MergedFolded: false}

// SetMergedSectionFolded records whether the Recently Merged section is
// collapsed, leaving the rest of the view as it stands.
func (s *store) SetMergedSectionFolded(ctx context.Context, folded bool) error {
	return s.updateSidebarView(ctx, "daemon.wsm.set_merged_section_folded", dlog.Context{"folded": folded},
		`UPDATE sidebar_view SET merged_folded = ? WHERE id = 1`, folded)
}

// SetMergeQueueSectionFolded records whether the Merge Queue section is
// collapsed, leaving the rest of the view as it stands.
func (s *store) SetMergeQueueSectionFolded(ctx context.Context, folded bool) error {
	return s.updateSidebarView(ctx, "daemon.wsm.set_merge_queue_section_folded", dlog.Context{"folded": folded},
		`UPDATE sidebar_view SET merge_queue_folded = ? WHERE id = 1`, folded)
}

// SetBacklogFolded records whether the backlog is
// collapsed, leaving the rest of the view as it stands.
func (s *store) SetBacklogFolded(ctx context.Context, folded bool) error {
	return s.updateSidebarView(ctx, "daemon.wsm.set_backlog_folded", dlog.Context{"folded": folded},
		`UPDATE sidebar_view SET backlog_section_folded = ? WHERE id = 1`, folded)
}

// SetOpenSectionFolded records whether the open-workspaces section is
// collapsed, leaving the rest of the view as it stands.
func (s *store) SetOpenSectionFolded(ctx context.Context, folded bool) error {
	return s.updateSidebarView(ctx, "daemon.wsm.set_open_section_folded", dlog.Context{"folded": folded},
		`UPDATE sidebar_view SET open_folded = ? WHERE id = 1`, folded)
}

// SetSectionHeights records every band section height in CHANGES in ONE
// write, leaving the rest of the view as it stands, so a drag that sizes the
// sections on both sides of a rule is never read half done.
func (s *store) SetSectionHeights(ctx context.Context, changes []SectionHeightChange) error {
	if len(changes) == 0 {
		panic("wsm: SetSectionHeights handed no change")
	}
	return s.write(ctx, "daemon.wsm.set_section_heights", SectionHeightFields(changes), func(ctx context.Context, tx *sql.Tx) error {
		if err := mintSidebarView(ctx, tx); err != nil {
			return err
		}
		for _, c := range changes {
			if _, err := tx.ExecContext(ctx, `UPDATE sidebar_view SET `+c.Section.column()+` = ? WHERE id = 1`, heightValue(c.Height)); err != nil {
				return err
			}
		}
		return nil
	})
}

// SectionHeightFields is the record context every height write carries: each
// section's column naming its lines, or "fitted".
func SectionHeightFields(changes []SectionHeightChange) dlog.Context {
	fields := dlog.Context{}
	for _, c := range changes {
		if lines, sized := c.Height.Lines(); sized {
			fields[c.Section.column()] = lines
		} else {
			fields[c.Section.column()] = "fitted"
		}
	}
	return fields
}

// mintSidebarView inserts the singleton at DefaultSidebarView when nobody has
// changed the view yet, so the columns a write leaves alone keep their
// defaults.
func mintSidebarView(ctx context.Context, tx *sql.Tx) error {
	_, err := tx.ExecContext(ctx,
		`INSERT INTO sidebar_view (id, merged_folded) VALUES (1, ?) ON CONFLICT(id) DO NOTHING`,
		DefaultSidebarView.MergedFolded)
	return err
}

// updateSidebarView writes one column of the singleton, first minting the row
// at DefaultSidebarView when nobody has changed the view yet, in the same
// transaction, so the columns this write leaves alone keep their defaults.
func (s *store) updateSidebarView(ctx context.Context, op string, fields dlog.Context, update string, value any) error {
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := mintSidebarView(ctx, tx); err != nil {
			return err
		}
		_, err := tx.ExecContext(ctx, update, value)
		return err
	})
}

// SidebarView loads the sidebar's view state, or DefaultSidebarView when
// nobody has changed it. An absent row is that legitimate "never changed"
// case and is NOT an error.
func (s *store) SidebarView(ctx context.Context) (SidebarView, error) {
	view := DefaultSidebarView
	err := s.read(ctx, "daemon.wsm.sidebar_view", dlog.Context{}, func(ctx context.Context) error {
		var read SidebarView
		var queueLines, mergedLines, backlogLines sql.NullInt64
		var narrowed sql.NullString
		var shown string
		err := s.q(ctx).QueryRowContext(ctx, `SELECT merged_folded, merge_queue_folded, backlog_section_folded, open_folded, merge_queue_lines, merged_lines, backlog_section_lines, keys_narrowed_to, shown_section FROM sidebar_view WHERE id = 1`).
			Scan(&read.MergedFolded, &read.MergeQueueFolded, &read.BacklogFolded, &read.OpenFolded, &queueLines, &mergedLines, &backlogLines, &narrowed, &shown)
		if errors.Is(err, sql.ErrNoRows) {
			return nil
		}
		if err != nil {
			return err
		}
		for _, h := range []struct {
			into *SectionHeight
			from sql.NullInt64
		}{{&read.MergeQueueHeight, queueLines}, {&read.MergedHeight, mergedLines}, {&read.BacklogHeight, backlogLines}} {
			if *h.into, err = heightOf(h.from); err != nil {
				return err
			}
		}
		read.KeysNarrowedTo = optWorkspace(narrowed)
		if read.Shown, err = shownSectionOf(shown); err != nil {
			return err
		}
		view = read
		return nil
	})
	return view, err
}
