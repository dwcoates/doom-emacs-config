package wsm

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"sort"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	testrunv1 "agentrepl/proto/testrun/v1"

	"agent-repld/internal/testcases"
)

// editorAccountsInstant is the instant the area's rows are stamped at: a
// fixed one after the epoch, so every stamp is positive.
var editorAccountsInstant = time.Date(2026, time.December, 5, 12, 0, 0, 0, time.UTC)

// editorAccountsRoot is the account root the seeding's account rows key: a
// path of the seeding's own, so two seedings of one file write two roots.
func editorAccountsRoot(c *corpus) string {
	return filepath.Join(c.root, "account")
}

// corpusEditorAndAccounts writes one row of every shape of the editor's, the
// composer's and the accounts' state: selections, mentions, context usage,
// the book, titles, attention, tasks, summaries, activities, test cases, the
// sidebar's view and speeds, and the accounts' usage and models
// (handoverprobe.go).
var corpusEditorAndAccounts = []corpusStep{
	{"a workspace's selections", func(ctx context.Context, db DB, c *corpus) error {
		if err := db.PutWorkspaceModel(ctx, c.feature.ID, "claude-opus-4"); err != nil {
			return err
		}
		if err := db.PutWorkspacePermissionMode(ctx, c.feature.ID, "default"); err != nil {
			return err
		}
		return db.PutWorkspaceEffort(ctx, c.feature.ID, conversationv1.AgentEffortLevel_AGENT_EFFORT_LEVEL_HIGH)
	}},
	{"an account's model catalog", func(ctx context.Context, db DB, c *corpus) error {
		return db.PutAccountModelCatalog(ctx, editorAccountsRoot(c), &conversationv1.ModelCatalog{
			Options: []*conversationv1.ModelOption{{Model: &conversationv1.AgentModel{Name: "claude-opus-4"}, DisplayName: "Opus"}},
		})
	}},
	{"an account's default model", func(ctx context.Context, db DB, c *corpus) error {
		return db.PutAccountDefaultModel(ctx, editorAccountsRoot(c), "claude-opus-4")
	}},
	// One window with a verdict reset, one without, two never figured, and a
	// capped spend: every way a window's and the spend's columns are stored.
	{"an account's usage", func(ctx context.Context, db DB, c *corpus) error {
		limit := int64(10000)
		resets := editorAccountsInstant.Unix() + 3600
		return db.SetAccountUsage(ctx, AccountUsage{
			ConfigDir:    editorAccountsRoot(c),
			ObservedAt:   editorAccountsInstant,
			Weekly:       &AllowanceFigures{Utilization: 0.4, ResetsAtS: resets, Verdict: VerdictAllowed, VerdictResetsAtS: resets},
			Overage:      &AllowanceFigures{Utilization: 0.1, ResetsAtS: resets, Verdict: VerdictAllowedWarning},
			MonthlySpend: &MonthlySpendFigures{SpentMinor: 1234, LimitMinor: &limit, Currency: "USD"},
		})
	}},
	{"a composer mention", func(ctx context.Context, db DB, c *corpus) error {
		at := editorAccountsInstant.UnixMilli()
		return db.PutComposerMentions(ctx, []ComposerMention{
			{Workspace: c.feature.ID, Kind: ComposerMentionCommand, Name: "compact", MentionedAtMs: at},
			{Workspace: c.feature.ID, Kind: ComposerMentionWorkspace, Name: c.child.Name, MentionedAtMs: at},
		})
	}},
	{"a composer selection", func(ctx context.Context, db DB, c *corpus) error {
		return db.PutComposerSelection(ctx, ComposerSelection{
			Kind: ComposerSelectionChannel, Name: c.key + "-channel", SelectedAtMs: editorAccountsInstant.UnixMilli(),
		})
	}},
	{"a workspace's context reading", func(ctx context.Context, db DB, c *corpus) error {
		return db.PutWorkspaceContextUsage(ctx, c.feature.ID, &conversationv1.SessionContextUsage{TotalTokens: 1200, MaxTokens: 200000})
	}},
	{"a workspace's context cut", func(ctx context.Context, db DB, c *corpus) error {
		return db.PutWorkspaceContextCut(ctx, c.child.ID, 1200)
	}},
	{"a workspace's book", func(ctx context.Context, db DB, c *corpus) error {
		return db.SetWorkspaceBook(ctx, c.feature.ID, c.key+"-book-agent")
	}},
	{"a vendor title", func(ctx context.Context, db DB, c *corpus) error {
		return db.PutVendorTitle(ctx, c.feature.ID, "The vendor's title")
	}},
	{"a user attention stamp", func(ctx context.Context, db DB, c *corpus) error {
		return db.StampUserAttention(ctx, AttentionPrompt, string(c.feature.ID), editorAccountsInstant)
	}},
	{"a done task a workspace is assigned to", func(ctx context.Context, db DB, c *corpus) error {
		task, err := db.CreateTask(ctx, c.key+" task")
		if err != nil {
			return err
		}
		done := true
		if err := db.UpdateTask(ctx, task.ID, TaskChange{Done: &done}); err != nil {
			return err
		}
		return db.AssignWorkspaceTask(ctx, c.feature.ID, &task.ID)
	}},
	{"a workspace summary", func(ctx context.Context, db DB, c *corpus) error {
		return db.PutWorkspaceSummary(ctx, c.feature.ID, WorkspaceSummary{Long: "The feature's long summary.", Short: "The feature"})
	}},
	{"a workspace activity", func(ctx context.Context, db DB, c *corpus) error {
		return db.PutWorkspaceActivity(ctx, c.feature.ID, "Seeded the corpus.")
	}},
	{"a workspace's test case", func(ctx context.Context, db DB, c *corpus) error {
		return db.RecordTestCases(ctx, c.feature.ID, []*testrunv1.TestSelection{
			testcases.GoPackage("daemon/internal/wsm", []string{"TestTheCorpusFillsEveryTable"}),
		}, editorAccountsInstant.UnixNano())
	}},
	// One section sized and one fitted, so a height is stored both ways.
	{"the sidebar's view", func(ctx context.Context, db DB, _ *corpus) error {
		if err := db.SetMergedSectionFolded(ctx, true); err != nil {
			return err
		}
		return db.SetSectionHeights(ctx, []SectionHeightChange{
			{Section: BandMerged, Height: SizedHeight(6)},
			{Section: BandBacklog, Height: FittedHeight()},
		})
	}},
	{"a reveal speed window", func(ctx context.Context, db DB, _ *corpus) error {
		return db.PutRevealSpeedWindow(ctx, RevealSpeedWindow{Model: "claude-opus-4", Kind: RevealKindProse, CharsPerSecond: []float64{180, 240}})
	}},
	{"the feed's text scale", func(ctx context.Context, db DB, _ *corpus) error {
		return db.PutFeedTextScale(ctx, 1.25)
	}},
	{"the sidebar's text scale", func(ctx context.Context, db DB, _ *corpus) error {
		return db.PutSidebarTextScale(ctx, 1.25)
	}},
	{"the editor instance", func(ctx context.Context, db DB, c *corpus) error {
		_, err := db.NoteEditorInstance(ctx, c.key+"-editor", editorAccountsInstant)
		return err
	}},
	{"a configuration notice", func(ctx context.Context, db DB, c *corpus) error {
		_, err := db.ClaimConfigurationNotice(ctx, c.feature.ID, "slack")
		return err
	}},
	{"a workspace's tree wrap", func(ctx context.Context, db DB, c *corpus) error {
		columns := uint32(80)
		return db.SetTreeWrapColumns(ctx, c.feature.ID, &columns)
	}},
	{"a workspace's settings visit", func(ctx context.Context, db DB, c *corpus) error {
		return db.SetSettingsVisit(ctx, c.feature.ID, editorAccountsInstant)
	}},
}

// readEditorAndAccounts is every read of the editor's, the composer's and the
// accounts' state (handoverprobe.go).
var readEditorAndAccounts = []readStep{
	{"WorkspaceSelections", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.WorkspaceSelections(ctx, ws.ID)
		return err
	})},
	{"WorkspaceContextUsage", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.WorkspaceContextUsage(ctx, ws.ID)
		return err
	})},
	{"WorkspaceBook", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.WorkspaceBook(ctx, ws.ID)
		return err
	})},
	{"WorkspaceSummaryOf", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.WorkspaceSummaryOf(ctx, ws.ID)
		return err
	})},
	{"WorkspaceActivityOf", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.WorkspaceActivityOf(ctx, ws.ID)
		return err
	})},
	{"TestCasesOf", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.TestCasesOf(ctx, ws.ID)
		return err
	})},
	{"TreeWrapColumns", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.TreeWrapColumns(ctx, ws.ID)
		return err
	})},
	{"ListWorkspaceSummaries", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ListWorkspaceSummaries(ctx)
		return err
	}},
	{"ListVendorTitles", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ListVendorTitles(ctx)
		return err
	}},
	{"ListUserAttention", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ListUserAttention(ctx)
		return err
	}},
	{"Tasks", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.Tasks(ctx)
		return err
	}},
	{"ComposerMentions", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ComposerMentions(ctx)
		return err
	}},
	{"ComposerSelections", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ComposerSelections(ctx)
		return err
	}},
	{"SidebarView", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.SidebarView(ctx)
		return err
	}},
	{"RevealSpeedWindows", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.RevealSpeedWindows(ctx)
		return err
	}},
	{"FeedTextScale", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.FeedTextScale(ctx)
		return err
	}},
	{"SidebarTextScale", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.SidebarTextScale(ctx)
		return err
	}},
	{"LidDimLevel", func(ctx context.Context, db DB, _ *probeScope) error {
		_, _, err := db.LidDimLevel(ctx)
		return err
	}},
	// No read lists the roots a catalog or a default is stored for, so they
	// are read for every root the file names elsewhere (editorAccountsRoots).
	{"AccountModelCatalog and AccountDefaultModel", func(ctx context.Context, db DB, s *probeScope) error {
		roots, err := editorAccountsRoots(ctx, db, s)
		if err != nil {
			return err
		}
		var errs []error
		for _, root := range roots {
			if _, _, err := db.AccountModelCatalog(ctx, root); err != nil {
				errs = append(errs, fmt.Errorf("the model catalog of %s: %w", root, err))
			}
			if _, _, err := db.AccountDefaultModel(ctx, root); err != nil {
				errs = append(errs, fmt.Errorf("the default model of %s: %w", root, err))
			}
		}
		return errors.Join(errs...)
	}},
}

// editorAccountsRoots answers every account root the file names, sorted:
// each one usage is stored for (AccountUsages), and each a workspace's
// session came up under or was routed to.
func editorAccountsRoots(ctx context.Context, db DB, s *probeScope) ([]string, error) {
	usages, err := db.AccountUsages(ctx)
	if err != nil {
		return nil, fmt.Errorf("AccountUsages: %w", err)
	}
	seen := map[string]bool{}
	for _, usage := range usages {
		seen[usage.ConfigDir] = true
	}
	for _, ws := range s.workspaces {
		session, found, err := db.Session(ctx, ws.ID)
		if err != nil {
			return nil, fmt.Errorf("the session of %s: %w", ws.ID, err)
		}
		if !found {
			continue
		}
		for _, root := range []string{session.ConfigDir, session.SelectedConfigDir} {
			if root != "" {
				seen[root] = true
			}
		}
	}
	roots := make([]string, 0, len(seen))
	for root := range seen {
		roots = append(roots, root)
	}
	sort.Strings(roots)
	return roots, nil
}
