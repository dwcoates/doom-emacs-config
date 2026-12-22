package wsm

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"time"

	"agent-repld/internal/pullrefs"
)

// corpusWorkspaceRows writes one row of every shape of the registry's rows:
// the workspaces and repositories, their families, forks, threads and spaces,
// the creation and placement records, the links, subscriptions and the
// followed pull requests (handoverprobe.go). Every write that closes, hides,
// moves, renames or forgets a workspace does it to one registered for it, so
// the base workspaces stay as every other area expects them.
var corpusWorkspaceRows = []corpusStep{
	{"a workspace born of its creation job", func(ctx context.Context, db DB, c *corpus) error {
		dir, err := c.worktree("rows-created")
		if err != nil {
			return err
		}
		id := NewWorkspaceID()
		if err := db.PutCreationJob(ctx, CreationJob{
			Workspace:       id,
			Layout:          MergeLayout{SourceBranch: c.key + "-rows-created", SourceDir: dir, TargetDir: c.repo.Dir, Origin: "create"},
			BaseRef:         "master",
			OneShot:         true,
			FinishPlacement: FinishPlacementBack,
			InitialPrompt:   "Land the corpus.",
			CreatedAt:       time.Now(),
		}); err != nil {
			return err
		}
		_, err = c.register(ctx, db, "rows-created", RegisterFacts{CreationJob: id, OneShot: true, Originator: OriginatorEmojiAck})
		return err
	}},
	// A create that failed before it registered its workspace deletes its job.
	{"a creation job deleted before its workspace registered", func(ctx context.Context, db DB, c *corpus) error {
		id := NewWorkspaceID()
		if err := db.PutCreationJob(ctx, CreationJob{
			Workspace: id,
			Layout:    MergeLayout{SourceBranch: c.key + "-rows-failed", SourceDir: filepath.Join(c.root, "rows-failed"), TargetDir: c.repo.Dir, Origin: "create"},
			BaseRef:   "master",
			CreatedAt: time.Now(),
		}); err != nil {
			return err
		}
		return db.DeleteCreationJob(ctx, id)
	}},
	{"a retargeted parent", func(ctx context.Context, db DB, c *corpus) error {
		created, err := c.named(ctx, db, "rows-created")
		if err != nil {
			return err
		}
		parent, err := c.register(ctx, db, "rows-parent", RegisterFacts{})
		if err != nil {
			return err
		}
		_, err = db.SetParent(ctx, created.ID, ToParent(&parent.ID))
		return err
	}},
	{"an intake workspace with its card, service request and originator", func(ctx context.Context, db DB, c *corpus) error {
		_, err := c.register(ctx, db, "rows-intake", RegisterFacts{
			Intake:     true,
			IntakeCard: &IntakeCard{Asker: c.feature.ID, Row: c.key + "-row"},
			Request:    &ServiceRequest{Service: ServiceWatcher, ID: c.key + "-reaction"},
			Originator: OriginatorEmojiAck,
		})
		return err
	}},
	{"a claimed service request", func(ctx context.Context, db DB, c *corpus) error {
		_, err := db.ClaimServiceRequest(ctx, ServiceWatcher, c.key+"-claimed", c.feature.ID)
		return err
	}},
	{"a workspace filed into the one-shots space", func(ctx context.Context, db DB, c *corpus) error {
		_, err := c.register(ctx, db, "rows-one-shot", RegisterFacts{Placement: &RegisterPlacement{OneShots: true}})
		return err
	}},
	{"a subsection with a member", func(ctx context.Context, db DB, c *corpus) error {
		member, err := c.register(ctx, db, "rows-member", RegisterFacts{})
		if err != nil {
			return err
		}
		_, err = db.CreateAgentSubsection(ctx, c.feature.ID, c.key+" rows", []WorkspaceID{member.ID})
		return err
	}},
	{"a subsection the user made", func(ctx context.Context, db DB, c *corpus) error {
		_, err := db.CreateSubsection(ctx, c.repo.ID, c.key+" user rows")
		return err
	}},
	{"a chat thread in the zettel home", func(ctx context.Context, db DB, c *corpus) error {
		dir, err := c.worktree(filepath.Join("rows-zettel", "thread"))
		if err != nil {
			return err
		}
		_, err = db.RegisterThread(ctx, dir, c.key+"-thread")
		return err
	}},
	{"a closed workspace with its cache lapse", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "rows-closed", RegisterFacts{})
		if err != nil {
			return err
		}
		if err := db.MarkFinished(ctx, ws.ID, Finish{At: time.Now(), By: FinishByUser, Outcome: OutcomeAbandoned}); err != nil {
			return err
		}
		gated := uint64(1000)
		recorded, err := db.SetCacheLapse(ctx, ws.ID, CacheLapse{LapsesAt: time.Now().Add(time.Hour), GatedTokens: &gated})
		if err == nil && !recorded {
			err = fmt.Errorf("the closed workspace %s recorded no cache lapse", ws.ID)
		}
		return err
	}},
	// A BACKLOGGED WORKSPACE CARRIES ITS PROJECTED CACHE LAPSE, the shape a
	// reader refuses on any row that is neither backlogged nor closed. A
	// repository's lead stored this way is what layout 250 restored in a
	// way the reader refused (2026-12-05); no build from layout 251 on can
	// write a backlogged lead, so the corpus holds the shape on an ordinary
	// workspace.
	{"a backlogged workspace with its cache lapse", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "rows-backlogged", RegisterFacts{})
		if err != nil {
			return err
		}
		if err := db.SetBacklogged(ctx, ws.ID, true, time.Now()); err != nil {
			return err
		}
		gated := uint64(1000)
		recorded, err := db.SetCacheLapse(ctx, ws.ID, CacheLapse{LapsesAt: time.Now().Add(time.Hour), GatedTokens: &gated})
		if err == nil && !recorded {
			err = fmt.Errorf("the backlogged workspace %s recorded no cache lapse", ws.ID)
		}
		return err
	}},
	// A BACKLOGGED WORKSPACE STAYS IN ITS SUBSECTION: the Backlog draws it
	// under that subsection's header (frontend.v1.RosterBacklogSpaces), so
	// both builds read the shape.
	{"a backlogged workspace in a subsection", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "rows-backlogged-filed", RegisterFacts{})
		if err != nil {
			return err
		}
		sub, err := db.CreateSubsection(ctx, c.repo.ID, c.key+" backlogged rows")
		if err != nil {
			return err
		}
		if err := db.PlaceWorkspaces(ctx, []WorkspaceID{ws.ID}, &sub.ID, AtEnd{}); err != nil {
			return err
		}
		return db.SetBacklogged(ctx, ws.ID, true, time.Now())
	}},
	{"a hidden family", func(ctx context.Context, db DB, c *corpus) error {
		root, err := c.register(ctx, db, "rows-hidden", RegisterFacts{})
		if err != nil {
			return err
		}
		if _, err := c.register(ctx, db, "rows-hidden-child", RegisterFacts{Parent: &root.ID}); err != nil {
			return err
		}
		_, err = db.HideFamily(ctx, root.ID, time.Now())
		return err
	}},
	{"a family hidden and shown again", func(ctx context.Context, db DB, c *corpus) error {
		root, err := c.register(ctx, db, "rows-shown", RegisterFacts{})
		if err != nil {
			return err
		}
		if _, err := db.HideFamily(ctx, root.ID, time.Now()); err != nil {
			return err
		}
		_, err = db.ShowFamily(ctx, root.ID)
		return err
	}},
	{"a close request", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "rows-closing", RegisterFacts{})
		if err != nil {
			return err
		}
		return db.RequestFinish(ctx, ws.ID, FinishRequest{At: time.Now(), By: FinishByAgent, Outcome: OutcomeDelivered})
	}},
	{"the current workspace", func(ctx context.Context, db DB, c *corpus) error {
		return db.SetCurrent(ctx, c.feature.ID, time.Now())
	}},
	// A made fork is recorded on the session it was started in.
	{"a made fork's lineage", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "rows-fork", RegisterFacts{})
		if err != nil {
			return err
		}
		if err := db.PutSession(ctx, Session{Workspace: ws.ID, HostSessionID: c.key + "-rows-fork-host", StartedAt: time.Now()}); err != nil {
			return err
		}
		if err := db.PutPendingFork(ctx, PendingFork{Workspace: ws.ID, Parent: c.feature.ID}); err != nil {
			return err
		}
		return db.ResolveFork(ctx, c.key+"-rows-fork-conversation", ForkLineage{
			Workspace: ws.ID, Parent: c.feature.ID, ParentBook: "book", ThroughMs: 1,
			Uninherited: []TurnID{TurnID(c.key + "-rows-uninherited")},
		})
	}},
	{"a pending fork", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "rows-pending-fork", RegisterFacts{})
		if err != nil {
			return err
		}
		return db.PutPendingFork(ctx, PendingFork{Workspace: ws.ID, Parent: c.feature.ID})
	}},
	{"an owed move and rename", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "rows-moved", RegisterFacts{})
		if err != nil {
			return err
		}
		to, err := c.worktree("rows-moved-to")
		if err != nil {
			return err
		}
		return db.Rename(ctx, ws.ID, c.key+"-rows-moved-to", &MoveTarget{Branch: c.key + "-rows-moved-to", Dir: to})
	}},
	// The name a prompt took, put back when the queue refused the prompt.
	{"a restored owed rename", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "rows-renamed", RegisterFacts{})
		if err != nil {
			return err
		}
		if err := db.SetName(ctx, ws.ID, c.key+"-rows-renamed-again"); err != nil {
			return err
		}
		name, owed, err := db.TakeOwedRename(ctx, ws.ID)
		if err != nil {
			return err
		}
		if !owed {
			return fmt.Errorf("the rename of %s owed no name", ws.ID)
		}
		return db.RestoreOwedRename(ctx, ws.ID, name)
	}},
	// One note owed and told, and one still owed.
	{"an owed placement note", func(ctx context.Context, db DB, c *corpus) error {
		told, err := c.register(ctx, db, "rows-placement-told", RegisterFacts{})
		if err != nil {
			return err
		}
		if err := db.OwePlacementNote(ctx, told.ID, time.Now()); err != nil {
			return err
		}
		taken, err := db.TakeOwedPlacementNote(ctx, told.ID)
		if err != nil {
			return err
		}
		if !taken {
			return fmt.Errorf("the placement note owed %s was not taken", told.ID)
		}
		return db.OwePlacementNote(ctx, c.child.ID, time.Now())
	}},
	{"a gather with an answered and an outstanding target", func(ctx context.Context, db DB, c *corpus) error {
		now := time.Now()
		g := Gather{
			ID: NewGatherID(), Caller: c.feature.ID, CallerName: c.feature.Name, CallerDir: c.feature.Dir,
			Key: c.key + "-rows-gather", PromptText: "Where do you stand?", CreatedAt: now, DeadlineAt: now.Add(time.Hour),
			Targets: []GatherTarget{
				{Workspace: c.child.ID, Name: c.child.Name, Dir: c.child.Dir, Turn: TurnID(c.key + "-rows-gather-child")},
				{Workspace: c.main.ID, Name: c.main.Name, Dir: c.main.Dir, Turn: TurnID(c.key + "-rows-gather-main")},
			},
		}
		if err := db.PutGather(ctx, g); err != nil {
			return err
		}
		_, err := db.ResolveGatherTarget(ctx, g.ID, c.main.ID, GatherResolution{Kind: GatherAnswered, At: now, Text: "Standing."})
		return err
	}},
	{"a queued create", func(ctx context.Context, db DB, c *corpus) error {
		return db.PutQueuedCreate(ctx, QueuedCreate{
			Key: c.key + "-rows-queued", ID: c.key + "-rows-queued-create", Spec: "{}", OpIDs: []string{c.key + "-rows-op"}, QueuedAt: time.Now(),
		})
	}},
	// The follower subscribes before the pull request is owned, so the owned
	// link's write gives it its reference link.
	{"a workspace subscription and its untold notice", func(ctx context.Context, db DB, c *corpus) error {
		linker, err := c.register(ctx, db, "rows-linker", RegisterFacts{})
		if err != nil {
			return err
		}
		follower, err := c.register(ctx, db, "rows-follower", RegisterFacts{})
		if err != nil {
			return err
		}
		if _, err := db.SubscribeWorkspace(ctx, WorkspaceSubscription{
			Subscriber: follower.ID, Followed: linker.ID, Events: AllWorkspaceEvents(), SubscribedAt: time.Now(),
		}); err != nil {
			return err
		}
		return db.RecordUntoldWorkspaceNotice(ctx, UntoldWorkspaceNotice{
			Subscriber: follower.ID, Followed: linker.ID, Turn: TurnID(c.key + "-rows-notice"), Sentences: []string{"It finished."},
		})
	}},
	// The pull request's repository carries the key: one open workspace owns
	// a pull request, and the other seeding's owner stays open.
	{"an owned pull request link and a reference link", func(ctx context.Context, db DB, c *corpus) error {
		linker, err := c.named(ctx, db, "rows-linker")
		if err != nil {
			return err
		}
		pr := PullRequestKey{Owner: "agent-repl", Repo: "corpus-" + c.key, Number: 1}
		if _, err := db.SetWorkspaceLink(ctx, linker.ID, LinkSet{
			URL: "https://github.com/" + pr.Owner + "/" + pr.Repo + "/pull/1", Label: "Pull request", Owned: true, PullRequest: &pr,
		}); err != nil {
			return err
		}
		_, err = db.SetWorkspaceLink(ctx, linker.ID, LinkSet{URL: "https://example.com/" + c.key, Label: "Reference"})
		return err
	}},
	{"a pull request reference", func(ctx context.Context, db DB, c *corpus) error {
		ref := pullrefs.Ref{Target: pullrefs.Target{Owner: "agent-repl", Repo: "corpus-" + c.key}, Number: "2"}
		return db.RecordPullReference(ctx, c.feature.ID, ref, time.Now())
	}},
	{"a slack origin", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := c.register(ctx, db, "rows-from-slack", RegisterFacts{})
		if err != nil {
			return err
		}
		return db.SetWorkspaceSlackOrigin(ctx, ws.ID, "https://example.slack.com/archives/C0/p1")
	}},
	// A repository registered by its main checkout, then forgotten with its
	// workspaces.
	{"a forgotten repository", func(ctx context.Context, db DB, c *corpus) error {
		ws, _, err := c.registerMain(ctx, db, "rows-forgotten")
		if err != nil {
			return err
		}
		_, err = db.ForgetRepository(ctx, ws.Repo)
		return err
	}},
}

// readWorkspaceRows is every read of the registry's rows: the workspaces and
// repositories, their families, forks, threads and spaces, the creation and
// placement records, the links, subscriptions and the followed pull requests
// (handoverprobe.go).
var readWorkspaceRows = []readStep{
	{"Current", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.Current(ctx)
		return err
	}},
	{"DataVersion", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.DataVersion(ctx)
		return err
	}},
	{"OpenChildren", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.OpenChildren(ctx, ws.ID)
		return err
	})},
	{"DescendsFrom", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		if ws.Parent == nil {
			return nil
		}
		_, err := db.DescendsFrom(ctx, ws.ID, *ws.Parent)
		return err
	})},
	// A family rule refusing is the read's answer, not its failure.
	{"RequireOpenParent", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		if err := db.RequireOpenParent(ctx, ws.ID); err != nil && !IsFamilyRefusal(err) {
			return err
		}
		return nil
	})},
	{"RequireNoOpenChildren", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		if err := db.RequireNoOpenChildren(ctx, ws.ID); err != nil && !IsFamilyRefusal(err) {
			return err
		}
		return nil
	})},
	{"Standing", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.Standing(ctx, ws.ID)
		return err
	})},
	{"Serving", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.Serving(ctx, ws.ID)
		return err
	})},
	{"ServingOf", func(ctx context.Context, db DB, s *probeScope) error {
		ids := make([]WorkspaceID, 0, len(s.workspaces))
		for _, ws := range s.workspaces {
			ids = append(ids, ws.ID)
		}
		_, err := db.ServingOf(ctx, ids)
		return err
	}},
	{"ServedByOthers", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ServedByOthers(ctx, "the-handover-probe")
		return err
	}},
	{"FinishRequests", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.FinishRequests(ctx)
		return err
	}},
	{"CreationJob", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.CreationJob(ctx, ws.ID)
		return err
	})},
	{"QueuedCreates", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.QueuedCreates(ctx)
		return err
	}},
	{"IsIntake", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.IsIntake(ctx, ws.ID)
		return err
	})},
	// No read answers a card's row, so each workspace is asked about its
	// cards of the empty row: the read's statements run over the file's
	// cards and workspaces all the same.
	{"CardAddressees", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.CardAddressees(ctx, IntakeCard{Asker: ws.ID})
		return err
	})},
	// No read answers the requests a service made, so the probe asks for one
	// no service makes: the read's statement runs over the file's table.
	{"ServiceRequestWorkspace", func(ctx context.Context, db DB, _ *probeScope) error {
		_, _, err := db.ServiceRequestWorkspace(ctx, ServiceWatcher, "")
		return err
	}},
	{"PendingFork", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.PendingFork(ctx, ws.ID)
		return err
	})},
	{"Lineage", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.Lineage(ctx, ws.ID)
		return err
	})},
	{"OwedMoves", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.OwedMoves(ctx)
		return err
	}},
	{"OwedMoveOf", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.OwedMoveOf(ctx, ws.ID)
		return err
	})},
	{"UnsettledGathers, Gather and GatherByKey", func(ctx context.Context, db DB, _ *probeScope) error {
		gathers, err := db.UnsettledGathers(ctx)
		if err != nil {
			return err
		}
		var errs []error
		for _, g := range gathers {
			if _, err := db.Gather(ctx, g.ID); err != nil {
				errs = append(errs, fmt.Errorf("gather %s: %w", g.ID, err))
			}
			if _, _, err := db.GatherByKey(ctx, g.Key); err != nil {
				errs = append(errs, fmt.Errorf("gather by key %s: %w", g.Key, err))
			}
		}
		return errors.Join(errs...)
	}},
	{"GathersOutstandingOn", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.GathersOutstandingOn(ctx, ws.ID)
		return err
	})},
	{"WorkspaceLinks and PullRequestOwnerOf", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		links, err := db.WorkspaceLinks(ctx, ws.ID)
		if err != nil {
			return err
		}
		for _, link := range links {
			if link.PullRequest == nil {
				continue
			}
			if _, _, err := db.PullRequestOwnerOf(ctx, *link.PullRequest); err != nil {
				return fmt.Errorf("the owner of %s: %w", link.PullRequest, err)
			}
		}
		return nil
	})},
	{"PullReferences", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.PullReferences(ctx, ws.ID)
		return err
	})},
	{"WorkspaceSlackOrigin", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.WorkspaceSlackOrigin(ctx, ws.ID)
		return err
	})},
	{"WorkspaceSubscriptions and UntoldWorkspaceNotice", func(ctx context.Context, db DB, _ *probeScope) error {
		subs, err := db.WorkspaceSubscriptions(ctx)
		if err != nil {
			return err
		}
		var errs []error
		for _, sub := range subs {
			if _, _, err := db.UntoldWorkspaceNotice(ctx, sub.Subscriber, sub.Followed); err != nil {
				errs = append(errs, fmt.Errorf("the notice of %s about %s: %w", sub.Subscriber, sub.Followed, err))
			}
		}
		return errors.Join(errs...)
	}},
	{"WorkspaceSubscribers", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.WorkspaceSubscribers(ctx, ws.ID)
		return err
	})},
	{"OpenTurns and TurnSenders", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		open, err := db.OpenTurns(ctx, ws.ID)
		if err != nil {
			return err
		}
		turns := make([]TurnID, 0, len(open))
		for _, t := range open {
			turns = append(turns, t.ID)
		}
		_, err = db.TurnSenders(ctx, ws.ID, turns)
		return err
	})},
	{"WorkspaceHeadsAt", func(ctx context.Context, db DB, s *probeScope) error {
		dirs := make([]string, 0, len(s.workspaces))
		for _, ws := range s.workspaces {
			dirs = append(dirs, ws.Dir)
		}
		_, err := db.WorkspaceHeadsAt(ctx, dirs)
		return err
	}},
	{"WorkspaceHeadsNamed", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.WorkspaceHeadsNamed(ctx, ws.Name)
		return err
	})},
	{"SpaceLeadHeadsNamed", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		if ws.Leads == LeadsNothing {
			return nil
		}
		_, err := db.SpaceLeadHeadsNamed(ctx, ws.Name, &ws.Repo)
		return err
	})},
	// A placement refused is the read's answer, not its failure.
	{"RefusePlacement", func(ctx context.Context, db DB, s *probeScope) error {
		subs, err := db.ListSubsections(ctx)
		if err != nil {
			return err
		}
		dirs := map[RepoID]string{}
		var errs []error
		for _, repo := range s.repos {
			if repo.IsZettelHome() {
				continue
			}
			dirs[repo.ID] = repo.Dir
			if err := db.RefusePlacement(ctx, repo.Dir, RegisterPlacement{OneShots: true}, nil); err != nil && !IsPlacementRefusal(err) {
				errs = append(errs, fmt.Errorf("the one-shots space of %s: %w", repo.ID, err))
			}
		}
		for _, sub := range subs {
			dir, ok := dirs[sub.Repo]
			if !ok {
				continue
			}
			if err := db.RefusePlacement(ctx, dir, RegisterPlacement{Into: sub.Name}, nil); err != nil && !IsPlacementRefusal(err) {
				errs = append(errs, fmt.Errorf("the subsection %s: %w", sub.ID, err))
			}
		}
		return errors.Join(errs...)
	}},
}
