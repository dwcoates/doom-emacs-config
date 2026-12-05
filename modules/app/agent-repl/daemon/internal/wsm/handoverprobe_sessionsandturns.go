package wsm

import (
	"context"
	"errors"
	"fmt"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	zettelv1 "agentrepl/proto/zettel/v1"

	"google.golang.org/protobuf/proto"

	"agent-repld/internal/feedid"
)

// corpusSessionsAndTurns writes one row of every shape of the sessions, their turns and held prompts, the leases, the feed's durable rows, the news digest and the Slack and GitHub subscriptions (handoverprobe.go).
//
// Its rows stand on workspaces of its own, registered by its first step and
// found again by their worktrees (stWorkspace), so a write that parks, kills,
// deletes or closes touches no other area's workspace. st-turns carries the
// turns in every close, the held prompts in every standing, the arrival waits,
// the durable feed rows and the faults; st-forked is a fork of it whose
// lineage leaves its open turn uninherited.
var corpusSessionsAndTurns = []corpusStep{
	{"the sessions and turns area's workspaces", func(ctx context.Context, db DB, c *corpus) error {
		for _, name := range stWorkspaces {
			if _, err := c.register(ctx, db, name, RegisterFacts{}); err != nil {
				return fmt.Errorf("register %s: %w", name, err)
			}
		}
		return nil
	}},
	{"a session brought up whole", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		pid := 4242
		if err := db.PutSession(ctx, Session{
			Workspace: ws.ID, HostSessionID: "host-" + c.key + "-turns", VendorSessionID: stVendor(c, stTurns) + "-started",
			ConfigDir: "/accounts/personal", SelectedConfigDir: "/accounts/personal", Model: "claude-opus", PermissionMode: "default",
			StartedAt: now, KeepaliveRestoredAt: &now, WorkBroughtUpAt: &now, UserBroughtUpAt: &now, ShimPID: &pid,
		}); err != nil {
			return err
		}
		if _, err := db.SetVendorSessionID(ctx, ws.ID, stVendor(c, stTurns)); err != nil {
			return err
		}
		return db.SetSessionModel(ctx, ws.ID, "claude-sonnet")
	}},
	{"a turn in every close", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		user := conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT.String()
		agent := conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT.String()
		address := &OutputAddress{
			Feed: feedid.Feed{Agent: &conversationv1.AgentId{Value: "agent-1"}},
			Parent: &feedid.Ref{WS: ws.ID, Feed: feedid.Feed{Root: true},
				Row: feedid.RowKey{Kind: feedid.KindPrompt, ID: string(stTurn(c, "done"))}},
		}
		turns := []struct {
			turn Turn
			how  *TurnClose
		}{
			{Turn{ID: stTurn(c, "done"), Text: "do the thing", Origin: user, Address: address}, stClose(CloseCompleted)},
			// A text that may be a slash command is the one TurnStarts answers.
			{Turn{ID: stTurn(c, "compact"), Text: "/compact", Origin: user}, stClose(CloseCompleted)},
			{Turn{ID: stTurn(c, "open"), Text: "a note from another agent", Origin: agent, SentBy: &c.main.ID}, nil},
			{Turn{ID: stTurn(c, "thread"), Text: "q", Origin: user, Question: stThreadQuestion()}, stClose(CloseKilled)},
			{Turn{ID: stTurn(c, "folded"), Text: "and this too", Origin: user}, stClose(CloseFolded)},
			{Turn{ID: stTurn(c, "withdrawn"), Text: "join", Origin: user}, stClose(CloseWithdrawn)},
			{Turn{ID: stTurn(c, "failed"), Text: "fail", Origin: user}, stClose(CloseFailed)},
			{Turn{ID: stTurn(c, "orphaned"), Text: "lost", Origin: user}, stClose(CloseOrphaned)},
			// Closed, and still marked for its resubmission.
			{Turn{ID: stTurn(c, "displaced-closed"), Text: "captured", Origin: user, Displaced: true}, stClose(CloseCompleted)},
		}
		for i, one := range turns {
			one.turn.Workspace = ws.ID
			one.turn.StartedAt = now.Add(time.Duration(i) * time.Millisecond)
			if err := db.PutTurn(ctx, one.turn); err != nil {
				return fmt.Errorf("put turn %s: %w", one.turn.ID, err)
			}
			if one.how == nil {
				continue
			}
			if err := db.CloseTurn(ctx, one.turn.ID, one.turn.StartedAt.Add(time.Second), *one.how); err != nil {
				return fmt.Errorf("close turn %s: %w", one.turn.ID, err)
			}
		}
		return db.RecordTurnSuccession(ctx, TurnSuccession{Workspace: ws.ID, Turn: stTurn(c, "folded"), Kind: SuccessionFolded, Successor: stTurn(c, "open"), At: now})
	}},
	{"a displaced turn claimed and resubmitted", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		if err := db.PutTurn(ctx, Turn{ID: stTurn(c, "displaced"), Workspace: ws.ID, Text: "captured",
			Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT.String(), Displaced: true, StartedAt: now}); err != nil {
			return err
		}
		if err := db.PutTurn(ctx, Turn{ID: stTurn(c, "resubmitted"), Workspace: ws.ID, Text: "captured",
			Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_DISPLACED_TURN_RESUME.String(), StartedAt: now}); err != nil {
			return err
		}
		claim, err := db.ClaimDisplacedTurn(ctx, stTurn(c, "displaced"), stTurn(c, "resubmitted"), now)
		if err != nil {
			return err
		}
		if !claim.Claimed {
			return errors.New("the displaced turn was not claimed")
		}
		return db.CloseTurn(ctx, stTurn(c, "resubmitted"), now.Add(time.Second), CloseCompleted)
	}},
	{"an idempotency key accepted, decided on a terminal and re-driven", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		if _, err := db.ClaimIdempotencyKey(ctx, ws.ID, "key-accepted", stTurn(c, "done")); err != nil {
			return err
		}
		if err := db.AcceptIdempotencyKey(ctx, ws.ID, "key-accepted", stTurn(c, "done")); err != nil {
			return err
		}
		if _, err := db.ClaimIdempotencyKey(ctx, ws.ID, "key-terminal", stTurn(c, "failed")); err != nil {
			return err
		}
		if claim, err := db.ClaimIdempotencyKey(ctx, ws.ID, "key-terminal", stTurn(c, "unused")); err != nil {
			return err
		} else if claim.Evidence != EvidenceTerminal {
			return fmt.Errorf("the claim on a failed turn was decided on %q", claim.Evidence)
		}
		// A turn the agent's death closed is reopened by the retry's claim.
		if _, err := db.ClaimIdempotencyKey(ctx, ws.ID, "key-redriven", stTurn(c, "agent-died")); err != nil {
			return err
		}
		if err := db.PutTurn(ctx, Turn{ID: stTurn(c, "agent-died"), Workspace: ws.ID, Text: "retried",
			Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT.String(), StartedAt: now}); err != nil {
			return err
		}
		if err := db.CloseTurn(ctx, stTurn(c, "agent-died"), now.Add(time.Second), CloseAgentDied); err != nil {
			return err
		}
		if claim, err := db.ClaimIdempotencyKey(ctx, ws.ID, "key-redriven", stTurn(c, "unused")); err != nil {
			return err
		} else if claim.Standing != ClaimRedriven || !claim.Reopened {
			return fmt.Errorf("the retry of an agent-died turn stood %s, reopened %v", claim.Standing, claim.Reopened)
		}
		return nil
	}},
	{"a held prompt in every standing", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		user := conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT.String()
		shutdown, reconnect, coldGate := HoldShutdown, HoldReconnect, HoldColdGate
		withdrawn := stTurn(c, "withdrawn")
		holds := []HeldPrompt{
			{Turn: stTurn(c, "held-shutdown"), Origin: user, Hold: &shutdown, ScheduleID: "drain-" + c.key,
				Classification: &Classification{Arm: ArmUninterruptibleTurn, Reason: "a compaction runs",
					Command: conversationv1.SessionCommand_SESSION_COMMAND_COMPACT, At: now, Turn: stTurn(c, "open")}},
			{Turn: stTurn(c, "held-act"), Origin: user, Hold: &reconnect, Delivery: DeliveryDeferred, Act: &HeldAct{Kind: ActModel, Value: "claude-opus"}},
			{Turn: stTurn(c, "held-now"), Origin: user, Hold: &coldGate, Delivery: DeliveryNow,
				SentNow: &SentNow{At: now, WaitsFor: "the cold gate's answer"},
				Target:  &feedid.Ref{WS: ws.ID, Feed: feedid.Feed{Root: true}, Row: feedid.RowKey{Kind: feedid.KindTurnEnded, ID: string(stTurn(c, "done"))}},
				Ask:     &ThreadAsk{Parent: stThreadQuestion().Parent}},
			{Turn: stTurn(c, "held-reheld"), Origin: user, ReheldFrom: &withdrawn},
			{Turn: stTurn(c, "held-into"), Origin: user},
			{Turn: stTurn(c, "held-from"), Origin: user},
			{Turn: stTurn(c, "held-dropped"), Origin: user},
			{Turn: stTurn(c, "held-delivered"), Origin: user},
		}
		if _, err := db.ClaimIdempotencyKey(ctx, ws.ID, "key-held", stTurn(c, "held-delivered")); err != nil {
			return err
		}
		for i, h := range holds {
			h.Workspace = ws.ID
			h.Said = stSaid(string(h.Turn))
			h.QueuedAt = now.Add(time.Duration(i) * time.Millisecond)
			if err := db.PutHeldPrompt(ctx, h); err != nil {
				return fmt.Errorf("hold %s: %w", h.Turn, err)
			}
		}
		if claim, err := db.ClaimIdempotencyKey(ctx, ws.ID, "key-held", stTurn(c, "unused")); err != nil {
			return err
		} else if claim.Evidence != EvidenceHeld {
			return fmt.Errorf("the claim on a held prompt was decided on %q", claim.Evidence)
		}
		if err := db.UpdateHeldPromptClassification(ctx, stTurn(c, "held-act"), Classification{Arm: ArmHoldForTurnEnd, Reason: "the turn runs", At: now, Turn: stTurn(c, "compact")}); err != nil {
			return err
		}
		if _, err := db.RetireVerdictsJudgedAgainst(ctx, ws.ID, stTurn(c, "compact")); err != nil {
			return err
		}
		buildRefresh := HoldBuildRefresh
		if err := db.UpdateHeldPromptHold(ctx, stTurn(c, "held-act"), &buildRefresh, ""); err != nil {
			return err
		}
		if err := db.UpdateHeldPromptClassification(ctx, stTurn(c, "held-into"), Classification{Arm: ArmInterject, Reason: "urgent", At: now}); err != nil {
			return err
		}
		if err := db.ReplaceHeldPromptSaid(ctx, stTurn(c, "held-now"), stSaid("edited")); err != nil {
			return err
		}
		if err := db.SetHeldPromptSentNow(ctx, stTurn(c, "held-shutdown"), &SentNow{At: now, WaitsFor: "the drain"}); err != nil {
			return err
		}
		if err := db.CoalesceHeldPrompts(ctx, Coalescence{Into: stTurn(c, "held-into"), From: stTurn(c, "held-from"),
			Said: stSaid("merged"), Retired: Tombstone{Kind: "coalesced", At: now}}); err != nil {
			return err
		}
		if err := db.TombstoneHeldPrompt(ctx, stTurn(c, "held-dropped"), Tombstone{Kind: "dropped", At: now}); err != nil {
			return err
		}
		// A delivered hold runs as the turn of its own id, so the read probe
		// finds its retired row through the turn.
		if err := db.TombstoneHeldPrompts(ctx, []TurnID{stTurn(c, "held-delivered")}, Tombstone{Kind: "delivered", At: now}); err != nil {
			return err
		}
		if err := db.PutTurn(ctx, Turn{ID: stTurn(c, "held-delivered"), Workspace: ws.ID, Text: "held-delivered", Origin: user, StartedAt: now}); err != nil {
			return err
		}
		return db.CloseTurn(ctx, stTurn(c, "held-delivered"), now.Add(time.Second), CloseCompleted)
	}},
	{"an arrival wait", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		waits := []ArrivalWait{
			{Turn: stTurn(c, "wait-notice"), Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_NOTICE.String(), Reason: WaitSession, Why: "the session is coming up"},
			{Turn: stTurn(c, "wait-agent"), Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT.String(), SentBy: &c.main.ID, Reason: WaitTurnEnd, Why: "a compaction runs"},
			{Turn: stTurn(c, "wait-delivered"), Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_QUEUE_NOTICE.String(), Reason: WaitBounce, Why: "the shim is replaced"},
		}
		for i, w := range waits {
			w.Workspace = ws.ID
			w.Said = stSaid(string(w.Turn))
			w.QueuedAt = now.Add(time.Duration(i) * time.Millisecond)
			if err := db.PutArrivalWait(ctx, w); err != nil {
				return fmt.Errorf("wait %s: %w", w.Turn, err)
			}
		}
		again := waits[1]
		again.Workspace, again.Said, again.QueuedAt = ws.ID, stSaid("again"), now
		again.Reason, again.Why = WaitVendor, "the vendor refuses the session"
		if err := db.PutArrivalWait(ctx, again); err != nil {
			return err
		}
		_, err = db.DeleteArrivalWait(ctx, stTurn(c, "wait-delivered"))
		return err
	}},
	{"a signed-in, a reconnected and a rolled-back turn", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		if err := db.RecordSignedInTurns(ctx, ws.ID, []TurnID{stTurn(c, "failed")}); err != nil {
			return err
		}
		if err := db.RecordReconnectedTurns(ctx, ws.ID, []TurnID{stTurn(c, "open")}); err != nil {
			return err
		}
		return db.RecordRolledBackTurns(ctx, ws.ID, []TurnID{stTurn(c, "thread")})
	}},
	{"turns cut by a stand-down, resumed and owed", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stCut)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		pid := 4343
		if err := db.PutSession(ctx, Session{Workspace: ws.ID, HostSessionID: "host-" + c.key + "-cut", VendorSessionID: stVendor(c, stCut), StartedAt: now}); err != nil {
			return err
		}
		if err := db.SetShimPID(ctx, ws.ID, &pid); err != nil {
			return err
		}
		if err := db.SetShimPID(ctx, ws.ID, nil); err != nil {
			return err
		}
		// A turn whose submission the queue never accepted is cut as orphaned
		// and owes nothing.
		if _, err := db.ClaimIdempotencyKey(ctx, ws.ID, "key-cut", stTurn(c, "cut-unaccepted")); err != nil {
			return err
		}
		for _, name := range []string{"cut-accepted", "cut-unaccepted", "cut-owed"} {
			if err := db.PutTurn(ctx, Turn{ID: stTurn(c, name), Workspace: ws.ID, Text: name,
				Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT.String(), StartedAt: now}); err != nil {
				return err
			}
		}
		if err := db.CloseTurn(ctx, stTurn(c, "cut-owed"), now, CloseKilled); err != nil {
			return err
		}
		if _, err := db.CloseOrphans(ctx, ws.ID, now.Add(time.Second), ResumeCut); err != nil {
			return err
		}
		if _, err := db.ClaimResumptions(ctx, ws.ID, stTurn(c, "cut-resumed"), now.Add(2*time.Second)); err != nil {
			return err
		}
		return db.OweResumption(ctx, ws.ID, stTurn(c, "cut-owed"), now)
	}},
	{"a fork whose lineage leaves an open turn uninherited", func(ctx context.Context, db DB, c *corpus) error {
		parent, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		ws, err := stWorkspace(ctx, db, c, stForked)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		if err := db.PutSession(ctx, Session{Workspace: ws.ID, HostSessionID: "host-" + c.key + "-forked", StartedAt: now}); err != nil {
			return err
		}
		if err := db.PutPendingFork(ctx, PendingFork{Workspace: ws.ID, Parent: parent.ID}); err != nil {
			return err
		}
		return db.ResolveFork(ctx, stVendor(c, stForked), ForkLineage{Workspace: ws.ID, Parent: parent.ID,
			ParentBook: "book-" + c.key, ThroughMs: now.UnixMilli(), Uninherited: []TurnID{stTurn(c, "open")}})
	}},
	{"a session bound to its own fork, owing a summary", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stOwnFork)
		if err != nil {
			return err
		}
		return db.BindSessionToOwnFork(ctx, Session{Workspace: ws.ID, HostSessionID: "host-" + c.key + "-own-fork", StartedAt: time.Now().UTC()},
			stVendor(c, stOwnFork)+"-copied", &OwedStartWork{SummaryOf: stVendor(c, stOwnFork) + "-summarized"})
	}},
	{"a bound session's context summary, owed revision and fresh conversation", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stBound)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		if err := db.BindSession(ctx, Session{Workspace: ws.ID, HostSessionID: "host-" + c.key + "-bound", VendorSessionID: stVendor(c, stBound), StartedAt: now},
			&OwedStartWork{Compact: true}); err != nil {
			return err
		}
		if err := db.SettleOwedStartWork(ctx, ws.ID, "what the conversation did"); err != nil {
			return err
		}
		summary, found, err := db.TakeOwedContextSummary(ctx, ws.ID)
		if err != nil {
			return err
		}
		if !found {
			return errors.New("the settled start work left no context summary")
		}
		if err := db.RestoreOwedContextSummary(ctx, ws.ID, summary); err != nil {
			return err
		}
		if err := db.OweRevision(ctx, ws.ID, OwedRevision{Unit: "unit-1", Original: "before", Revised: "after", OwedAtNs: now.UnixNano()}); err != nil {
			return err
		}
		owed, err := db.TakeOwedRevisions(ctx, ws.ID)
		if err != nil {
			return err
		}
		if err := db.RestoreOwedRevisions(ctx, ws.ID, owed); err != nil {
			return err
		}
		return db.AnnounceFreshConversation(ctx, ws.ID, stVendor(c, stBound))
	}},
	{"a parked session", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stBound)
		if err != nil {
			return err
		}
		if _, err := db.RetireParksInRemoteControl(ctx); err != nil {
			return err
		}
		return db.ParkSession(ctx, ws.ID, "idle past the cache", time.Now().UTC())
	}},
	{"a session killed, one revived and one deleted", func(ctx context.Context, db DB, c *corpus) error {
		now := time.Now().UTC()
		for _, one := range []struct {
			name, kind string
			revive     bool
		}{
			{stKilled, "killed", false},
			{stRevived, "shim_died", true},
			{stDeleted, terminalDeleted, false},
		} {
			ws, err := stWorkspace(ctx, db, c, one.name)
			if err != nil {
				return err
			}
			if err := db.PutSession(ctx, Session{Workspace: ws.ID, HostSessionID: "host-" + c.key + "-" + one.name, VendorSessionID: stVendor(c, one.name), StartedAt: now}); err != nil {
				return err
			}
			if err := db.SetSessionTerminal(ctx, ws.ID, SessionTerminal{Kind: one.kind, Detail: "the corpus ended it", At: now}); err != nil {
				return err
			}
			if !one.revive {
				continue
			}
			if err := db.ClearSessionTerminal(ctx, ws.ID); err != nil {
				return err
			}
		}
		return nil
	}},
	{"a queue bypass holder and its parked conversation", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stBypass)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		if err := db.TakeQueueBypass(ctx, ws.ID, now); err != nil {
			return err
		}
		if err := db.SwapParkedConversation(ctx, ws.ID, stVendor(c, stBypass)+"-parked", now, false); err != nil {
			return err
		}
		if err := db.SetParkedKeepalive(ctx, ws.ID, now); err != nil {
			return err
		}
		return db.MarkParkedCold(ctx, ws.ID)
	}},
	{"a workspace's remote control", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stRemote)
		if err != nil {
			return err
		}
		if _, err := db.SetRemoteControlMode(ctx, ws.ID, RemoteControlOn); err != nil {
			return err
		}
		if err := db.SetRemoteControlBridgeSession(ctx, ws.ID, "bridge-"+c.key); err != nil {
			return err
		}
		_, err = db.RetireParkInRemoteControl(ctx, ws.ID)
		return err
	}},
	{"a cold gate, a projected cold gate and a cold read payment", func(ctx context.Context, db DB, c *corpus) error {
		standing, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		cleared, err := stWorkspace(ctx, db, c, stCut)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		cold := &conversationv1.SessionCold{ContextTokens: 120000, LastRequestAtMs: now.Add(-time.Hour).UnixMilli()}
		for _, ws := range []Workspace{standing, cleared} {
			if err := db.SetColdGate(ctx, ws.ID, ColdGateRecord{VendorSessionID: stVendor(c, stTurns), Cold: cold, ConfigDir: "/accounts/personal"}); err != nil {
				return err
			}
			if err := db.SetProjectedColdGate(ctx, ws.ID, now.Add(time.Hour), cold); err != nil {
				return err
			}
			if err := db.PutColdReadPayment(ctx, ws.ID, ColdReadPayment{VendorSessionID: stVendor(c, stTurns), LastRequestAtMs: cold.LastRequestAtMs, Model: "claude-opus", PaidAt: now}); err != nil {
				return err
			}
		}
		if _, err := db.ClearColdGate(ctx, cleared.ID); err != nil {
			return err
		}
		if _, err := db.ClearProjectedColdGate(ctx, cleared.ID); err != nil {
			return err
		}
		return db.DropColdReadPayment(ctx, cleared.ID)
	}},
	{"a workspace's keep-alive, work and interaction instants", func(ctx context.Context, db DB, c *corpus) error {
		bound, err := stWorkspace(ctx, db, c, stBound)
		if err != nil {
			return err
		}
		turns, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		cut, err := stWorkspace(ctx, db, c, stCut)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		if err := db.SetLastKeepalive(ctx, bound.ID, now); err != nil {
			return err
		}
		if _, err := db.AddKeepaliveRunSpend(ctx, bound.ID, KeepaliveRunTokens{Uncached: 10, CacheRead: 20000, Write5m: 5, Write1h: 1, Output: 30}); err != nil {
			return err
		}
		if _, _, err := db.EndKeepaliveRun(ctx, bound.ID, RunEndingCap); err != nil {
			return err
		}
		if err := db.SetKeepaliveOwing(ctx, bound.ID, true, now); err != nil {
			return err
		}
		if err := db.SetKeepaliveOwing(ctx, cut.ID, false, now); err != nil {
			return err
		}
		if err := db.BindNewConversation(ctx, cut.ID, now); err != nil {
			return err
		}
		if err := db.RecordWork(ctx, turns.ID, now, WorkPromptDelivered); err != nil {
			return err
		}
		if _, err := db.MarkCacheCold(ctx, turns.ID); err != nil {
			return err
		}
		if err := db.HoldMergeRestoreModel(ctx, cut.ID, "claude-opus"); err != nil {
			return err
		}
		if _, _, err := db.TakeMergeRestoreModel(ctx, cut.ID); err != nil {
			return err
		}
		if err := db.HoldMergeRestoreModel(ctx, bound.ID, "claude-opus"); err != nil {
			return err
		}
		if err := db.SetViewedStatus(ctx, turns.ID, "needs_input"); err != nil {
			return err
		}
		if err := db.SetInteractedAt(ctx, turns.ID, now); err != nil {
			return err
		}
		return db.SetStatusChangedAt(ctx, turns.ID, now)
	}},
	{"a durable feed row, and a pinned one settled", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		cleared, err := stWorkspace(ctx, db, c, stCut)
		if err != nil {
			return err
		}
		for _, row := range []DurableFeedRow{
			stDurableRow(ws.ID, "row-plain", "1.a", ""),
			stDurableRow(ws.ID, "row-pinned", "0.pin", ""),
			stDurableRow(ws.ID, "row-pinned", "1.b", "0.pin"),
			stDurableRow(cleared.ID, "row-cleared", "1.a", ""),
		} {
			if err := db.PutDurableFeedRow(ctx, row); err != nil {
				return fmt.Errorf("durable row %s at %s: %w", row.RowID, row.OrderKey, err)
			}
		}
		return db.ClearDurableFeedRows(ctx, cleared.ID)
	}},
	{"a fault open, a daemon's fault and a fault closed", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stTurns)
		if err != nil {
			return err
		}
		now := time.Now().UTC()
		if _, err := db.OpenFault(ctx, Fault{Workspace: &ws.ID, Kind: "keepalive_failed", Detail: "the vendor refused", Evidence: map[string]string{"attempt": "1"}, OpenedAt: now}); err != nil {
			return err
		}
		if _, err := db.OpenFault(ctx, Fault{Kind: "store_unreachable", Detail: "dial refused", OpenedAt: now}); err != nil {
			return err
		}
		closed, err := db.OpenFault(ctx, Fault{Workspace: &ws.ID, Kind: "shim_exited", Detail: "exit 1"})
		if err != nil {
			return err
		}
		return db.CloseFault(ctx, closed, now.Add(time.Second))
	}},
	{"a drain schedule", func(ctx context.Context, db DB, _ *corpus) error {
		now := time.Now().UTC()
		return db.PutDrainSchedule(ctx, DrainSchedule{Reason: "deploy", Deadline: now.Add(time.Minute), SetAt: now})
	}},
	{"the agent-repl session", func(ctx context.Context, db DB, _ *corpus) error {
		return db.PutAgentReplSession(ctx, AgentReplSession{StartedAt: time.Now().UTC(), Began: SessionBeganLogin})
	}},
	// ProbeEveryWrite quiesces every open workspace under a lease of its own,
	// so the lease left standing is a closed workspace's.
	{"a lease held on a closed workspace owed a nuke", func(ctx context.Context, db DB, c *corpus) error {
		ws, err := stWorkspace(ctx, db, c, stLeased)
		if err != nil {
			return err
		}
		lease, err := db.AcquireLease(ctx, ws.ID, HolderDrain, PolicyHold)
		if err != nil {
			return err
		}
		if err := db.SetLeasePolicy(ctx, lease.ID, PolicyParked); err != nil {
			return err
		}
		now := time.Now().UTC()
		if err := db.OweNuke(ctx, ws.ID, now); err != nil {
			return err
		}
		return db.MarkClosed(ctx, ws.ID, Closure{At: now, By: CloseByDaemon, How: HowClosed})
	}},
}

// readSessionsAndTurns is every read of the sessions, their turns and held prompts, the leases, the feed's durable rows, the news digest and the Slack and GitHub subscriptions (handoverprobe.go).
//
// A read by turn takes its turns from the reads that name them
// (stTurnsOf).
var readSessionsAndTurns = []readStep{
	{"Sessions", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.Sessions(ctx)
		return err
	}},
	{"Session", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.Session(ctx, ws.ID)
		return err
	})},
	{"FreshConversationAnnounced", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		sess, found, err := db.Session(ctx, ws.ID)
		if err != nil || !found {
			return err
		}
		_, err = db.FreshConversationAnnounced(ctx, ws.ID, sess.VendorSessionID)
		return err
	})},
	{"TurnStarts", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.TurnStarts(ctx)
		return err
	}},
	{"AllDisplacedTurns", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.AllDisplacedTurns(ctx)
		return err
	}},
	{"HasTurns", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.HasTurns(ctx, ws.ID)
		return err
	})},
	{"OpenTurns", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.OpenTurns(ctx, ws.ID)
		return err
	})},
	{"RecentConversationPrompts", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.RecentConversationPrompts(ctx, ws.ID, stPromptLimit)
		return err
	})},
	{"Turn", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		turns, err := stTurnsOf(ctx, db, ws.ID)
		if err != nil {
			return err
		}
		for _, turn := range turns {
			// A held prompt's or a wait's turn is no recorded turn yet.
			if _, err := db.Turn(ctx, ws.ID, turn); err != nil && !errors.Is(err, ErrNotFound) {
				return fmt.Errorf("turn %s: %w", turn, err)
			}
		}
		return nil
	})},
	{"TurnCloses", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		turns, err := stTurnsOf(ctx, db, ws.ID)
		if err != nil {
			return err
		}
		_, err = db.TurnCloses(ctx, ws.ID, turns)
		return err
	})},
	{"TurnAddresses", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		turns, err := stTurnsOf(ctx, db, ws.ID)
		if err != nil {
			return err
		}
		_, err = db.TurnAddresses(ctx, ws.ID, turns)
		return err
	})},
	{"RecordedTurns", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		turns, err := stTurnsOf(ctx, db, ws.ID)
		if err != nil {
			return err
		}
		_, err = db.RecordedTurns(ctx, ws.ID, turns)
		return err
	})},
	{"SucceedingTurn", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		turns, err := stTurnsOf(ctx, db, ws.ID)
		if err != nil {
			return err
		}
		for _, turn := range turns {
			if _, err := db.SucceedingTurn(ctx, turn); err != nil {
				return fmt.Errorf("turn %s: %w", turn, err)
			}
		}
		return nil
	})},
	{"HeldPromptByTurn", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		turns, err := stTurnsOf(ctx, db, ws.ID)
		if err != nil {
			return err
		}
		for _, turn := range turns {
			if _, _, err := db.HeldPromptByTurn(ctx, turn); err != nil {
				return fmt.Errorf("turn %s: %w", turn, err)
			}
		}
		return nil
	})},
	{"AllHeldPrompts", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.AllHeldPrompts(ctx)
		return err
	}},
	{"AllArrivalWaits", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.AllArrivalWaits(ctx)
		return err
	}},
	{"OwedStartWork", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.OwedStartWork(ctx, ws.ID)
		return err
	})},
	{"DurableFeedRows", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		rows, err := db.DurableFeedRows(ctx, ws.ID)
		if err != nil {
			return err
		}
		for _, row := range rows {
			if _, _, _, err := db.DurableFeedRowRank(ctx, ws.ID, row.RowID); err != nil {
				return fmt.Errorf("the rank of row %s: %w", row.RowID, err)
			}
		}
		return nil
	})},
	{"MatchDurableFeedRows", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.MatchDurableFeedRows(ctx, nil, func(WorkspaceID, string) bool { return true })
		return err
	}},
	{"OpenFaults", func(ctx context.Context, db DB, _ *probeScope) error {
		faults, err := db.OpenFaults(ctx, FaultScope{})
		if err != nil {
			return err
		}
		for _, f := range faults {
			if _, err := db.Fault(ctx, f.ID); err != nil {
				return fmt.Errorf("fault %s: %w", f.ID, err)
			}
			if f.Workspace == nil {
				continue
			}
			if _, err := db.FaultRecorded(ctx, FaultMatch{Workspace: *f.Workspace, Kind: f.Kind}); err != nil {
				return fmt.Errorf("whether fault %s was recorded: %w", f.ID, err)
			}
		}
		return nil
	}},
	{"DrainSchedule", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.DrainSchedule(ctx)
		return err
	}},
	{"Lease", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.Lease(ctx, ws.ID)
		return err
	})},
	{"ForeignLeases", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ForeignLeases(ctx)
		return err
	}},
	{"AgentReplSession", func(ctx context.Context, db DB, _ *probeScope) error {
		_, _, err := db.AgentReplSession(ctx)
		return err
	}},
	{"QueueBypass", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.QueueBypass(ctx, ws.ID)
		return err
	})},
	{"RemoteControl", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, err := db.RemoteControl(ctx, ws.ID)
		return err
	})},
	{"ColdGate", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.ColdGate(ctx, ws.ID)
		return err
	})},
	{"ColdGateWorkspaces", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ColdGateWorkspaces(ctx)
		return err
	}},
	{"ProjectedColdGate", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.ProjectedColdGate(ctx, ws.ID)
		return err
	})},
	{"ProjectedColdGates", func(ctx context.Context, db DB, _ *probeScope) error {
		_, err := db.ProjectedColdGates(ctx)
		return err
	}},
	{"ColdReadPaymentOf", eachWorkspace(func(ctx context.Context, db DB, ws Workspace) error {
		_, _, err := db.ColdReadPaymentOf(ctx, ws.ID)
		return err
	})},
}

// The sessions and turns area's workspaces, each registered on a worktree of
// the same name.
const (
	stTurns   = "st-turns"
	stCut     = "st-cut"
	stForked  = "st-forked"
	stOwnFork = "st-own-fork"
	stBound   = "st-bound"
	stKilled  = "st-killed"
	stRevived = "st-revived"
	stDeleted = "st-deleted"
	stBypass  = "st-bypass"
	stRemote  = "st-remote"
	stLeased  = "st-leased"
)

// stWorkspaces is every workspace the area registers.
var stWorkspaces = []string{stTurns, stCut, stForked, stOwnFork, stBound, stKilled, stRevived, stDeleted, stBypass, stRemote, stLeased}

// stPromptLimit bounds the conversation prompts the read probe asks for: more
// than any conversation the corpus writes.
const stPromptLimit = 1 << 16

// stWorkspace finds the seeding's workspace NAME again, by its worktree.
func stWorkspace(ctx context.Context, db DB, c *corpus, name string) (Workspace, error) {
	dir, err := c.worktree(name)
	if err != nil {
		return Workspace{}, err
	}
	return db.WorkspaceByDir(ctx, dir)
}

// stTurn is the seeding's turn NAME: a turn id is unique across the file, so
// it carries the seeding's key.
func stTurn(c *corpus, name string) TurnID {
	return TurnID(c.key + "-st-" + name)
}

// stVendor is the vendor session id of the seeding's workspace NAME.
func stVendor(c *corpus, name string) string {
	return "vendor-" + c.key + "-" + name
}

// stClose is HOW, addressed.
func stClose(how TurnClose) *TurnClose {
	return &how
}

// stSaid is a submission of TEXT.
func stSaid(text string) *conversationv1.UserSaid {
	return &conversationv1.UserSaid{Content: &conversationv1.UserContent{Blocks: []*conversationv1.UserContentBlock{{
		Block: &conversationv1.UserContentBlock_Text{Text: &conversationv1.TextBlock{Text: text}},
	}}}}
}

// stThreadQuestion is a zettel thread's question, asked of a quoted node.
func stThreadQuestion() *ThreadQuestion {
	return &ThreadQuestion{Text: "What is hydronium?", Parent: &zettelv1.NodeParent{Origin: &zettelv1.NodeParent_Node{Node: &zettelv1.NodeParentNode{
		Node: &zettelv1.NodeId{Id: "n1"}, Revision: &zettelv1.RevisionNumber{Number: 1},
		Quote: &zettelv1.NodeQuote{Text: "forms hydronium"},
	}}}}
}

// stDurableRow is the durable row ID of workspace WS drawn at KEY, settling
// from the pin key SETTLEDFROM when it is set. The encoded row carries its own
// key.
func stDurableRow(ws WorkspaceID, id, key, settledFrom string) DurableFeedRow {
	row, err := proto.Marshal(&frontendv1.FeedRow{Id: &frontendv1.FeedId{Value: id}, Order: &frontendv1.FeedRowOrder{Key: key}})
	if err != nil {
		panic(fmt.Sprintf("wsm: encode the corpus's durable row %s: %v", id, err))
	}
	return DurableFeedRow{Workspace: ws, RowID: id, Plane: 2, OrderKey: key, SettledFrom: settledFrom, Row: row}
}

// stTurnsOf is every turn the file names for workspace ID, each once: its
// conversation's own prompts, its open turns, its standing holds, its waits,
// its owed resumptions and its turn sets.
func stTurnsOf(ctx context.Context, db DB, id WorkspaceID) ([]TurnID, error) {
	seen := map[TurnID]bool{}
	var out []TurnID
	add := func(turn TurnID) {
		if !seen[turn] {
			seen[turn] = true
			out = append(out, turn)
		}
	}
	prompts, err := db.RecentConversationPrompts(ctx, id, stPromptLimit)
	if err != nil {
		return nil, fmt.Errorf("the conversation prompts: %w", err)
	}
	for _, p := range prompts {
		if p.Workspace == id {
			add(p.Turn)
		}
	}
	open, err := db.OpenTurns(ctx, id)
	if err != nil {
		return nil, fmt.Errorf("the open turns: %w", err)
	}
	for _, t := range open {
		add(t.ID)
	}
	held, err := db.HeldPrompts(ctx, id)
	if err != nil {
		return nil, fmt.Errorf("the held prompts: %w", err)
	}
	for _, h := range held {
		add(h.Turn)
	}
	waits, err := db.ArrivalWaits(ctx, id)
	if err != nil {
		return nil, fmt.Errorf("the arrival waits: %w", err)
	}
	for _, w := range waits {
		add(w.Turn)
	}
	for _, set := range []struct {
		name string
		read func(context.Context, WorkspaceID) ([]TurnID, error)
	}{
		{"owed resumptions", db.OwedTurns},
		{"signed-in turns", db.SignedInTurns},
		{"reconnected turns", db.ReconnectedTurns},
		{"rolled-back turns", db.RolledBackTurns},
	} {
		turns, err := set.read(ctx, id)
		if err != nil {
			return nil, fmt.Errorf("the %s: %w", set.name, err)
		}
		for _, turn := range turns {
			add(turn)
		}
	}
	return out, nil
}
