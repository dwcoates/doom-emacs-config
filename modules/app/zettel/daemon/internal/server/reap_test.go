package server

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	rmv1 "zettel/proto/resourcemanager/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/dlog"
)

func TestReapWorktreesPassesTheSweepsReportThroughOneToOne(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Resources.reap = &rmv1.ReapWorktreesResponse{Result: &rmv1.ReapWorktreesResponse_Success{Success: &rmv1.ReapWorktreesSuccess{
		DryRun: true, Repositories: 2, Worktrees: 9,
		Removed: []*rmv1.ReapWorktreesRemoval{
			{Path: "/w/landed", Reason: rmv1.ReapWorktreesReason_REAP_WORKTREES_REASON_LANDED},
			{Path: "/w/leftover", Reason: rmv1.ReapWorktreesReason_REAP_WORKTREES_REASON_LEFTOVER},
		},
		BranchesDeleted: 1, Pruned: 1,
		Kept:     []*rmv1.ReapWorktreesKept{{Reason: rmv1.ReapWorktreesKeepReason_REAP_WORKTREES_KEEP_REASON_RECENTLY_ACTIVE, Count: 3}},
		Failures: 1,
	}}}
	want := &zettelv1.ReapWorktreesSuccess{
		DryRun: true, Repositories: 2, Worktrees: 9,
		Removed: []*zettelv1.ReapWorktreesRemoval{
			{Path: "/w/landed", Reason: zettelv1.ReapWorktreesReason_REAP_WORKTREES_REASON_LANDED},
			{Path: "/w/leftover", Reason: zettelv1.ReapWorktreesReason_REAP_WORKTREES_REASON_LEFTOVER},
		},
		BranchesDeleted: 1, Pruned: 1,
		Kept:     []*zettelv1.ReapWorktreesKept{{Reason: zettelv1.ReapWorktreesKeepReason_REAP_WORKTREES_KEEP_REASON_RECENTLY_ACTIVE, Count: 3}},
		Failures: 1,
	}

	// Act.
	resp, err := h.Client.ReapWorktrees(context.Background(), connect.NewRequest(&zettelv1.ReapWorktreesRequest{DryRun: true, Force: true}))

	// Assert.
	if err != nil || !proto.Equal(resp.Msg.GetSuccess(), want) {
		t.Fatalf("ReapWorktrees = (%v, %v), want %v", resp, err, want)
	}
	if len(h.Resources.reapAsked) != 1 || !proto.Equal(h.Resources.reapAsked[0], &rmv1.ReapWorktreesRequest{DryRun: true, Force: true}) {
		t.Fatalf("the service was asked %v, want one forced dry run", h.Resources.reapAsked)
	}
}

func TestReapWorktreesPassesEachRefusalThroughOneToOne(t *testing.T) {
	tests := []struct {
		name string
		in   *rmv1.ReapWorktreesError
		want *zettelv1.ReapWorktreesError
	}{
		{"a sweep already running", &rmv1.ReapWorktreesError{Cause: &rmv1.ReapWorktreesError_AlreadyRunning{AlreadyRunning: &rmv1.ReapWorktreesAlreadyRunning{}}},
			&zettelv1.ReapWorktreesError{Cause: &zettelv1.ReapWorktreesError_AlreadyRunning{AlreadyRunning: &zettelv1.ReapWorktreesAlreadyRunning{}}}},
		{"another service sweeping", &rmv1.ReapWorktreesError{Cause: &rmv1.ReapWorktreesError_HeldElsewhere{HeldElsewhere: &rmv1.ReapWorktreesHeldElsewhere{}}},
			&zettelv1.ReapWorktreesError{Cause: &zettelv1.ReapWorktreesError_HeldElsewhere{HeldElsewhere: &zettelv1.ReapWorktreesHeldElsewhere{}}}},
		{"a sweep that ended early", &rmv1.ReapWorktreesError{Cause: &rmv1.ReapWorktreesError_Failed{Failed: &rmv1.ReapWorktreesFailed{Detail: "db gone"}}},
			&zettelv1.ReapWorktreesError{Cause: &zettelv1.ReapWorktreesError_Failed{Failed: &zettelv1.ReapWorktreesFailed{Detail: "db gone"}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.Resources.reap = &rmv1.ReapWorktreesResponse{Result: &rmv1.ReapWorktreesResponse_Error{Error: tt.in}}

			// Act.
			resp, err := h.Client.ReapWorktrees(context.Background(), connect.NewRequest(&zettelv1.ReapWorktreesRequest{}))

			// Assert.
			if err != nil || !proto.Equal(resp.Msg.GetError(), tt.want) {
				t.Fatalf("ReapWorktrees = (%v, %v), want %v", resp, err, tt.want)
			}
		})
	}
}

func TestReapWorktreesOnAnUnreachableServiceIsUnavailable(t *testing.T) {
	h := newHarness(t)
	h.Resources.err = errors.New("the Resource Manager is unavailable")

	_, err := h.Client.ReapWorktrees(context.Background(), connect.NewRequest(&zettelv1.ReapWorktreesRequest{}))

	if connect.CodeOf(err) != connect.CodeUnavailable {
		t.Fatalf("ReapWorktrees = %v, want Unavailable", err)
	}
}

func TestAReapAnswerTheContractDoesNotDrawIsRefused(t *testing.T) {
	for name, resp := range map[string]*rmv1.ReapWorktreesResponse{
		"no result":         {},
		"an error no cause": {Result: &rmv1.ReapWorktreesResponse_Error{Error: &rmv1.ReapWorktreesError{}}},
	} {
		t.Run(name, func(t *testing.T) {
			// Arrange.
			log := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
			h.Resources.reap = resp

			// Act.
			_, err := h.Client.ReapWorktrees(context.Background(), connect.NewRequest(&zettelv1.ReapWorktreesRequest{}))

			// Assert.
			if connect.CodeOf(err) != connect.CodeInternal {
				t.Fatalf("ReapWorktrees = %v, want Internal", err)
			}
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opResources, Message: "the Resource Manager answered a worktree reap the contract does not draw"}); !ok {
				t.Fatalf("records = %+v, want the refusal recorded", log.Records())
			}
		})
	}
}

func TestTheReapEnumsAreOneToOne(t *testing.T) {
	requireSameEnum(t, rmv1.ReapWorktreesReason(0).Descriptor(), zettelv1.ReapWorktreesReason(0).Descriptor())
	requireSameEnum(t, rmv1.ReapWorktreesKeepReason(0).Descriptor(), zettelv1.ReapWorktreesKeepReason(0).Descriptor())
}
