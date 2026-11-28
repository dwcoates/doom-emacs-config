package server

import (
	"context"
	"errors"
	"strings"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	rmv1 "agentrepl/proto/resourcemanager/v1"

	"agent-repld/internal/dlog"
)

func TestPruneStoragePassesTheSweepsReportThroughOneToOne(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.Resources.prune = &rmv1.PruneStorageResponse{Result: &rmv1.PruneStorageResponse_Success{Success: &rmv1.PruneStorageSuccess{
		DryRun: true,
		Removed: []*rmv1.PruneStorageRemoval{
			{Path: "/s/shim/aaaa", Reason: rmv1.PruneStorageReason_PRUNE_STORAGE_REASON_NO_WORKSPACE, Bytes: 10},
			{Path: "/c/go-build/0a", Reason: rmv1.PruneStorageReason_PRUNE_STORAGE_REASON_UNUSED_BUILD_CACHE, Bytes: 7, Entries: 3},
		},
		Bytes:    17,
		Kept:     []*rmv1.PruneStorageKept{{Reason: rmv1.PruneStorageKeepReason_PRUNE_STORAGE_KEEP_REASON_YOUNG, Count: 3}},
		Failures: 1,
		Measured: []*rmv1.PruneStorageMeasured{{Name: "go-build", Dir: "/c/go-build", Bytes: 107, Bound: 100}},
	}}}
	want := &agentreplv1.PruneStorageSuccess{
		DryRun: true,
		Removed: []*agentreplv1.PruneStorageRemoval{
			{Path: "/s/shim/aaaa", Reason: agentreplv1.PruneStorageReason_PRUNE_STORAGE_REASON_NO_WORKSPACE, Bytes: 10},
			{Path: "/c/go-build/0a", Reason: agentreplv1.PruneStorageReason_PRUNE_STORAGE_REASON_UNUSED_BUILD_CACHE, Bytes: 7, Entries: 3},
		},
		Bytes:    17,
		Kept:     []*agentreplv1.PruneStorageKept{{Reason: agentreplv1.PruneStorageKeepReason_PRUNE_STORAGE_KEEP_REASON_YOUNG, Count: 3}},
		Failures: 1,
		Measured: []*agentreplv1.PruneStorageMeasured{{Name: "go-build", Dir: "/c/go-build", Bytes: 107, Bound: 100}},
	}

	// Act.
	resp, err := h.Client.PruneStorage(context.Background(), connect.NewRequest(&agentreplv1.PruneStorageRequest{DryRun: true}))

	// Assert.
	if err != nil || !proto.Equal(resp.Msg.GetSuccess(), want) {
		t.Fatalf("PruneStorage = (%v, %v), want %v", resp, err, want)
	}
	if len(h.Resources.pruneAsked) != 1 || !proto.Equal(h.Resources.pruneAsked[0], &rmv1.PruneStorageRequest{DryRun: true}) {
		t.Fatalf("the service was asked %v, want one dry run", h.Resources.pruneAsked)
	}
}

func TestPruneStoragePassesEachRefusalThroughOneToOne(t *testing.T) {
	tests := []struct {
		name string
		in   *rmv1.PruneStorageError
		want *agentreplv1.PruneStorageError
	}{
		{"a sweep already running", &rmv1.PruneStorageError{Cause: &rmv1.PruneStorageError_AlreadyRunning{AlreadyRunning: &rmv1.PruneStorageAlreadyRunning{}}},
			&agentreplv1.PruneStorageError{Cause: &agentreplv1.PruneStorageError_AlreadyRunning{AlreadyRunning: &agentreplv1.PruneStorageAlreadyRunning{}}}},
		{"another service sweeping", &rmv1.PruneStorageError{Cause: &rmv1.PruneStorageError_HeldElsewhere{HeldElsewhere: &rmv1.PruneStorageHeldElsewhere{}}},
			&agentreplv1.PruneStorageError{Cause: &agentreplv1.PruneStorageError_HeldElsewhere{HeldElsewhere: &agentreplv1.PruneStorageHeldElsewhere{}}}},
		{"a sweep that ended early", &rmv1.PruneStorageError{Cause: &rmv1.PruneStorageError_Failed{Failed: &rmv1.PruneStorageFailed{Detail: "db gone"}}},
			&agentreplv1.PruneStorageError{Cause: &agentreplv1.PruneStorageError_Failed{Failed: &agentreplv1.PruneStorageFailed{Detail: "db gone"}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.Resources.prune = &rmv1.PruneStorageResponse{Result: &rmv1.PruneStorageResponse_Error{Error: tt.in}}

			// Act.
			resp, err := h.Client.PruneStorage(context.Background(), connect.NewRequest(&agentreplv1.PruneStorageRequest{}))

			// Assert.
			if err != nil || !proto.Equal(resp.Msg.GetError(), tt.want) {
				t.Fatalf("PruneStorage = (%v, %v), want %v", resp, err, tt.want)
			}
		})
	}
}

func TestPruneStorageOnAnUnreachableServiceIsUnavailable(t *testing.T) {
	h := newHarness(t)
	h.Resources.err = errors.New("the Resource Manager is unavailable")

	_, err := h.Client.PruneStorage(context.Background(), connect.NewRequest(&agentreplv1.PruneStorageRequest{}))

	if connect.CodeOf(err) != connect.CodeUnavailable || !strings.Contains(err.Error(), "the Resource Manager is unavailable") {
		t.Fatalf("PruneStorage = %v, want Unavailable carrying the cause", err)
	}
}

func TestAPruneAnswerTheContractDoesNotDrawIsRefused(t *testing.T) {
	for name, resp := range map[string]*rmv1.PruneStorageResponse{
		"no result":         {},
		"an error no cause": {Result: &rmv1.PruneStorageResponse_Error{Error: &rmv1.PruneStorageError{}}},
	} {
		t.Run(name, func(t *testing.T) {
			// Arrange.
			log := dlog.NewTestLogger()
			h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log, workspace: log} })
			h.Resources.prune = resp

			// Act.
			_, err := h.Client.PruneStorage(context.Background(), connect.NewRequest(&agentreplv1.PruneStorageRequest{}))

			// Assert.
			if connect.CodeOf(err) != connect.CodeInternal {
				t.Fatalf("PruneStorage = %v, want Internal", err)
			}
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opResources, Message: "the Resource Manager answered a storage prune the contract does not draw"}); !ok {
				t.Fatalf("records = %+v, want the refusal recorded", log.Records())
			}
		})
	}
}

// requireSameEnum holds two enums the passthrough carries by value to one
// set: every value of each has the other's name at the same number.
func requireSameEnum(t *testing.T, a, b protoreflect.EnumDescriptor) {
	t.Helper()
	for _, pair := range [][2]protoreflect.EnumDescriptor{{a, b}, {b, a}} {
		values := pair[0].Values()
		for i := 0; i < values.Len(); i++ {
			v := values.Get(i)
			other := pair[1].Values().ByNumber(v.Number())
			if other == nil || other.Name() != v.Name() {
				t.Errorf("%s's %s (%d) is not %s's", pair[0].FullName(), v.Name(), v.Number(), pair[1].FullName())
			}
		}
	}
}

func TestThePruneEnumsAreOneToOne(t *testing.T) {
	requireSameEnum(t, rmv1.PruneStorageReason(0).Descriptor(), agentreplv1.PruneStorageReason(0).Descriptor())
	requireSameEnum(t, rmv1.PruneStorageKeepReason(0).Descriptor(), agentreplv1.PruneStorageKeepReason(0).Descriptor())
}
