package server

import (
	"context"
	"errors"
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/wsm"
)

func treeWrapSetRequest(columns uint32) *agentreplv1.UpdateTreeWrapColumnsRequest {
	return &agentreplv1.UpdateTreeWrapColumnsRequest{Workspace: ref(), Action: &agentreplv1.UpdateTreeWrapColumnsRequest_Set{
		Set: &agentreplv1.UpdateTreeWrapColumnsSet{Columns: columns},
	}}
}

func treeWrapClearRequest() *agentreplv1.UpdateTreeWrapColumnsRequest {
	return &agentreplv1.UpdateTreeWrapColumnsRequest{Workspace: ref(), Action: &agentreplv1.UpdateTreeWrapColumnsRequest_Clear{
		Clear: &agentreplv1.UpdateTreeWrapColumnsClear{},
	}}
}

func TestUpdateTreeWrapColumnsRelaysEachActionToTheVerb(t *testing.T) {
	tests := []struct {
		name        string
		req         *agentreplv1.UpdateTreeWrapColumnsRequest
		wantColumns *uint32
		wantAuto    bool
	}{
		{name: "set passes its columns and answers them", req: treeWrapSetRequest(40), wantColumns: ptr(uint32(40))},
		{name: "clear passes nil and answers automatic", req: treeWrapClearRequest(), wantAuto: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			resp, err := h.Client.UpdateTreeWrapColumns(context.Background(), connect.NewRequest(tt.req))

			// Assert
			if err != nil || resp.Msg.GetSuccess() == nil {
				t.Fatalf("UpdateTreeWrapColumns = (%v, %v), want a success", resp, err)
			}
			if len(h.Verbs.treeWrapAsks) != 1 {
				t.Fatalf("verb asked %d times, want once", len(h.Verbs.treeWrapAsks))
			}
			got := h.Verbs.treeWrapAsks[0]
			if (got == nil) != (tt.wantColumns == nil) || (got != nil && *got != *tt.wantColumns) {
				t.Fatalf("verb saw %v, want %v", got, tt.wantColumns)
			}
			success := resp.Msg.GetSuccess()
			if (success.GetAuto() != nil) != tt.wantAuto {
				t.Fatalf("standing = %v, want auto=%v", success, tt.wantAuto)
			}
			if tt.wantColumns != nil && success.GetColumns().GetColumns() != *tt.wantColumns {
				t.Fatalf("standing columns = %d, want %d", success.GetColumns().GetColumns(), *tt.wantColumns)
			}
		})
	}
}


func TestUpdateTreeWrapColumnsChangesTheWorkspaceTheRefNames(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.DB.workspaces["ws-2"] = wsm.Workspace{ID: "ws-2", Dir: "/tmp/ws-2", Name: "two"}
	req := treeWrapSetRequest(40)
	req.Workspace = &workspacev1.WorkspaceRef{Id: "ws-2", Dir: "/tmp/ws-2"}

	// Act
	resp, err := h.Client.UpdateTreeWrapColumns(context.Background(), connect.NewRequest(req))

	// Assert
	if err != nil || resp.Msg.GetSuccess() == nil {
		t.Fatalf("UpdateTreeWrapColumns = (%v, %v), want a success", resp, err)
	}
	if len(h.Verbs.treeWrapWorkspaces) != 1 || h.Verbs.treeWrapWorkspaces[0] != "ws-2" {
		t.Fatalf("verb was asked of %v, want ws-2 alone", h.Verbs.treeWrapWorkspaces)
	}
}

func TestUpdateTreeWrapColumnsErrors(t *testing.T) {
	t.Run("a ref the registry lacks answers unknown_workspace and changes nothing", func(t *testing.T) {
		h := newHarness(t)
		req := treeWrapSetRequest(40)
		req.Workspace = &workspacev1.WorkspaceRef{Id: "ws-gone", Dir: "/tmp/ws-gone"}

		resp, err := h.Client.UpdateTreeWrapColumns(context.Background(), connect.NewRequest(req))

		if err != nil || resp.Msg.GetError().GetUnknownWorkspace() == nil || len(h.Verbs.treeWrapAsks) != 0 {
			t.Fatalf("= (%v, %v), verb saw %v; want unknown_workspace and no ask", resp, err, h.Verbs.treeWrapAsks)
		}
	})
	t.Run("a request naming no action is invalid", func(t *testing.T) {
		h := newHarness(t)

		_, err := h.Client.UpdateTreeWrapColumns(context.Background(), connect.NewRequest(&agentreplv1.UpdateTreeWrapColumnsRequest{Workspace: ref()}))

		if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Verbs.treeWrapAsks) != 0 {
			t.Fatalf("err = %v, want invalid_argument and no ask", err)
		}
	})
	t.Run("a width outside the range answers invalid_columns with the range", func(t *testing.T) {
		h := newHarness(t)
		h.Verbs.treeWrapErr = &wsm.TreeWrapRangeError{Requested: 5}

		resp, err := h.Client.UpdateTreeWrapColumns(context.Background(), connect.NewRequest(treeWrapSetRequest(5)))

		invalid := resp.Msg.GetError().GetInvalidColumns()
		if err != nil || invalid == nil || invalid.GetRequested() != 5 || invalid.GetMinimum() != wsm.MinTreeWrapColumns || invalid.GetMaximum() != wsm.MaxTreeWrapColumns {
			t.Fatalf("= (%v, %v), want invalid_columns carrying 5 and the range", resp, err)
		}
	})
	t.Run("a verb failure is an internal error, logged", func(t *testing.T) {
		h := newHarness(t)
		h.Verbs.treeWrapErr = errors.New("disk full")

		_, err := h.Client.UpdateTreeWrapColumns(context.Background(), connect.NewRequest(treeWrapSetRequest(40)))

		if connect.CodeOf(err) != connect.CodeInternal {
			t.Fatalf("err = %v, want internal", err)
		}
	})
}
