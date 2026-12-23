package server

import (
	"context"

	"connectrpc.com/connect"

	conversationv1 "zettel/proto/conversation/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
)

// SlashCommandCatalogs answers a workspace's standing slash-command catalog,
// reporting false when no session of the workspace has stated one.
// Implemented by commandcatalog.Catalogs, which the session watchers feed.
type SlashCommandCatalogs interface {
	Catalog(ws ids.WorkspaceID) (*conversationv1.SessionCommandCatalog, bool)
}

// ListSlashCommands answers the workspace's standing slash-command catalog
// for the composer's completion. An unstated catalog is an ANSWER, never an
// error: a workspace whose session has not read its runtime yet is ordinary.
func (s *server) ListSlashCommands(
	ctx context.Context,
	req *connect.Request[zettelv1.ListSlashCommandsRequest],
) (*connect.Response[zettelv1.ListSlashCommandsResponse], error) {
	const rpc = "ListSlashCommands"
	resp := &zettelv1.ListSlashCommandsResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	catalog, stated := s.deps.SlashCommands.Catalog(subject.Record.ID)
	if !stated {
		subject.Log.Debug("daemon.server.list_slash_commands", "answered that no catalog has been stated", dlog.Context{
			"branch": "unstated",
		})
		resp.Result = &zettelv1.ListSlashCommandsResponse_Success{Success: &zettelv1.ListSlashCommandsSuccess{
			Catalog: &zettelv1.ListSlashCommandsSuccess_Unstated{Unstated: &zettelv1.ListSlashCommandsUnstated{}},
		}}
		return connect.NewResponse(resp), nil
	}
	subject.Log.Debug("daemon.server.list_slash_commands", "answered the standing catalog", dlog.Context{
		"branch":   "stated",
		"commands": len(catalog.GetCommands()),
	})
	resp.Result = &zettelv1.ListSlashCommandsResponse_Success{Success: &zettelv1.ListSlashCommandsSuccess{
		Catalog: &zettelv1.ListSlashCommandsSuccess_Stated{Stated: &zettelv1.ListSlashCommandsStated{Catalog: catalog}},
	}}
	return connect.NewResponse(resp), nil
}
