package server

import (
	"context"

	"connectrpc.com/connect"

	zettelv1 "zettel/proto/zettel/v1"
)

// ReportDesktopBannerClicked relays a banner's click, the one call the
// launcher (Zettel.app) makes on the daemon
// (endpoint_report_desktop_banner_clicked.proto): every held banner is let go
// and Emacs is told to select the token's workspace.
func (s *server) ReportDesktopBannerClicked(
	ctx context.Context,
	req *connect.Request[zettelv1.ReportDesktopBannerClickedRequest],
) (*connect.Response[zettelv1.ReportDesktopBannerClickedResponse], error) {
	const rpc = "ReportDesktopBannerClicked"
	ref := req.Msg.GetClick().GetWorkspace()
	if err := validateWorkspaceRef("click.workspace", ref); err != nil {
		return nil, err
	}
	resp := &zettelv1.ReportDesktopBannerClickedResponse{}
	subject, refused, done := s.resolveRegisteredNaming(ctx, rpc, resp, ref, nil)
	if done {
		return answer(resp, refused)
	}
	s.deps.Banners.Clicked(subject.Record.ID)
	resp.Result = &zettelv1.ReportDesktopBannerClickedResponse_Success{Success: &zettelv1.ReportDesktopBannerClickedSuccess{}}
	return connect.NewResponse(resp), nil
}
