package chessboardrpc

import (
	"bytes"
	"context"
	"net/http"
	"strings"
	"time"

	"connectrpc.com/connect"

	chessboardv1 "agentrepl/proto/chessboard/v1"

	"agent-repld/internal/dlog"
)

// ServeHTTP serves the widget bundle: BundleRoute, a build stamp, and one of
// the bundle's files, each read from the service. A stamp or name the service
// does not serve is 404, which a page re-reading its board's current URLs
// never asks for; a service that cannot be reached is 502.
func (b *Boards) ServeHTTP(w http.ResponseWriter, r *http.Request) {
	rest := r.URL.Path[len(BundleRoute):]
	stamp, name, _ := strings.Cut(rest, "/")
	began := time.Now()
	ctx, cancel := context.WithTimeout(r.Context(), BundleBound)
	defer cancel()
	resp, err := b.deps.RPC.ReadBundleFile(ctx, connect.NewRequest(&chessboardv1.ReadBundleFileRequest{WidgetStamp: stamp, FileName: name}))
	if err != nil {
		b.deps.Log.Error(opBundle, "the chess board service did not answer a bundle file read", dlog.Context{
			"path": r.URL.Path, "cause": err.Error(), "code": connect.CodeOf(err).String(), "bound": BundleBound.String()})
		http.Error(w, "the chess board service is unreachable", http.StatusBadGateway)
		return
	}
	switch result := resp.Msg.GetResult().(type) {
	case *chessboardv1.ReadBundleFileResponse_Success:
		b.deps.Log.Debug(opBundle, "served a chess widget bundle file", dlog.Context{"path": r.URL.Path, "took_ms": time.Since(began).Milliseconds()})
		w.Header().Set("Cache-Control", "no-cache")
		http.ServeContent(w, r, name, time.Time{}, bytes.NewReader(result.Success.GetContent()))
	case *chessboardv1.ReadBundleFileResponse_Error:
		// The service recorded why it did not serve the file.
		b.deps.Log.Info(opBundle, "refused a chess widget bundle request", dlog.Context{"path": r.URL.Path})
		http.NotFound(w, r)
	default:
		b.deps.Log.Error(opBundle, "the chess board service answered a bundle file read with neither a file nor a refusal", dlog.Context{"path": r.URL.Path})
		http.Error(w, "the chess board service gave no answer", http.StatusBadGateway)
	}
}
