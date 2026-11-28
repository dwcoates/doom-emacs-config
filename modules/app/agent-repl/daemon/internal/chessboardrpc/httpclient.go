package chessboardrpc

import (
	"net/http"

	"golang.org/x/net/http2"
)

// httpClient is the h2c transport as the http.Client the Connect client
// takes.
func httpClient(t *http2.Transport) *http.Client { return &http.Client{Transport: t} }
