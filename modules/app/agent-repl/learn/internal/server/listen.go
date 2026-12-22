package server

import (
	"net"
	"time"

	"agentrepl/learn/internal/zlog"
	"agentrepl/logging/singletonsocket"
)

// probeTimeout bounds the dial that decides whether an existing socket has a
// live learn behind it.
const probeTimeout = 2 * time.Second

// Listen binds learn's singleton socket, logging the outcome
// (singletonsocket.ListenRecorded): learn is a singleton and the socket is
// its token, so a live listener is never stolen and a stale one is
// reclaimed.
func Listen(path string, log *zlog.Logger) (net.Listener, error) {
	return singletonsocket.ListenRecorded(path, probeTimeout, log)
}
