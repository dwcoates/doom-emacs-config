// Package zlog is learn's one logging helper: learn's records are written
// by the shared record writer (agentrepl/logging/recordlog) under the
// runtime "learn".
package zlog

import (
	"io"
	"time"

	sharedlogging "agentrepl/logging"
	"agentrepl/logging/recordlog"
)

// Runtime is the name every learn record carries in its `runtime` field.
const Runtime = "learn"

// Context is a record's structured fields.
type Context = recordlog.Context

// Logger writes learn's records.
type Logger = recordlog.Logger

// New builds learn's Logger (recordlog.New under Runtime).
func New(sink, terminal io.Writer, window *sharedlogging.Window, clock func() time.Time) *Logger {
	return recordlog.New(Runtime, sink, terminal, window, clock)
}
