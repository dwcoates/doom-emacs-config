package viewbind

import (
	"errors"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"agentrepl/logging/logsite"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

func TestResolve(t *testing.T) {
	tests := []struct {
		name      string
		registry  Registry
		idLookup  dlog.WorkspaceIDLookup
		wantDir   string
		wantCause string
	}{
		{name: "a registered directory resolves to its own sink",
			registry: func(ids.WorkspaceID) (string, error) { return "/tmp/ws-lead", nil }, wantDir: "/tmp/ws-lead"},
		{name: "a directory since removed resolves to the central sink",
			registry: func(ids.WorkspaceID) (string, error) { return "/tmp/ws-gone", nil },
			idLookup: func(string) (string, error) { return "", dlog.ErrWorkspaceDirGone }, wantDir: "/tmp/ws-gone"},
		{name: "no registry is the cause",
			wantCause: "has no registry"},
		{name: "a registry refusal is the cause",
			registry:  func(ids.WorkspaceID) (string, error) { return "", errors.New("no such workspace") },
			wantCause: "no such workspace"},
		{name: "a sink that cannot be opened is the cause",
			registry:  func(ids.WorkspaceID) (string, error) { return "/tmp/ws-broken", nil },
			idLookup:  func(string) (string, error) { return "", errors.New("store unreadable") },
			wantCause: "store unreadable"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			surfaces := dlog.NewTestSurfaces()
			if tt.idLookup != nil {
				surfaces.BindWorkspaceIDs(tt.idLookup)
			}

			// Act
			dir, log, err := Resolve(surfaces, tt.registry, "ws-1")

			// Assert
			if tt.wantCause != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantCause) {
					t.Fatalf("err = %v, want a cause naming %q", err, tt.wantCause)
				}
				if dir != "" || log != nil {
					t.Fatalf("dir = %q, log = %v, want neither on a cause", dir, log)
				}
				return
			}
			if err != nil {
				t.Fatalf("Resolve: %v", err)
			}
			if dir != tt.wantDir {
				t.Fatalf("dir = %q, want %q", dir, tt.wantDir)
			}
			log.Info("test.resolved", "resolved", nil)
			recs := surfaces.Records()
			if got := recs[len(recs)-1].Context["workspace_id"]; got != "ws-1" {
				t.Fatalf("resolved logger's workspace_id = %v, want ws-1", got)
			}
		})
	}
}

func TestViolationRecord(t *testing.T) {
	// Arrange
	surfaces := dlog.NewTestSurfaces()
	v := Violation{
		Operation: "daemon.view.unbound_workspace",
		Message:   logsite.Msg("a view record arrived for a workspace whose directory was never bound"),
		Invariant: "view resolver frame for a workspace with no bound directory",
	}

	// Act
	v.Record(surfaces, "ws-1", errors.New("no such workspace"))

	// Assert
	recs := surfaces.Records()
	if len(recs) != 1 {
		t.Fatalf("records = %d, want 1", len(recs))
	}
	rec := recs[0]
	if rec.Level != dlog.LevelError || rec.Operation != v.Operation {
		t.Fatalf("record = %+v, want an ERROR %s", rec, v.Operation)
	}
	want := dlog.Context{
		"workspace_id":        "ws-1",
		"invariant_violation": v.Invariant,
		"remediation":         "call SetWorkspaceDir at registration",
		"cause":               "no such workspace",
	}
	for k, w := range want {
		if rec.Context[k] != w {
			t.Fatalf("context[%s] = %v, want %v (record %+v)", k, rec.Context[k], w, rec)
		}
	}
	source, _ := rec.Context["source"].([]string)
	if len(source) == 0 || source[0] != "agent-repld/internal/resolve/viewbind.TestViolationRecord" {
		t.Fatalf("source = %v, want the stack from Record's caller outward", rec.Context["source"])
	}
}

func TestViolationRecordNamesEachFunctionOnce(t *testing.T) {
	// Arrange
	surfaces := dlog.NewTestSurfaces()
	v := Violation{
		Operation: "daemon.view.unbound_workspace",
		Message:   logsite.Msg("a view record arrived for a workspace whose directory was never bound"),
		Invariant: "view resolver frame for a workspace with no bound directory",
	}

	// Act
	func() { v.Record(surfaces, "ws-1", errors.New("no such workspace")) }()

	// Assert
	source, _ := surfaces.Records()[0].Context["source"].([]string)
	if len(source) < 2 || source[0] != "agent-repld/internal/resolve/viewbind.TestViolationRecordNamesEachFunctionOnce" ||
		source[1] == source[0] {
		t.Fatalf("source = %v, want the enclosing test named once for its closure", source)
	}
}

// TestEveryViewResolverSharesTheUnboundShape pins that each per-workspace view
// resolver resolves an unbound workspace and records its violation through
// this package, never through a hand-rolled copy that could drift from it.
func TestEveryViewResolverSharesTheUnboundShape(t *testing.T) {
	for _, view := range []string{"footer", "topbar"} {
		t.Run(view, func(t *testing.T) {
			// Arrange
			src, err := os.ReadFile(filepath.Join("..", view, "resolver.go"))
			if err != nil {
				t.Fatalf("read the %s resolver: %v", view, err)
			}
			text := string(src)

			// Act
			resolves := strings.Contains(text, "viewbind.Resolve(")
			records := strings.Contains(text, "viewbind.Violation{")
			handRolled := strings.Contains(text, `"call SetWorkspaceDir at registration"`)

			// Assert
			if !resolves || !records || handRolled {
				t.Fatalf("%s resolver: viewbind.Resolve=%v viewbind.Violation=%v hand-rolled record=%v; want both through viewbind and none hand-rolled",
					view, resolves, records, handRolled)
			}
		})
	}
}
