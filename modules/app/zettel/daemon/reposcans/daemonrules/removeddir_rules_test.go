package daemonrules

import (
	"os"
	"path/filepath"
	"strings"
	"testing"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// internalResolveViewbindDir is the package the footer's and the topbar's
// resolvers resolve an unbound workspace's log sink through.
const internalResolveViewbindDir = "internal/resolve/viewbind"

// TestARemovedDirectoryIsRoutedThroughWorkspaceUnlessGoneAlone holds each
// resolver that resolves a workspace's log sink to the shared helper for a
// removed directory, with no hand-rolled branch on it beside the helper.
func TestARemovedDirectoryIsRoutedThroughWorkspaceUnlessGoneAlone(t *testing.T) {
	cases := []struct{ dir, file string }{
		// THE FEED'S SINK IS RESOLVED AS THE WORKSPACE IS PRIMED (prime.go).
		{internalResolveFeedDir, "prime.go"},
		// THE FOOTER'S AND THE TOPBAR'S UNBOUND WORKSPACES ARE RESOLVED BY viewbind.
		{internalResolveViewbindDir, "viewbind.go"},
	}
	for _, tc := range cases {
		t.Run(tc.dir, func(t *testing.T) {
			// Arrange
			b, err := os.ReadFile(filepath.Join(sourcescan.DaemonRoot(t), tc.dir, tc.file))
			if err != nil {
				t.Fatal(err)
			}
			src := string(b)

			// Act, Assert: the shared helper is taken, and no hand-rolled branch on
			// the removed directory stands beside it.
			if !strings.Contains(src, "dlog.WorkspaceUnlessGone(") || strings.Contains(src, "dlog.ErrWorkspaceDirGone") {
				t.Fatalf("%s does not route a removed directory through dlog.WorkspaceUnlessGone alone", tc.file)
			}
		})
	}
}

// TestEveryViewResolverSharesTheUnboundShape pins that each per-workspace view
// resolver resolves an unbound workspace and records its violation through
// internal/resolve/viewbind, never through a hand-rolled copy that could
// drift from it.
func TestEveryViewResolverSharesTheUnboundShape(t *testing.T) {
	for _, dir := range []string{internalResolveFooterDir, internalResolveTopbarDir} {
		t.Run(dir, func(t *testing.T) {
			// Arrange
			b, err := os.ReadFile(filepath.Join(sourcescan.DaemonRoot(t), dir, "resolver.go"))
			if err != nil {
				t.Fatal(err)
			}
			src := string(b)

			// Act
			resolves := strings.Contains(src, "viewbind.Resolve(")
			records := strings.Contains(src, "viewbind.Violation{")
			handRolled := strings.Contains(src, `"call SetWorkspaceDir at registration"`) || strings.Contains(src, "dlog.WorkspaceUnlessGone(")

			// Assert
			if !resolves || !records || handRolled {
				t.Fatalf("%s resolver: viewbind.Resolve=%v viewbind.Violation=%v hand-rolled=%v; want both through viewbind and none hand-rolled", dir, resolves, records, handRolled)
			}
		})
	}
}
