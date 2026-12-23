package daemonrules

import (
	"testing"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// TestEveryOneQueueDeployingMergeReadSharesDeployingMergeIn pins the one home
// of the one-queue deploying merge query: every read of it goes through
// deployingMergeIn, so the roster's one-snapshot read and the other readers
// cannot drift apart.
func TestEveryOneQueueDeployingMergeReadSharesDeployingMergeIn(t *testing.T) {
	// Arrange
	const query = "deployingMergeQuery+` WHERE repo_key = ?`"

	// Act
	sites := sourcescan.Sites(t, "internal/wsm", query)

	// Assert
	if len(sites) != 1 || sites[0] != "deployingmerges.go" {
		t.Fatalf("the one-queue deploying merge query is spelled in %v, want only deployingMergeIn in deployingmerges.go", sites)
	}
}
