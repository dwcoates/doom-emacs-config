package harness

import (
	"testing"

	"zettel/internal/externalbrowser"
)

func TestHostNeutralSlackEnvClearsTheSlackTeams(t *testing.T) {
	if !envHas(HostNeutralSlackEnv(), externalbrowser.EnvSlackTeams+"=") {
		t.Fatalf("HostNeutralSlackEnv() = %v, want %s stated empty", HostNeutralSlackEnv(), externalbrowser.EnvSlackTeams)
	}
}
