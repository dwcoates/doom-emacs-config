package harness

import (
	"slices"
	"strings"
	"testing"
)

func TestAServiceOnSocketsEnvironment(t *testing.T) {
	// Arrange
	host := []string{"GIT_DIR=/elsewhere", "KEPT=1", "HOME=/from/the/host"}
	extra := []string{"AGENT_REPL_STATE_DIR=/tmp/w/state", "HOME=/from/the/service"}

	// Act
	env := serviceOnSocketEnv(host, extra)

	tests := []struct {
		name   string
		assert func(t *testing.T)
	}{
		{name: "a repository selector the test process inherited is scrubbed", assert: func(t *testing.T) {
			for _, kv := range env {
				if strings.HasPrefix(kv, "GIT_DIR=") {
					t.Fatalf("env %v keeps GIT_DIR", env)
				}
			}
		}},
		{name: "an ordinary variable of the host is kept", assert: func(t *testing.T) {
			if !slices.Contains(env, "KEPT=1") {
				t.Fatalf("env %v dropped an ordinary variable", env)
			}
		}},
		{name: "the service's own variables reach it", assert: func(t *testing.T) {
			if !slices.Contains(env, "AGENT_REPL_STATE_DIR=/tmp/w/state") {
				t.Fatalf("env %v carries none of the service's variables", env)
			}
		}},
		{name: "a service's variable comes after the host's it overrides", assert: func(t *testing.T) {
			if slices.Index(env, "HOME=/from/the/service") < slices.Index(env, "HOME=/from/the/host") {
				t.Fatalf("env %v puts the service's HOME before the host's", env)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, tt.assert)
	}
}
