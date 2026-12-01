package harness

import (
	"os"
	"slices"
	"testing"

	"agent-repld/integration/fakegit"
)

func TestTheResourcesSocketIsASiblingOfTheStateRoot(t *testing.T) {
	// Act
	got := ResourcesSocketFor("/tmp/w/state")

	// Assert
	if want := "/tmp/w/resources-state/resources.sock"; got != want {
		t.Fatalf("ResourcesSocketFor = %q, want %q", got, want)
	}
}

func TestTwoStateRootsUnderOneParentGetTwoResourcesSockets(t *testing.T) {
	// Act
	first, second := ResourcesSocketFor("/tmp/f/s1"), ResourcesSocketFor("/tmp/f/s2")

	// Assert
	if first == second {
		t.Fatalf("both roots got the Resource Manager socket %s; want one each", first)
	}
}

func TestTheResourceManagersEnvironment(t *testing.T) {
	d := &Daemon{StateDir: "/tmp/w/state", LockDir: "/tmp/w/locks", Git: &GitWorld{StateFile: "/tmp/w/git.json"}}
	extra := []string{"AGENT_REPL_WORKTREE_REAP_EVERY=200ms", "HOME=/from/the/test"}
	env := resourcesEnv(d, "/tmp/w/home", "/tmp/w/bin", extra)
	tests := []struct {
		name   string
		assert func(t *testing.T)
	}{
		{name: "it runs over the daemon's state root", assert: func(t *testing.T) {
			if !slices.Contains(env, "AGENT_REPL_STATE_DIR=/tmp/w/state") {
				t.Fatalf("env %v names no state root", env)
			}
		}},
		{name: "its build report and sweep locks go to the daemons' lock directory", assert: func(t *testing.T) {
			if !slices.Contains(env, "AGENT_REPL_LOCK_DIR=/tmp/w/locks") {
				t.Fatalf("env %v names no lock directory", env)
			}
		}},
		{name: "its scripted git reads the daemon's fixture", assert: func(t *testing.T) {
			if !slices.Contains(env, fakegit.EnvStateFile+"=/tmp/w/git.json") {
				t.Fatalf("env %v names no git fixture", env)
			}
		}},
		{name: "the scripted git is first on its PATH", assert: func(t *testing.T) {
			if !slices.Contains(env, "PATH=/tmp/w/bin"+string(os.PathListSeparator)+os.Getenv("PATH")) {
				t.Fatalf("env %v puts the scripted git first on no PATH", env)
			}
		}},
		{name: "the test's knobs reach the service", assert: func(t *testing.T) {
			if !slices.Contains(env, "AGENT_REPL_WORKTREE_REAP_EVERY=200ms") {
				t.Fatalf("env %v carries no knob of the test's", env)
			}
		}},
		{name: "a test's knob comes after every default it overrides", assert: func(t *testing.T) {
			if slices.Index(env, "HOME=/from/the/test") < slices.Index(env, "HOME=/tmp/w/home") {
				t.Fatalf("env %v puts the test's HOME before the default", env)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, tt.assert)
	}
}
