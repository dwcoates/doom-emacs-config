package zettelhome

import (
	"encoding/json"
	"os"
	"path/filepath"
	"testing"
)

type contract struct {
	HomeEnv  string            `json:"home_env"`
	StateEnv string            `json:"state_env"`
	StateDir string            `json:"state_dir"`
	Defaults map[string]string `json:"defaults"`
	Cases    []struct {
		Name        string `json:"name"`
		Platform    string `json:"platform"`
		Env         string `json:"env"`
		UserHome    string `json:"user_home"`
		Home        string `json:"home"`
		LabelSuffix string `json:"label_suffix"`
		App         string `json:"app"`
		MetricsPort int    `json:"metrics_port"`
		Refused     bool   `json:"refused"`
	} `json:"cases"`
}

func readContract(t *testing.T) contract {
	t.Helper()
	raw, err := os.ReadFile("../../../../proto/vocab/home.json")
	if err != nil {
		t.Fatal(err)
	}
	var c contract
	if err := json.Unmarshal(raw, &c); err != nil {
		t.Fatal(err)
	}
	return c
}

func env(vars map[string]string) func(string) string {
	return func(name string) string { return vars[name] }
}

func TestResolverHoldsTheSharedContract(t *testing.T) {
	c := readContract(t)
	if Env != c.HomeEnv || StateEnv != c.StateEnv || stateDir != c.StateDir {
		t.Fatalf("names = %q %q %q, the contract's are %q %q %q", Env, StateEnv, stateDir, c.HomeEnv, c.StateEnv, c.StateDir)
	}
	for _, tt := range c.Cases {
		t.Run(tt.Name, func(t *testing.T) {
			h, err := From(env(map[string]string{Env: tt.Env}), tt.Platform, tt.UserHome)

			if tt.Refused {
				if err == nil {
					t.Fatalf("resolved %q, want a refusal", h.Dir())
				}
				return
			}
			if err != nil {
				t.Fatal(err)
			}
			if h.App("/Applications/E.app") != tt.App || h.MetricsPort() != tt.MetricsPort {
				t.Fatalf("app = %q port %d, want %q port %d", h.App("/Applications/E.app"), h.MetricsPort(), tt.App, tt.MetricsPort)
			}
			if h.Dir() != tt.Home || h.LabelSuffix() != tt.LabelSuffix {
				t.Fatalf("home = %q suffix %q, want %q suffix %q", h.Dir(), h.LabelSuffix(), tt.Home, tt.LabelSuffix)
			}
			if want := filepath.Join(tt.Home, c.StateDir); h.State() != want {
				t.Fatalf("state = %q, want %q", h.State(), want)
			}
		})
	}
}

func TestStateDirectoryOverride(t *testing.T) {
	tests := []struct {
		name, state, want string
		refused           bool
	}{
		{name: "an absolute one is taken", state: "/var/z/", want: "/var/z"},
		{name: "a relative one is refused", state: "z", refused: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			h, err := From(env(map[string]string{StateEnv: tt.state}), "linux", "/home/ada")

			if (err != nil) != tt.refused {
				t.Fatalf("err = %v, want refused %v", err, tt.refused)
			}
			if h.State() != tt.want {
				t.Fatalf("state = %q, want %q", h.State(), tt.want)
			}
		})
	}
}

func TestPathsStandUnderTheHome(t *testing.T) {
	h, err := From(env(map[string]string{Env: "/z"}), "linux", "")
	if err != nil {
		t.Fatal(err)
	}
	for want, got := range map[string]string{
		"/z/bin": h.Bin(), "/z/log": h.Log(), "/z/run": h.Run(), "/z/sock/store.sock": h.Socket("store.sock"),
		"/z/store": h.Store(), "/z/metrics": h.Metrics(), "/z/profiles": h.Profiles(), "/z/library": h.Library(), "/z/sock/a.sock": h.Expand("{zettel}/sock/a.sock"), "/z/state": h.Expand("{state}"), "/z/tests/runs": h.Path("tests", "runs"),
	} {
		t.Run(want, func(t *testing.T) {
			if got != want {
				t.Fatalf("path = %q, want %q", got, want)
			}
		})
	}
}

func TestResolveReadsThisProcess(t *testing.T) {
	t.Setenv(Env, "/z")
	t.Setenv(StateEnv, "")

	h, err := Resolve()

	if err != nil || h.Dir() != "/z" {
		t.Fatalf("Resolve = %q, %v, want /z", h.Dir(), err)
	}
}

func TestAt(t *testing.T) {
	t.Run("stands where it is told", func(t *testing.T) {
		h := At("/z/")

		if h.Dir() != "/z" || h.State() != "/z/state" {
			t.Fatalf("At = %q, state %q", h.Dir(), h.State())
		}
	})
	t.Run("a relative directory panics", func(t *testing.T) {
		defer func() {
			if recover() == nil {
				t.Fatal("At took a relative directory")
			}
		}()

		At("z")
	})
}
