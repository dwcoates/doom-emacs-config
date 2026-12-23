package stateroot_test

import (
	"strings"
	"testing"

	"zettel/daemon/internal/stateroot"

	"zettel/logging/zettelhome"
)

func TestRootPrecedence(t *testing.T) {
	t.Setenv("ZETTEL_HOME", "/z")
	t.Setenv("ZETTEL_STATE_DIR", "")
	tests := []struct {
		name     string
		override string
		fromEnv  string
		want     string
	}{
		{name: "override wins", override: "/a/flag", fromEnv: "/b/env", want: "/a/flag"},
		{name: "environment when no override", fromEnv: "/b/env", want: "/b/env"},
		{name: "default when neither", want: "/z/state"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange, Act.
			got, err := stateroot.Root(tc.override, tc.fromEnv)

			// Assert.
			if err != nil {
				t.Fatalf("Root() error = %v", err)
			}
			if got.Dir() != tc.want {
				t.Fatalf("Dir() = %q, want %q", got.Dir(), tc.want)
			}
		})
	}
}

func TestRootCleansAndAbsolutizes(t *testing.T) {
	// Arrange, Act.
	got, err := stateroot.Root("/a/b/../c/", "")

	// Assert.
	if err != nil {
		t.Fatalf("Root() error = %v", err)
	}
	if got.Dir() != "/a/c" {
		t.Fatalf("Dir() = %q, want %q", got.Dir(), "/a/c")
	}
}

func TestLayoutPaths(t *testing.T) {
	// Arrange.
	l, err := stateroot.Root("/state", "")
	if err != nil {
		t.Fatalf("Root() error = %v", err)
	}
	tests := []struct {
		name string
		got  string
		want string
	}{
		{name: "daemon addr", got: l.DaemonAddr(), want: "/state/daemon.addr"},
		{name: "database", got: l.DB(), want: "/state/wsm.db"},
		{name: "the Watcher's database", got: l.WatcherDB(), want: "/state/watcher.db"},
		{name: "logs dir", got: l.LogsDir(), want: "/state/logs"},
		{name: "run log", got: l.RunLog(), want: "/state/logs/daemon.run.log"},
		{name: "sock dir", got: l.SockDir(), want: "/state/sock"},
		{name: "shim dir", got: l.ShimDir(), want: "/state/shim"},
		{name: "shim socket", got: l.ShimSocket("abcdef0123456789"), want: "/state/sock/abcdef0123456789.sock"},
		{name: "vendor holder dir", got: l.VendorHolderDir(), want: "/state/vh"},
		{name: "intent dir", got: l.IntentDir(), want: "/state/intent"},
		{name: "intent manifest", got: l.IntentManifest(), want: "/state/intent/manifest.json"},
		{name: "held prompt dir", got: l.HeldPromptDir(), want: "/state/held-prompts"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act, Assert.
			if tc.got != tc.want {
				t.Fatalf("got %q, want %q", tc.got, tc.want)
			}
		})
	}
}

func TestCheckSocketPathBudget(t *testing.T) {
	// The longest path under a root is "<root>/sock/<26 characters>".
	macHome, err := zettelhome.From(func(string) string { return "" }, "darwin", "/Users/"+strings.Repeat("u", 23))
	if err != nil {
		t.Fatal(err)
	}
	const longest = 103 - len("/sock/") - 26
	tests := []struct {
		name    string
		rootLen int
		fits    bool
	}{
		{name: "a short root fits", rootLen: len("/state"), fits: true},
		{name: "the longest root whose shim sockets fit", rootLen: longest, fits: true},
		{name: "one byte more overflows", rootLen: longest + 1},
		{name: "the macOS default of a user with a 23 character name fits", rootLen: len(macHome.State()), fits: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			l, err := stateroot.Root("/"+strings.Repeat("d", tc.rootLen-1), "")
			if err != nil {
				t.Fatalf("Root() error = %v", err)
			}

			// Act.
			got := l.CheckSocketPathBudget()

			// Assert.
			if (got == nil) != tc.fits {
				t.Fatalf("CheckSocketPathBudget() = %v, want fits = %v", got, tc.fits)
			}
		})
	}
}

func TestDirs(t *testing.T) {
	// Arrange.
	l, err := stateroot.Root("/state", "")
	if err != nil {
		t.Fatalf("Root() error = %v", err)
	}
	want := []string{"/state", "/state/logs", "/state/sock", "/state/intent"}

	// Act.
	got := l.Dirs()

	// Assert.
	if len(got) != len(want) {
		t.Fatalf("Dirs() = %v, want %v", got, want)
	}
	for i := range want {
		if got[i] != want[i] {
			t.Fatalf("Dirs()[%d] = %q, want %q", i, got[i], want[i])
		}
	}
}
