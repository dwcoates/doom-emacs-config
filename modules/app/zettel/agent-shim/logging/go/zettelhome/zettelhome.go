// Package zettelhome resolves the one directory Zettel keeps everything it installs
// or stores in, and names every path beneath it.
//
// proto/vocab/home.json is the contract every runtime's resolver is asserted
// against. Nothing else in Go joins a path under the home by hand
// (daemon/reposcans). It lives in the logging module because that is the one
// module every Go program of Zettel already shares.
package zettelhome

import (
	"crypto/sha256"
	"encoding/binary"
	"encoding/hex"
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"strings"
)

// Env names the home directory, overriding the platform's default.
const Env = "ZETTEL_HOME"

// StateEnv names the state directory, overriding the home's own.
const StateEnv = "ZETTEL_STATE_DIR"

// stateDir is the state directory's name under the home.
const stateDir = "state"

// defaults is each platform's home, under the user's home directory.
var defaults = map[string]string{
	"darwin": "Library/Application Support/Zettel",
	"linux":  ".local/share/zettel",
}

// Home is one resolved home. Construct it with Resolve and pass it down.
type Home struct {
	dir       string
	isDefault bool
	state     string
}

// At is the home standing at DIR, whatever the environment says: a test's.
func At(dir string) Home {
	if !filepath.IsAbs(dir) {
		panic("zettelhome: At(" + dir + ") is not an absolute path")
	}
	return Home{dir: filepath.Clean(dir), state: filepath.Join(dir, stateDir)}
}

// Resolve answers this process's home, from its environment.
func Resolve() (Home, error) { return ResolveWith(os.Getenv) }

// ResolveWith is Resolve reading the environment through getenv.
func ResolveWith(getenv func(string) string) (Home, error) {
	userHome, err := os.UserHomeDir()
	if err != nil {
		// A named home needs no user home, so only the default reports it.
		userHome = ""
	}
	return From(getenv, runtime.GOOS, userHome)
}

// From answers the home on PLATFORM of a user whose home directory is
// userHome, with getenv reading the environment.
func From(getenv func(string) string, platform, userHome string) (Home, error) {
	var h Home
	under, known := defaults[platform]
	if known && filepath.IsAbs(userHome) {
		h = Home{dir: filepath.Join(userHome, under), isDefault: true}
	}
	if named := getenv(Env); named != "" {
		if !filepath.IsAbs(named) {
			return Home{}, fmt.Errorf("zettelhome: %s is %q, which is not an absolute path", Env, named)
		}
		named = filepath.Clean(named)
		h = Home{dir: named, isDefault: named == h.dir}
	}
	if h.dir == "" {
		if !known {
			return Home{}, fmt.Errorf("zettelhome: Zettel has no default home on %s; set %s", platform, Env)
		}
		return Home{}, fmt.Errorf("zettelhome: the user's home directory %q is no absolute path to put Zettel's under; set HOME or %s", userHome, Env)
	}
	h.state = filepath.Join(h.dir, stateDir)
	if named := getenv(StateEnv); named != "" {
		if !filepath.IsAbs(named) {
			return Home{}, fmt.Errorf("zettelhome: %s is %q, which is not an absolute path", StateEnv, named)
		}
		h.state = filepath.Clean(named)
	}
	return h, nil
}

// Dir is the home itself.
func (h Home) Dir() string { return h.dir }

// State is the daemon's state directory.
func (h Home) State() string { return h.state }

// Bin holds the binaries the service manager runs.
func (h Home) Bin() string { return filepath.Join(h.dir, "bin") }

// Log holds the services' own logs.
func (h Home) Log() string { return filepath.Join(h.dir, "log") }

// Run holds the kernel locks and the build reports.
func (h Home) Run() string { return filepath.Join(h.dir, "run") }

// Socket is the service socket NAME, such as "store.sock".
func (h Home) Socket(name string) string { return filepath.Join(h.dir, "sock", name) }

// Store holds the shim store's database.
func (h Home) Store() string { return filepath.Join(h.dir, "store") }

// Metrics is the runtime metrics' root.
func (h Home) Metrics() string { return filepath.Join(h.dir, "metrics") }

// Profiles is the profiling sessions' root.
func (h Home) Profiles() string { return filepath.Join(h.dir, "profiles") }

// Expand answers PATH with the requirements manifests' placeholders replaced:
// {zettel} is the home and {state} the state directory (bin/requirements.sh
// expand_placeholders).
func (h Home) Expand(path string) string {
	return strings.NewReplacer("{zettel}", h.dir, "{state}", h.state).Replace(path)
}

// Library holds the user's own documents: the learn threads and graph and the
// saved settings. It may be a symbolic link to where the user keeps them.
func (h Home) Library() string { return filepath.Join(h.dir, "library") }

// Path joins elem beneath the home, for what only one program keeps there.
func (h Home) Path(elem ...string) string {
	return filepath.Join(append([]string{h.dir}, elem...)...)
}

// LabelSuffix keeps this install's service labels apart from another's on the
// same machine: empty for the default home, else a dot and eight hex digits
// of the home's hash.
func (h Home) LabelSuffix() string {
	if h.isDefault {
		return ""
	}
	return "." + h.hash()[:8]
}

// hash is the hex SHA-256 of the home, which names an install that is not the
// default one.
func (h Home) hash() string {
	sum := sha256.Sum256([]byte(h.dir))
	return hex.EncodeToString(sum[:])
}

// App is where the app the requirements manifests name PATH stands: PATH
// itself for the default home, else in the home's own Applications folder, so
// an install in another home never replaces the first one's apps.
func (h Home) App(path string) string {
	if h.isDefault {
		return path
	}
	return filepath.Join(h.dir, "Applications", filepath.Base(path))
}

// MetricsPort is the loopback port this install's metrics store listens on.
func (h Home) MetricsPort() int {
	if h.isDefault {
		return 8428
	}
	sum := sha256.Sum256([]byte(h.dir))
	return 20000 + int(binary.BigEndian.Uint16(sum[:2]))%10000
}
