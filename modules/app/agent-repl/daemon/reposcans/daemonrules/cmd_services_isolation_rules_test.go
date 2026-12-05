package daemonrules

import (
	"context"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"sort"
	"strings"
	"testing"
	"time"

	"agent-repld/reposcans/internal/sourcescan"
)

// coreProtoPackages are the proto packages every auxiliary service stays
// out of (proto/AGENTS.md, "An auxiliary service's protos are its own, and
// import no core package"): a change to one of them must never rebuild,
// retest or redeploy a service, and the deploy stamp of a service is its Go
// closure.
var coreProtoPackages = []string{
	"conversation/v1", "frontend/v1", "agentrepl/v1", "shim/v1",
	"state/v1", "workspace/v1", "repoconfig/v1", "testrun/v1",
}

const coreProtoImportRoot = "agentrepl/proto/"

// daemonCommands are the daemon's own commands under cmd, which are no
// services: the daemon's, and the state probe the merge queue's handover gate
// runs, which is the daemon's own state store (wsm/handoverprobe.go).
var daemonCommands = []string{"agent-repld", "agent-repl-wsm-probe"}

// closureLister answers the import paths in the Go closure of the command in
// dir (`go list -deps`).
type closureLister func(dir string) ([]string, error)

// serviceCommands enumerates every command under root/cmd except the daemon's,
// so a new service is covered without being registered anywhere.
func serviceCommands(root string) ([]string, error) {
	entries, err := os.ReadDir(filepath.Join(root, "cmd"))
	if err != nil {
		return nil, err
	}
	var cmds []string
	for _, e := range entries {
		if e.IsDir() && !slices.Contains(daemonCommands, e.Name()) {
			cmds = append(cmds, e.Name())
		}
	}
	sort.Strings(cmds)
	return cmds, nil
}

// serviceClosureViolations answers every core proto package in the closure of
// each service command, as "<command> imports <package>".
func serviceClosureViolations(root string, list closureLister) ([]string, error) {
	cmds, err := serviceCommands(root)
	if err != nil {
		return nil, err
	}
	if len(cmds) == 0 {
		return nil, fmt.Errorf("no service command under %s/cmd: the gate would pass vacuously", root)
	}
	var violations []string
	for _, cmd := range cmds {
		deps, err := list("./cmd/" + cmd)
		if err != nil {
			return nil, fmt.Errorf("list the closure of %s: %w", cmd, err)
		}
		for _, dep := range deps {
			for _, core := range coreProtoPackages {
				if dep == coreProtoImportRoot+core || strings.HasPrefix(dep, coreProtoImportRoot+core+"/") {
					violations = append(violations, fmt.Sprintf("%s imports %s", cmd, dep))
				}
			}
		}
	}
	return violations, nil
}

// goListDeps lists a command's closure with the Go toolchain, in the daemon
// module root. The bound is the listing's measured time (45ms warm,
// 2026-11-27) with generous headroom for a cold build cache.
func goListDeps(root string) closureLister {
	return func(dir string) ([]string, error) {
		ctx, cancel := context.WithTimeout(context.Background(), 30*time.Second)
		defer cancel()
		cmd := exec.CommandContext(ctx, "go", "list", "-deps", "-f", "{{.ImportPath}}", dir)
		cmd.Dir = root
		out, err := cmd.Output()
		if err != nil {
			return nil, fmt.Errorf("go list -deps %s: %w", dir, err)
		}
		return strings.Fields(string(out)), nil
	}
}

// TestNoServiceImportsACoreProtoPackage is the gate: no service command under
// cmd (every command but the daemon's) has a core proto package in its Go
// closure.
func TestNoServiceImportsACoreProtoPackage(t *testing.T) {
	// Arrange
	root := sourcescan.DaemonRoot(t)

	// Act
	violations, err := serviceClosureViolations(root, goListDeps(root))

	// Assert
	if err != nil {
		t.Fatalf("scan the service commands: %v", err)
	}
	if len(violations) > 0 {
		t.Fatalf("a service's closure reaches a core proto package, so a core proto change would rebuild and redeploy it (translate in the daemon instead, see proto/AGENTS.md):\n%s", strings.Join(violations, "\n"))
	}
}

// TestServiceIsolationGateWatchedToFailAndPass drives the gate over a fixture
// command tree and closure answers, so the gate is seen failing on a core
// package, passing without one, covering a service nobody registered, and
// refusing to pass vacuously.
func TestServiceIsolationGateWatchedToFailAndPass(t *testing.T) {
	mkRoot := func(t *testing.T, cmds ...string) string {
		root := t.TempDir()
		for _, c := range cmds {
			if err := os.MkdirAll(filepath.Join(root, "cmd", c), 0o755); err != nil {
				t.Fatal(err)
			}
		}
		return root
	}
	closures := func(m map[string][]string) closureLister {
		return func(dir string) ([]string, error) { return m[dir], nil }
	}
	tests := []struct {
		name    string
		cmds    []string
		deps    map[string][]string
		want    []string
		wantErr bool
	}{
		{
			name: "a closure with only the service's own proto passes",
			cmds: []string{"agent-repld", "svc"},
			deps: map[string][]string{"./cmd/svc": {"agentrepl/proto/persistentwifi/v1", "net/http"}},
		},
		{
			name: "the daemon's own command is not scanned",
			cmds: []string{"agent-repld", "svc"},
			deps: map[string][]string{"./cmd/agent-repld": {"agentrepl/proto/agentrepl/v1"}, "./cmd/svc": {"net/http"}},
		},
		{
			name: "the daemon's state probe is not scanned",
			cmds: []string{"agent-repld", "agent-repl-wsm-probe", "svc"},
			deps: map[string][]string{"./cmd/agent-repl-wsm-probe": {"agentrepl/proto/conversation/v1"}, "./cmd/svc": {"net/http"}},
		},
		{
			name: "a core package in the closure fails",
			cmds: []string{"agent-repld", "svc"},
			deps: map[string][]string{"./cmd/svc": {"agentrepl/proto/agentrepl/v1", "net/http"}},
			want: []string{"svc imports agentrepl/proto/agentrepl/v1"},
		},
		{
			name: "a connect subpackage of a core package fails",
			cmds: []string{"svc"},
			deps: map[string][]string{"./cmd/svc": {"agentrepl/proto/shim/v1/shimv1connect"}},
			want: []string{"svc imports agentrepl/proto/shim/v1/shimv1connect"},
		},
		{
			name: "a service nobody registered is covered",
			cmds: []string{"agent-repld", "old", "brand-new"},
			deps: map[string][]string{"./cmd/brand-new": {"agentrepl/proto/testrun/v1"}},
			want: []string{"brand-new imports agentrepl/proto/testrun/v1"},
		},
		{
			name:    "no service command is an error, never a pass",
			cmds:    []string{"agent-repld"},
			wantErr: true,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			root := mkRoot(t, tt.cmds...)

			// Act
			got, err := serviceClosureViolations(root, closures(tt.deps))

			// Assert
			if (err != nil) != tt.wantErr {
				t.Fatalf("error = %v, want error %v", err, tt.wantErr)
			}
			if strings.Join(got, "|") != strings.Join(tt.want, "|") {
				t.Fatalf("violations = %v, want %v", got, tt.want)
			}
		})
	}
}
