package daemonrules

import (
	"go/parser"
	"go/token"
	"path/filepath"
	"sort"
	"strconv"
	"strings"
	"testing"
	"zettel/daemon/reposcans/internal/repofiles"

	"zettel/daemon/reposcans/internal/sourcescan"
)

// watcherProtos are the only proto packages the Watcher service may link:
// its own (proto/AGENTS.md, "An auxiliary service's protos are its own, and
// import no core package").
var watcherProtos = map[string]bool{
	"zettel/proto/watcher/v1":                  true,
	"zettel/proto/watcher/v1/watcherv1connect": true,
}

// TestTheWatcherServiceLinksNoCoreProto walks the import closure of
// cmd/zettel-watcher through the daemon module's own packages and fails
// on any proto package but the Watcher's: a core proto change must never
// make the service rebuild (services/AGENTS.md, "An auxiliary service is
// isolated from the daemon").
func TestTheWatcherServiceLinksNoCoreProto(t *testing.T) {
	// Arrange
	root := sourcescan.DaemonRoot(t)
	const module = "zettel/"
	queue := []string{"cmd/zettel-watcher"}
	seen := map[string]bool{queue[0]: true}
	core := map[string][]string{}
	fset := token.NewFileSet()

	// Act
	for len(queue) > 0 {
		dir := queue[0]
		queue = queue[1:]
		names, err := repofiles.Glob(filepath.Join(root, dir, "*.go"))
		if err != nil {
			t.Fatal(err)
		}
		for _, name := range names {
			if strings.HasSuffix(name, "_test.go") {
				continue
			}
			file, err := parser.ParseFile(fset, name, nil, parser.ImportsOnly)
			if err != nil {
				t.Fatalf("parse %s: %v", name, err)
			}
			for _, spec := range file.Imports {
				path, err := strconv.Unquote(spec.Path.Value)
				if err != nil {
					t.Fatal(err)
				}
				switch {
				case strings.HasPrefix(path, "zettel/proto/") && !watcherProtos[path]:
					core[path] = append(core[path], dir)
				case strings.HasPrefix(path, module):
					if rel := strings.TrimPrefix(path, module); !seen[rel] {
						seen[rel] = true
						queue = append(queue, rel)
					}
				}
			}
		}
	}

	// Assert
	if len(seen) < 2 {
		t.Fatalf("the walk reached %d package, want the service's closure", len(seen))
	}
	paths := make([]string, 0, len(core))
	for p := range core {
		paths = append(paths, p)
	}
	sort.Strings(paths)
	for _, p := range paths {
		t.Errorf("the Watcher service links the core proto %s, through %v", p, core[p])
	}
}
