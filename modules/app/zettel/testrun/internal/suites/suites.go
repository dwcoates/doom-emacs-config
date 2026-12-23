// Package suites turns each roster suite into the units the scheduler runs.
//
// EVERY UNIT IS PINNED TO ONE CORE by its own command line, because the
// scheduler's whole model is "one unit, one slot, one core":
//
//   - every Go program in every unit -- the toolchain, every test binary and
//     every system a test spawns -- runs with GOMAXPROCS=2, and the go command
//     with GOFLAGS -p=1 (one package built or tested at a time); Go test units
//     add -parallel=1. Left at its default, every one of the dozens of Go
//     processes a full run keeps alive sized itself to the WHOLE machine, and
//     their idle scheduler threads spinning against each other doubled the
//     run's total CPU. ONE P was measured too, and rejected: it serialized
//     every goroutine of the daemon, store and sidecar the e2e worlds run,
//     and e2e waits missed their bounds in every full run (3 of 3) and in an
//     e2e-only run; at two, 0 of 4. Two also keeps real parallelism in the
//     systems under test, which a single P would hide from them;
//   - vitest runs with --maxWorkers=1;
//   - Emacs is single-threaded.
//
// The one exception is a Script suite the roster gives a width (Slots): its
// unit holds that many slots, is told the number in ZETTEL_UNIT_SLOTS,
// and caps itself to exactly that many cores.
//
// The parallelism lives in the scheduler, which can see every suite at once,
// never inside a suite, which can only see itself.
//
// EVERY GO BUILD IS TRIMMED (GOFLAGS -trimpath). Without it the go command
// keys each compiled package on its absolute directory, so every worktree's
// runs cached their own copy of every package of the repository, and the
// shared build cache reached 172GB across ~100 worktrees (2026-10-24). With
// it, every worktree shares one cache entry per package. A test finds its
// files from its working directory, which is its package's directory, never
// from a compiled-in source path, which -trimpath removes.
package suites

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"

	"zettel/testrun/internal/run"
	"zettel/testrun/roster"
)

// Layout is where everything is.
type Layout struct {
	// Repo is the repository root.
	Repo string
	// Module is modules/app/zettel.
	Module string
	// Work is this run's scratch directory: prebuilt binaries, coverage data.
	Work string
	// Self is the testrun binary, for the units it runs itself.
	Self string
	// Coverage adds expensive coverage instrumentation and report units.
	Coverage bool
	// DebugInfo links every test binary and program with its DWARF debug
	// information, which the run otherwise drops (gobuild.LinkFlags).
	DebugInfo bool
	// IgnoredList is the file naming what git ignores in the checkout
	// (testenv.WriteIgnored), handed to the tests of a suite that reads
	// sources alone (roster.Reuse.SourcesOnly).
	IgnoredList string
}

// Split is a splittable suite piece before the planner chunks it.
type Split struct {
	Group string
	Suite string
	Items []string
	Deps  []string
	// OverheadCap bounds history's per-process estimate when the suite can
	// prove a tighter startup bound. Zero leaves the measured value unbounded.
	OverheadCap float64
	// Chunk builds the spec of one chunk from its items. The chunk's unit,
	// width included, is the scheduler's (sched.Chunkable), so Chunk never
	// sets it.
	Chunk func(id string, items []string) run.Spec
	// Named builds a chunk that runs only the NAMED tests within its items,
	// for a run that asks for single tests (package selection); nil where a
	// suite's items are its finest tests (a harness's groups). What a name is
	// belongs to the suite: a Go test path (TestFoo/a_case, one per chunk), a
	// vitest full-name prefix, an ERT test symbol. NAMES are keyed by the item
	// that defines them; an item with no entry runs whole. Chunk is Named with
	// no names.
	Named func(id string, items []string, names map[string][]string) run.Spec
	// ScopesNamesPerItem says Named runs each item's names against that item
	// alone, so one chunk may hold a named item beside another named or whole
	// one (ERT's driver). Where it is false (vitest's one -t pattern, Go's one
	// -test.run path) every named item is a split of its own.
	ScopesNamesPerItem bool
	// ItemNames are the names a selection narrowed each item to (Named's
	// NAMES), nil when every item runs whole. Chunk already runs them.
	ItemNames map[string][]string
	// Slots is every chunk's width; zero is one slot.
	Slots int
	// Package and Tags are a Go package split's package, relative to its
	// module, and the build tags it runs under; Package is "" for every other
	// split.
	Package, Tags string
}

// Units is everything one suite contributes.
type Units struct {
	Atomic []run.Spec
	Splits []Split
	// Programs are the shared programs (roster.Programs) the suite's units
	// run; the run builds each once (ProgramUnits).
	Programs []string
	// GoBuilds are a Go suite's module builds, already placed in Atomic over
	// the packages Atomic and Splits run (Finish).
	GoBuilds []GoBuild
	// GoVets are a Go suite's module vets, already placed in Atomic over the
	// packages whose check units Atomic holds (Finish).
	GoVets []GoVet
}

// Build turns one suite into units.
func Build(l Layout, s roster.Suite) (Units, error) {
	switch s.Kind {
	case roster.Script:
		return scriptUnits(l, s)
	case roster.SplitScript:
		return splitScriptUnits(l, s)
	case roster.ERT:
		return ertUnits(l, s)
	case roster.GoModule:
		return goModuleUnits(l, s)
	case roster.Vitest:
		return vitestUnits(l, s)
	case roster.E2E:
		return e2eUnits(l, s)
	}
	panic(fmt.Sprintf("suites: suite %q has unknown kind %d", s.Name, s.Kind))
}

// UnitSlotsEnv tells a Script unit how many core slots it holds, which is
// how many cores it may use.
const UnitSlotsEnv = "ZETTEL_UNIT_SLOTS"

// PinnedEnv is the environment every unit adds to its own: the pins the
// package comment promises, plus the GOFLAGS the caller already had.
func PinnedEnv() []string {
	return []string{GoFlagsEnv(), "GOMAXPROCS=2"}
}

// GoFlagsEnv is the GOFLAGS binding every go command a unit runs carries: the
// caller's own flags, then extra, then the pins the package comment promises.
// A unit that needs flags of its own passes them here rather than setting
// GOFLAGS itself, which would drop the pins.
func GoFlagsEnv(extra ...string) string {
	return goFlagsEnv(1, extra...)
}

func goFlagsEnv(packages int, extra ...string) string {
	parts := append([]string{os.Getenv("GOFLAGS")}, extra...)
	parts = append(parts, fmt.Sprintf("-p=%d", packages), "-trimpath")
	return "GOFLAGS=" + strings.Join(strings.Fields(strings.Join(parts, " ")), " ")
}

// WidePinnedEnv is PinnedEnv for a go command holding slots slots: it builds
// slots packages at a time, each of its processes held to the GOMAXPROCS
// every unit's are. MEASURED 2026-11-10 on the daemon's 166 packages: -p=2
// averaged 1.5 cores (74 CPU-seconds in 48s), within two slots; -p=4 with
// GOMAXPROCS=4 averaged 2.6 under a full run, past them.
func WidePinnedEnv(slots int) []string {
	return []string{goFlagsEnv(slots), "GOMAXPROCS=2"}
}

func spec(id, suite, dir string, argv []string, env ...string) run.Spec {
	s := run.Spec{Argv: argv, Dir: dir, Env: append(PinnedEnv(), env...)}
	s.ID, s.Suite = id, suite
	return s
}

// resolve is a roster path: relative to the module, or to the repository when
// it starts with "/".
func (l Layout) resolve(p string) string {
	return roster.Resolve(l.Repo, l.Module, p)
}

func scriptUnits(l Layout, s roster.Suite) (Units, error) {
	path, err := executableScriptPath(l, s)
	if err != nil {
		return Units{}, err
	}
	if s.Slots < 0 {
		return Units{}, fmt.Errorf("suites: %s has a negative width %d", s.Name, s.Slots)
	}
	if s.NpmDeps != "" {
		if err := ensureNpmDeps(l.Module, filepath.Join(l.Module, s.NpmDeps)); err != nil {
			return Units{}, err
		}
	}
	u := spec(s.Name, s.Name, filepath.Dir(path), append([]string{path}, s.Args...))
	u.Slots = s.Slots
	u.Env = append(u.Env, fmt.Sprintf("%s=%d", UnitSlotsEnv, u.Width()))
	return Units{Atomic: []run.Spec{u}}, nil
}

func executableScriptPath(l Layout, s roster.Suite) (string, error) {
	path := l.resolve(s.Path)
	info, err := os.Stat(path)
	if err != nil {
		return "", fmt.Errorf("suites: %s's runner %s: %w", s.Name, path, err)
	}
	if info.Mode()&0o111 == 0 {
		return "", fmt.Errorf("suites: %s's runner %s is not executable", s.Name, path)
	}
	return path, nil
}

// under answers path relative to dir, refusing a path that is not inside it:
// every file a lister reports must belong to the package it listed.
func under(dir, path string) (string, error) {
	rel, err := filepath.Rel(dir, path)
	if err != nil || rel == ".." || strings.HasPrefix(rel, "../") {
		return "", fmt.Errorf("suites: %s is not under %s", path, dir)
	}
	return rel, nil
}

// FlatNames is every name BYITEM holds for ITEMS, in ITEMS' order: the one
// name list of a chunk whose suite runs a single pattern
// (Split.ScopesNamesPerItem false).
func FlatNames(items []string, byItem map[string][]string) []string {
	var out []string
	for _, item := range items {
		out = append(out, byItem[item]...)
	}
	return out
}
