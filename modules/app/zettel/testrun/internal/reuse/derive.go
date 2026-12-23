package reuse

import (
	"fmt"
	"io/fs"
	"path"
	"path/filepath"
	"slices"
	"sort"
	"strings"

	"zettel/testrun/internal/gobuild"
	"zettel/testrun/internal/suites"
	"zettel/testrun/roster"
)

// Derive cuts suite s, whose units the run built as u, into its reuse units,
// each with its input set. With check, every unit the roster names (Reuse's
// Units and Never) must be one of them: a roster naming a unit the suite does
// not have has drifted from the tree. A narrowed run (Targeted) passes no
// check, since it holds only some of the suite's units.
//
// A suite that is never reused is one unit, owning every spec, keyed on
// nothing.
func Derive(d Deps, s roster.Suite, u suites.Units, check bool) (SuiteUnits, error) {
	if s.Reuse == nil {
		return SuiteUnits{Suite: s, Units: []Unit{wholeSuite(s, u, nil, s.NeverReused)}}, nil
	}
	env, err := SuiteInputs(d, s)
	if err != nil {
		return SuiteUnits{}, fmt.Errorf("reuse: derive %s's inputs: %w", s.Name, err)
	}
	su := SuiteUnits{Suite: s}
	switch s.Kind {
	case roster.Script, roster.SplitScript, roster.E2E:
		su.Units = []Unit{wholeSuite(s, u, env, "")}
	case roster.GoModule:
		su.Units, su.Infra, err = deriveGo(d, s, u)
	case roster.Vitest:
		su.Units, su.Infra, err = deriveVitest(d, s, u, env)
	case roster.ERT:
		su.Units, su.Infra, err = deriveERT(d, s, u)
	default:
		return SuiteUnits{}, fmt.Errorf("reuse: %s is a kind of suite this runner cannot cut into units", s.Name)
	}
	if err != nil {
		return SuiteUnits{}, err
	}
	if check {
		if err := checkDeclaredUnits(s, su.Units); err != nil {
			return SuiteUnits{}, err
		}
	}
	if s.Reuse.SourcesOnly {
		for _, unit := range su.Units {
			if unit.Set == nil {
				continue
			}
			if err := unit.Set.Refuse(d.Ignored); err != nil {
				return SuiteUnits{}, fmt.Errorf("reuse: %s's unit %s: %w", s.Name, unit.Name, err)
			}
		}
	}
	// The envelope holds every unit's inputs too, so an infra unit (a build
	// that bundles what the units import) reads whatever they do.
	for _, unit := range su.Units {
		if unit.Set != nil {
			env.AddAll(unit.Set)
		}
	}
	su.Envelope = env
	return su, nil
}

// wholeSuite is the one unit of a suite reused whole: every spec of u, keyed
// on set (nil for a never-reused suite).
func wholeSuite(s roster.Suite, u suites.Units, set *InputSet, never string) Unit {
	unit := Unit{Suite: s.Name, Set: set, Desc: Describe(s), Never: never}
	for _, a := range u.Atomic {
		unit.Specs = append(unit.Specs, a.ID)
	}
	for _, sp := range u.Splits {
		unit.Specs = append(unit.Specs, sp.Group)
	}
	return unit
}

// checkDeclaredUnits refuses a Reuse naming a unit the suite does not have.
func checkDeclaredUnits(s roster.Suite, units []Unit) error {
	have := map[string]bool{}
	for _, u := range units {
		have[u.Name] = true
		for _, m := range u.Members {
			have[m] = true
		}
	}
	var stale []string
	for _, m := range []map[string]bool{keysOf(s.Reuse.Units), keysOf(s.Reuse.Never)} {
		for name := range m {
			if !have[name] {
				stale = append(stale, name)
			}
		}
	}
	if len(stale) > 0 {
		sort.Strings(stale)
		return fmt.Errorf("reuse: %s's Reuse names %s, which is no unit of the suite (testrun/roster)", s.Name, strings.Join(stale, ", "))
	}
	return nil
}

func keysOf[V any](m map[string]V) map[string]bool {
	out := map[string]bool{}
	for k := range m {
		out[k] = true
	}
	return out
}

// unitBuilder gathers a suite's units by name, in first-seen order.
type unitBuilder struct {
	suite roster.Suite
	order []string
	units map[string]*Unit
	infra []string
}

func newUnitBuilder(s roster.Suite) *unitBuilder {
	return &unitBuilder{suite: s, units: map[string]*Unit{}}
}

// own gives spec id to the unit named name.
func (b *unitBuilder) own(name, id string) *Unit {
	u, ok := b.units[name]
	if !ok {
		u = &Unit{Suite: b.suite.Name, Name: name, Never: b.suite.Reuse.Never[name]}
		b.units[name] = u
		b.order = append(b.order, name)
	}
	u.Specs = append(u.Specs, id)
	return u
}

// list is the units, in first-seen order.
func (b *unitBuilder) list() []Unit {
	out := make([]Unit, 0, len(b.order))
	for _, n := range b.order {
		out = append(out, *b.units[n])
	}
	return out
}

// unitDesc spells a unit's roster facts: the suite's entry parts that decide
// how the unit is built and run, and what it declares.
func unitDesc(s roster.Suite, name string, extra ...string) string {
	r := s.Reuse
	return strings.Join(append([]string{
		fmt.Sprintf("suite=%q kind=%d path=%q unit=%q inputs=%q generated=%q own=%q entry=%s",
			s.Name, s.Kind, s.Path, name, r.Inputs, r.Generated, r.Units[name], suiteFacts(s)),
	}, extra...), " ")
}

// suiteFacts is S's whole roster entry, its maps in key order: every fact of
// its own suite a unit's key holds, since the roster package is no part of
// the runner graph (runnerPackages).
func suiteFacts(s roster.Suite) string {
	r := s.Reuse
	s.Reuse = nil
	facts := fmt.Sprintf("%#v", s)
	if r != nil {
		facts += fmt.Sprintf(" reuse=%#v", *r)
	}
	return facts
}

// batchDesc is unitDesc for a batched unit, with its members and what the
// roster declares each reads, so a member joining or leaving the batch, or a
// declaration changing, moves its key.
func batchDesc(s roster.Suite, name string, members []string, extra ...string) string {
	own := make([]string, 0, len(members))
	for _, m := range members {
		own = append(own, fmt.Sprintf("%s=%q", m, s.Reuse.Units[m]))
	}
	return unitDesc(s, name, append([]string{fmt.Sprintf("members=%q member_own=%q", members, own)}, extra...)...)
}

// unitSet is a unit's input set beneath its derived graph: what the suite
// declares every unit reads, what it declares this one reads, and the
// runner's own code, which decides how every unit is built, split and run.
func unitSet(d Deps, s roster.Suite, name string, runner []GoPackage) (*InputSet, error) {
	return batchSet(d, s, name, nil, runner)
}

// placeGo places a Go listing in a set: AddGoPackages, or AddGoCompiled for a
// unit that only links or starts what the listing builds.
type placeGo func(set *InputSet, repo string, pkgs []GoPackage) error

// batchSet is unitSet for a batched unit: what the roster declares the unit
// reads and what it declares each of its MEMBERS reads, since a batch reads
// every member's inputs in its one confinement.
func batchSet(d Deps, s roster.Suite, name string, members []string, runner []GoPackage) (*InputSet, error) {
	set, err := declaredSet(d, s, name, members)
	if err != nil {
		return nil, err
	}
	if err := AddGoPackages(set, d.Repo, runner); err != nil {
		return nil, err
	}
	return set, nil
}

// declaredSet is what the roster declares the unit, and each of its members,
// reads.
func declaredSet(d Deps, s roster.Suite, name string, members []string) (*InputSet, error) {
	set := NewInputSet()
	if err := addDeclared(d, set, s.Reuse); err != nil {
		return nil, fmt.Errorf("reuse: %s: %w", s.Name, err)
	}
	for _, n := range append([]string{name}, members...) {
		if err := addInputs(d, set, s.Reuse.Units[n]); err != nil {
			return nil, fmt.Errorf("reuse: %s's unit %s: %w", s.Name, n, err)
		}
	}
	return set, nil
}

// rosterPackage is the roster's import path, which runnerPackages leaves out.
const rosterPackage = "zettel/testrun/roster"

// runnerPackages is the runner's own build graph, but for the roster.
//
// THE ROSTER KEYS A UNIT ONLY THROUGH ITS OWN SUITE'S ENTRY (suiteFacts in
// unitDesc). Until 2026-11-15 the roster package was part of every unit's
// key, so editing one suite's Reuse declaration moved all 968 units' keys and
// the next run reran everything.
func runnerPackages(d Deps) ([]GoPackage, error) {
	pkgs, err := d.GoList(roster.Resolve(d.Repo, d.Module, "testrun"), "", false, ".")
	if err != nil {
		return nil, err
	}
	out := make([]GoPackage, 0, len(pkgs))
	for _, p := range pkgs {
		if p.ImportPath != rosterPackage {
			out = append(out, p)
		}
	}
	return out, nil
}

// GO MODULES. A package's unit is its split and its checks (the compiled
// check of a package whose test files hold no test, its prebuild), named by
// its path and, under a tagged pass, its tags: "internal/foo",
// "integration[integration]". Its inputs are every package its test binary
// links, by the Go tool's own listing (`go list -deps -test`), and the
// programs its tests start, and its vet check reads its verdict from the
// pass's vet; the integration pass (Suite.IntegrationTags) only runs what it
// links and starts, so it takes the files those builds compile rather than
// their package directories (AddGoCompiled); a package without test files is a unit of its vet check alone,
// over the package's own graph. The module builds and vets are infra; a
// VetTags vet is a unit over the whole module's listing.

// goGroupUnit is the unit name of a Go package's chunk group
// ("<suite>:<rel>[<tags>]"), its package and its tags.
func goGroupUnit(suite, group string) (name, rel, tags string, err error) {
	name, ok := strings.CutPrefix(group, suite+":")
	if !ok || name == "" {
		return "", "", "", fmt.Errorf("reuse: %q is no package group of %s", group, suite)
	}
	rel = name
	if i := strings.LastIndex(name, "["); i >= 0 && strings.HasSuffix(name, "]") {
		rel, tags = name[:i], name[i+1:len(name)-1]
	}
	return name, rel, tags, nil
}

func deriveGo(d Deps, s roster.Suite, u suites.Units) ([]Unit, []string, error) {
	dir := roster.Resolve(d.Repo, d.Module, s.Path)
	modulePath, err := gobuild.ModulePath(dir)
	if err != nil {
		return nil, nil, fmt.Errorf("reuse: %s: %w", s.Name, err)
	}
	runner, err := runnerPackages(d)
	if err != nil {
		return nil, nil, err
	}
	b := newUnitBuilder(s)
	// tested is whether the package has test files: its split or its
	// compiled check says so. A package only its vet check names has none.
	type pkg struct {
		rel, tags string
		tested    bool
	}
	pkgs := map[string]pkg{}
	vets := map[string]string{}
	for _, sp := range u.Splits {
		name, _, _, err := goGroupUnit(s.Name, sp.Group)
		if err != nil {
			return nil, nil, err
		}
		if sp.Package == "" {
			panic(fmt.Sprintf("reuse: %s's Go split %s names no package", s.Name, sp.Group))
		}
		// THE SPLIT NAMES ITS OWN PACKAGE: a selection narrowed to a subtest
		// path groups it as "<package group>/<test path>", which no parse of
		// the group can tell from a package path.
		b.own(name, sp.Group)
		pkgs[name] = pkg{sp.Package, sp.Tags, true}
	}
	moduleVets := map[string]bool{}
	for _, v := range u.GoVets {
		moduleVets[v.ID] = true
	}
	for _, a := range u.Atomic {
		id := a.ID
		switch {
		case id == suites.ModuleBuildID(s.Name, "") || strings.HasPrefix(id, s.Name+":build["):
			b.infra = append(b.infra, id)
		case moduleVets[id]:
			// A module pass's vet serves its packages' check units, as its
			// build serves their test units.
			b.infra = append(b.infra, id)
		case strings.HasSuffix(id, ":vet") && id != s.Name+":vet":
			// A package's vet check is its own unit's: the package's test
			// binary graph is everything vet reads to analyze it.
			name, rel, tags, err := goGroupUnit(s.Name, strings.TrimSuffix(id, ":vet"))
			if err != nil {
				return nil, nil, err
			}
			b.own(name, id)
			if _, named := pkgs[name]; !named {
				pkgs[name] = pkg{rel, tags, false}
			}
		case id == s.Name+":vet":
			b.own("vet", id)
			vets["vet"] = ""
		case strings.HasPrefix(id, s.Name+":vet["):
			tag := strings.TrimSuffix(strings.TrimPrefix(id, s.Name+":vet["), "]")
			b.own("vet["+tag+"]", id)
			vets["vet["+tag+"]"] = tag
		case id == s.Name+":coverage":
			b.own("coverage", id).Never = "a coverage report is rebuilt by every coverage run, which reuses nothing"
		case strings.HasSuffix(id, ":compiled") || strings.HasSuffix(id, ":prebuild"):
			group := id[:strings.LastIndex(id, ":")]
			name, rel, tags, err := goGroupUnit(s.Name, group)
			if err != nil {
				return nil, nil, err
			}
			b.own(name, id)
			pkgs[name] = pkg{rel, tags, true}
		default:
			return nil, nil, fmt.Errorf("reuse: %s's unit %s is no package's, vet's or build's", s.Name, id)
		}
	}
	listings := map[string]map[string]GoPackage{}
	listed := map[string][]GoPackage{}
	listing := func(tags string) (map[string]GoPackage, error) {
		if m, ok := listings[tags]; ok {
			return m, nil
		}
		pkgs, err := d.GoList(dir, tags, true, "./...")
		if err != nil {
			return nil, fmt.Errorf("reuse: list %s's packages: %w", s.Name, err)
		}
		m := map[string]GoPackage{}
		for _, p := range pkgs {
			m[p.ImportPath] = p
		}
		listings[tags], listed[tags] = m, pkgs
		return m, nil
	}
	modRel, inside, err := relInside(d.Repo, dir)
	if err != nil {
		return nil, nil, err
	}
	if !inside {
		return nil, nil, fmt.Errorf("reuse: %s's module %s is outside the checkout", s.Name, dir)
	}
	for _, name := range b.order {
		unit := b.units[name]
		if unit.Never != "" {
			continue
		}
		// THE INTEGRATION PASS only links its test binary and starts its
		// programs, so it takes what those builds compile: a test file or a
		// page of prose beside a dependency changes neither.
		tag, isVet := vets[name]
		place := placeGo(AddGoPackages)
		if !isVet && s.IntegrationTags != "" && pkgs[name].tags == s.IntegrationTags {
			place = AddGoCompiled
		}
		set, err := declaredSet(d, s, name, nil)
		if err != nil {
			return nil, nil, err
		}
		if err := place(set, d.Repo, runner); err != nil {
			return nil, nil, err
		}
		if isVet {
			if _, err := listing(tag); err != nil {
				return nil, nil, err
			}
			if err := AddPatternWalk(set, d.Repo, modRel); err != nil {
				return nil, nil, err
			}
			if err := AddGoPackages(set, d.Repo, listed[tag]); err != nil {
				return nil, nil, err
			}
			unit.Set, unit.Desc = set, unitDesc(s, name, fmt.Sprintf("vet=%q", tag))
			continue
		}
		p := pkgs[name]
		byPath, err := listing(p.tags)
		if err != nil {
			return nil, nil, err
		}
		// A package without test files is only vetted: vet reads the package
		// and what it imports. A tested one's listing must hold its binary.
		main := gobuild.ImportPath(modulePath, p.rel)
		if p.tested {
			main += ".test"
		}
		if err := addTestBinary(d, set, byPath, main, place); err != nil {
			return nil, nil, fmt.Errorf("reuse: %s tests %s: %w", s.Name, name, err)
		}
		if err := addProgramGraphs(d, set, s, s.Programs[p.rel], place); err != nil {
			return nil, nil, err
		}
		if p.tested {
			if err := addTestedDir(d, set, byPath, main); err != nil {
				return nil, nil, fmt.Errorf("reuse: %s tests %s: %w", s.Name, name, err)
			}
		}
		unit.Set = set
		unit.Desc = unitDesc(s, name, fmt.Sprintf("tags=%q parallel=%#v programs=%q", p.tags, s.TestParallel[p.rel], s.Programs[p.rel]))
	}
	return b.list(), b.infra, nil
}

// addTestBinary places main, a test binary ("<import path>.test") or an
// untested package ("<import path>"), and every package it depends on, by the
// listing byPath.
func addTestBinary(d Deps, set *InputSet, byPath map[string]GoPackage, main string, place placeGo) error {
	m, ok := byPath[main]
	if !ok {
		return fmt.Errorf("the listing holds no test binary %s", main)
	}
	pkgs := []GoPackage{m}
	for _, dep := range m.Deps {
		p, ok := byPath[dep]
		if !ok {
			return fmt.Errorf("%s links %s, which the listing does not hold", main, dep)
		}
		pkgs = append(pkgs, p)
	}
	return place(set, d.Repo, pkgs)
}

// addTestedDir places what the test binary main reads of its own package's
// directory and no build lists: the listing of the directory, which is the
// binary's working directory (getcwd fails inside a sandbox that refuses it),
// and its testdata tree, which `go test` gives the package by convention.
func addTestedDir(d Deps, set *InputSet, byPath map[string]GoPackage, main string) error {
	rel, inside, err := relInside(d.Repo, byPath[main].Dir)
	if err != nil {
		return err
	}
	if !inside {
		return fmt.Errorf("the tested package of %s is outside the checkout", main)
	}
	if err := set.AddDir(rel); err != nil {
		return err
	}
	return addTestdataDir(set, d.Repo, rel)
}

// addProgramGraphs places the build graph of each shared program names: a
// unit that starts a program reads what the program is built from.
func addProgramGraphs(d Deps, set *InputSet, s roster.Suite, names []string, place placeGo) error {
	sorted := append([]string(nil), names...)
	sort.Strings(sorted)
	for _, n := range sorted {
		p, ok := roster.LookupProgram(n)
		if !ok {
			return fmt.Errorf("reuse: %s runs the program %q, which the roster does not declare", s.Name, n)
		}
		pkgs, err := d.GoList(roster.Resolve(d.Repo, d.Module, p.Module), "", false, p.Package)
		if err != nil {
			return err
		}
		if err := place(set, d.Repo, pkgs); err != nil {
			return err
		}
	}
	return nil
}

// memberBase is a batch member's input set before its own graph: what every
// member of its batch reads (common) and what the roster declares the member
// reads.
func memberBase(d Deps, s roster.Suite, member string, common *InputSet) (*InputSet, error) {
	own := NewInputSet()
	own.AddAll(common)
	if err := addInputs(d, own, s.Reuse.Units[member]); err != nil {
		return nil, fmt.Errorf("reuse: %s's file %s: %w", s.Name, member, err)
	}
	return own, nil
}

// memberDesc is unitDesc for one member of a batch: never its batch's name,
// its batch-mates or the suite's batch size (roster.Suite.Batch), so moving
// a file between batches, or resizing the suite's batches, leaves its key as
// it was.
func memberDesc(s roster.Suite, member string, extra ...string) string {
	s.Batch = nil
	return unitDesc(s, "file:"+member, extra...)
}

// addVitestGraph adds to set the import closure of roots, the directory of
// every file in it (a resolver lists a file's directory to find it), and
// every tree a file of the closure walks through `new URL(...,
// import.meta.url)` (ImportGraph.ReadTrees), answering set. suite, batch and
// members name the failure.
func addVitestGraph(graph *ImportGraph, set *InputSet, roots []string, suite, batch string, members []string) (*InputSet, error) {
	if err := addImportGraph(graph, set, roots); err != nil {
		return nil, fmt.Errorf("reuse: %s's batch %s (%s): %w", suite, batch, strings.Join(members, ", "), err)
	}
	return set, nil
}

// addImportGraph adds to set the import closure of roots, the directory of
// every file in it, and every tree a file of the closure walks.
func addImportGraph(graph *ImportGraph, set *InputSet, roots []string) error {
	files, err := graph.Closure(roots)
	if err != nil {
		return err
	}
	for _, f := range files {
		if err := set.AddFile(f); err != nil {
			return err
		}
		if err := set.AddDir(path.Dir(f)); err != nil {
			return err
		}
	}
	trees, err := graph.ReadTrees(files)
	if err != nil {
		return err
	}
	for _, t := range trees {
		if err := set.AddTree(t); err != nil {
			return err
		}
	}
	return nil
}

// addDeclaredImports adds to set the import graph of the roster's Imports: a
// file is its own root, and every script file under a "/"-ended directory is
// one, but for what git ignores.
func addDeclaredImports(d Deps, set *InputSet, imports []string) error {
	var roots []string
	for _, p := range imports {
		rel, tree, err := RepoPath(d, p)
		if err != nil {
			return err
		}
		if !tree {
			roots = append(roots, rel)
			continue
		}
		before := len(roots)
		err = filepath.WalkDir(filepath.Join(d.Repo, filepath.FromSlash(rel)), func(abs string, e fs.DirEntry, err error) error {
			if err != nil {
				return err
			}
			f, err := filepath.Rel(d.Repo, abs)
			if err != nil {
				return err
			}
			f = filepath.ToSlash(f)
			switch {
			case e.IsDir() && d.Ignored.Has(f+"/"):
				return fs.SkipDir
			case !e.IsDir() && !d.Ignored.Has(f) && scannedExts[path.Ext(f)]:
				roots = append(roots, f)
			}
			return nil
		})
		if err != nil {
			return fmt.Errorf("the imports directory %q: %w", p, err)
		}
		if len(roots) == before {
			return fmt.Errorf("the imports directory %q holds no script file", p)
		}
	}
	return addImportGraph(NewImportGraph(d.Repo), set, roots)
}

// VITEST. Each batch of test files (suites.BatchFiles) is one unit, named by
// its batch, confined as a whole: its inputs are every member's import graph,
// with its config's and the config's setup files', the package's manifests,
// and the runner's reporter, so a member reading what no member declares
// fails loudly. The integration batch's members also read what the
// integration build compiles, named by the roster's IntegrationEntries (the
// bundle's entry and the build script, by their graphs): the integration
// files spawn that bundle, and each member's set is its digest, which decides
// its reuse and the merge queue's race findings, so a change to the code
// under test must change it even where the member's own imports never reach.
// The typecheck and knip are each one unit over the package's tree and every
// file's graph; the integration bundle's build is infra.

// vitestManifests are the package files every vitest unit reads when present.
var vitestManifests = []string{"package.json", "package-lock.json", "tsconfig.json"}

func deriveVitest(d Deps, s roster.Suite, u suites.Units, env *InputSet) ([]Unit, []string, error) {
	pkgRel, _, err := RepoPath(d, s.Path)
	if err != nil {
		return nil, nil, err
	}
	runner, err := runnerPackages(d)
	if err != nil {
		return nil, nil, err
	}
	reporter, _, err := RepoPath(d, "testrun/vitest")
	if err != nil {
		return nil, nil, err
	}
	b := newUnitBuilder(s)
	configOf := map[string]string{}
	seenFile := map[string]string{}
	for _, sp := range u.Splits {
		batch, config, err := suites.VitestBatchOfGroup(s, sp.Group)
		if err != nil {
			return nil, nil, err
		}
		if _, dup := configOf[batch]; dup {
			return nil, nil, fmt.Errorf("reuse: %s cuts two splits into the batch %s", s.Name, batch)
		}
		for _, f := range sp.Items {
			if other, dup := seenFile[f]; dup {
				return nil, nil, fmt.Errorf("reuse: %s runs %s in two batches, %s and %s", s.Name, f, other, batch)
			}
			seenFile[f] = batch
		}
		b.own(batch, sp.Group).Members = append([]string(nil), sp.Items...)
		configOf[batch] = config
	}
	var checks []string
	for _, a := range u.Atomic {
		switch a.ID {
		case s.Name + ":typecheck", s.Name + ":knip":
			check := strings.TrimPrefix(a.ID, s.Name+":")
			checks = append(checks, check)
			b.own(check, a.ID)
		case s.Name + ":integration-build":
			b.infra = append(b.infra, a.ID)
		case s.Name + ":coverage":
			b.own("coverage", a.ID).Never = "a coverage report is rebuilt by every coverage run, which reuses nothing"
		default:
			return nil, nil, fmt.Errorf("reuse: %s's unit %s is no file's, typecheck's, knip's or build's", s.Name, a.ID)
		}
	}
	graph := NewImportGraph(d.Repo)
	listings, err := packageListings(d.Repo, pkgRel, env)
	if err != nil {
		return nil, nil, err
	}
	all := NewInputSet()
	for _, name := range b.order {
		unit := b.units[name]
		config, ok := configOf[name]
		if !ok || unit.Never != "" {
			continue
		}
		// The batch's own declarations and the suite's: each member adds its
		// own below.
		set, err := batchSet(d, s, name, nil, runner)
		if err != nil {
			return nil, nil, err
		}
		if err := set.AddFlatDir(reporter); err != nil {
			return nil, nil, err
		}
		for _, m := range vitestManifests {
			if err := graph.addIfFile(set, path.Join(pkgRel, m)); err != nil {
				return nil, nil, err
			}
		}
		// Vitest walks the whole package to match its include globs, even
		// to run one file: every listing it reads is hashed, so a test file
		// added anywhere reruns the suite's file units, and an edited one
		// only the units whose graph holds it.
		for _, l := range listings {
			if err := set.AddDir(l); err != nil {
				return nil, nil, err
			}
		}
		configRel := path.Join(pkgRel, config)
		setup, err := graph.SetupFiles(configRel)
		if err != nil {
			return nil, nil, err
		}
		// What every member reads beside its own graph: the set so far, and
		// the config's and its setup files' graphs.
		if _, err := addVitestGraph(graph, set, append([]string{configRel}, setup...), s.Name, name, unit.Members); err != nil {
			return nil, nil, err
		}
		// An integration file runs the bundle the integration build compiles,
		// which its own graph never reaches: every member reads the build's
		// entries' graphs.
		if s.IntegrationConfig != "" && config == s.IntegrationConfig {
			for _, e := range s.IntegrationEntries {
				entry := path.Join(pkgRel, e)
				if ok, err := graph.isFile(entry); err != nil {
					return nil, nil, err
				} else if !ok {
					return nil, nil, fmt.Errorf("reuse: %s declares the integration entry %s, which is not a file", s.Name, e)
				}
				if _, err := addVitestGraph(graph, set, []string{entry}, s.Name, name, unit.Members); err != nil {
					return nil, nil, err
				}
			}
		}
		common := NewInputSet()
		common.AddAll(set)
		unit.MemberSets, unit.MemberDescs = map[string]*InputSet{}, map[string]string{}
		for _, m := range unit.Members {
			own, err := memberBase(d, s, m, common)
			if err != nil {
				return nil, nil, err
			}
			if _, err := addVitestGraph(graph, own, []string{path.Join(pkgRel, m)}, s.Name, name, []string{m}); err != nil {
				return nil, nil, err
			}
			set.AddAll(own)
			unit.MemberSets[m] = own
			unit.MemberDescs[m] = memberDesc(s, m, fmt.Sprintf("config=%q", config))
		}
		unit.Set = set
		unit.Desc = batchDesc(s, name, unit.Members, fmt.Sprintf("config=%q", config))
		all.AddAll(set)
	}
	for _, check := range checks {
		if b.units[check].Never != "" {
			continue
		}
		// tsc and knip each read the package's whole tree and every file it
		// imports.
		set, err := unitSet(d, s, check, runner)
		if err != nil {
			return nil, nil, err
		}
		set.AddAll(env)
		set.AddAll(all)
		b.units[check].Set = set
		b.units[check].Desc = unitDesc(s, check)
	}
	return b.list(), b.infra, nil
}

// packageListings is every directory of the package at pkgRel that vitest's
// file discovery walks: all of them but the suite's generated subtrees (its
// node_modules, its build output) and dot directories, which its globs skip.
func packageListings(repo, pkgRel string, env *InputSet) ([]string, error) {
	generated := env.Generated()
	var out []string
	root := filepath.Join(repo, filepath.FromSlash(pkgRel))
	err := filepath.WalkDir(root, func(abs string, e fs.DirEntry, err error) error {
		if err != nil {
			return fmt.Errorf("reuse: walk %s: %w", abs, err)
		}
		if !e.IsDir() {
			return nil
		}
		rel, err := filepath.Rel(repo, abs)
		if err != nil {
			return fmt.Errorf("reuse: place %s under %s: %w", abs, repo, err)
		}
		rel = filepath.ToSlash(rel)
		if abs != root && (strings.HasPrefix(e.Name(), ".") || slices.ContainsFunc(generated, func(g string) bool { return under(rel, g) })) {
			return filepath.SkipDir
		}
		out = append(out, rel)
		return nil
	})
	return out, err
}

// ERT. Each test file is its own unit, run in its own Emacs, named by its
// file name. Its inputs are the file, the helpers every file loads first, the
// module files the helpers load (config.el and every lisp module it loads),
// what the file loads beside them, the runner's driver, and the fake daemon
// its tests talk to, whose build (infra) its key covers by build graph.

func deriveERT(d Deps, s roster.Suite, u suites.Units) ([]Unit, []string, error) {
	lispRel, _, err := RepoPath(d, s.Path)
	if err != nil {
		return nil, nil, err
	}
	runner, err := runnerPackages(d)
	if err != nil {
		return nil, nil, err
	}
	driver, _, err := RepoPath(d, "testrun/ert")
	if err != nil {
		return nil, nil, err
	}
	b := newUnitBuilder(s)
	for _, sp := range u.Splits {
		batch, ok := strings.CutPrefix(sp.Group, s.Name+"/")
		if !ok || batch == "" {
			return nil, nil, fmt.Errorf("reuse: %q is no batch group of %s", sp.Group, s.Name)
		}
		b.own(batch, sp.Group).Members = append([]string(nil), sp.Items...)
	}
	for _, a := range u.Atomic {
		if a.ID != s.Name+":fakedaemon" {
			return nil, nil, fmt.Errorf("reuse: %s's unit %s is no file's or the fake daemon's build", s.Name, a.ID)
		}
		b.infra = append(b.infra, a.ID)
	}
	fake, err := d.GoList(filepath.Join(roster.Resolve(d.Repo, d.Module, s.Path), "testsupport", "fakedaemon"), "", false, ".")
	if err != nil {
		return nil, nil, err
	}
	loaded, err := ERTModuleSources(d.Repo, lispRel)
	if err != nil {
		return nil, nil, err
	}
	for _, name := range b.order {
		unit := b.units[name]
		if unit.Never != "" {
			continue
		}
		set, err := batchSet(d, s, name, nil, runner)
		if err != nil {
			return nil, nil, err
		}
		if err := set.AddFlatDir(driver); err != nil {
			return nil, nil, err
		}
		// Emacs starts in the suite's directory and reads it as its
		// default directory.
		if err := set.AddDir(lispRel); err != nil {
			return nil, nil, err
		}
		if err := AddGoPackages(set, d.Repo, fake); err != nil {
			return nil, nil, err
		}
		for _, f := range loaded {
			if err := set.AddFile(f); err != nil {
				return nil, nil, err
			}
		}
		common := NewInputSet()
		common.AddAll(set)
		unit.MemberSets, unit.MemberDescs = map[string]*InputSet{}, map[string]string{}
		for _, m := range unit.Members {
			own, err := memberBase(d, s, m, common)
			if err != nil {
				return nil, nil, err
			}
			loads, err := ERTFileLoads(d.Repo, lispRel, m)
			if err != nil {
				return nil, nil, err
			}
			for _, f := range loads {
				if err := own.AddFile(f); err != nil {
					return nil, nil, err
				}
			}
			set.AddAll(own)
			unit.MemberSets[m] = own
			unit.MemberDescs[m] = memberDesc(s, m)
		}
		unit.Set, unit.Desc = set, batchDesc(s, name, unit.Members)
	}
	return b.list(), b.infra, nil
}
