package main

import (
	"go/ast"
	"go/parser"
	"go/token"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"
)

func TestSpreadOf(t *testing.T) {
	ms := time.Millisecond
	tests := []struct {
		name string
		ds   []time.Duration
		want spread
	}{
		{"one duration is its own median, 90th percentile and maximum", []time.Duration{7 * ms}, spread{1, 7 * ms, 7 * ms, 7 * ms}},
		{"unsorted durations are sorted before the percentiles are read", []time.Duration{50 * ms, 10 * ms, 40 * ms, 20 * ms, 30 * ms}, spread{5, 30 * ms, 40 * ms, 50 * ms}},
		{"the 90th percentile of ten durations is the ninth", []time.Duration{1 * ms, 2 * ms, 3 * ms, 4 * ms, 5 * ms, 6 * ms, 7 * ms, 8 * ms, 9 * ms, 10 * ms}, spread{10, 5 * ms, 9 * ms, 10 * ms}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			ds := append([]time.Duration(nil), tt.ds...)

			// Act
			got := spreadOf(ds)

			// Assert
			if got != tt.want {
				t.Fatalf("spreadOf(%v) = %+v, want %+v", tt.ds, got, tt.want)
			}
		})
	}
}

func TestSpreadOfPanicsOnNoDurations(t *testing.T) {
	defer func() {
		if r := recover(); r != "spreadOf: no durations" {
			t.Fatalf("recovered %v, want the no-durations panic", r)
		}
	}()
	spreadOf(nil)
}

// TestOnlySpreadOfReadsPercentiles keeps every latency table on the one
// helper: a table that sorts and reads its own percentiles fails here.
func TestOnlySpreadOfReadsPercentiles(t *testing.T) {
	// Arrange
	file, err := parser.ParseFile(token.NewFileSet(), "profile-report.go", nil, 0)
	if err != nil {
		t.Fatalf("parse profile-report.go: %v", err)
	}
	callers := map[string]bool{}

	// Act
	for _, decl := range file.Decls {
		fn, ok := decl.(*ast.FuncDecl)
		if !ok {
			continue
		}
		ast.Inspect(fn, func(n ast.Node) bool {
			if call, ok := n.(*ast.CallExpr); ok {
				if id, ok := call.Fun.(*ast.Ident); ok && id.Name == "percentile" {
					callers[fn.Name.Name] = true
				}
			}
			return true
		})
	}

	// Assert
	if len(callers) != 1 || !callers["spreadOf"] {
		t.Fatalf("percentile is called from %v, want spreadOf alone", callers)
	}
}

func TestNextForNeverAnswersAnEdgeBeforeItsStart(t *testing.T) {
	// Arrange: a matching record sorted after the start's index, but stamped
	// before the start, then the real edge.
	base := time.Unix(1000, 0)
	match := func(r record) bool { return r.Message == "edge" }
	records := []record{
		{Message: "edge", WorkspaceID: "A", at: base.Add(5 * time.Millisecond)},
		{Message: "edge", WorkspaceID: "A", at: base.Add(10 * time.Millisecond)},
	}

	// Act
	got, ok := nextFor(records, 0, "A", base.Add(7*time.Millisecond), match)

	// Assert
	if !ok || !got.at.Equal(base.Add(10*time.Millisecond)) {
		t.Fatalf("nextFor = %v at %v, want the edge at +10ms", ok, got.at)
	}
}

func TestLoadBudgetsReadsEveryProfileKindFromTheVocabulary(t *testing.T) {
	// Act
	budgets, err := loadBudgets("../proto/vocab/latencies.json")

	// Assert
	if err != nil {
		t.Fatalf("loadBudgets: %v", err)
	}
	if len(budgets) != len(profileKinds) {
		t.Fatalf("budgets = %d, want one per profile kind (%d)", len(budgets), len(profileKinds))
	}
	if b := budgets["switch_repeat"]; b.limit != 100*time.Millisecond || b.name == "" || b.reason == "" {
		t.Fatalf("switch_repeat = %+v, want a 100ms budget with its name and reason", b)
	}
}

func TestLoadBudgetsRefusesAVocabularyMissingAKind(t *testing.T) {
	// Arrange
	path := filepath.Join(t.TempDir(), "latencies.json")
	if err := os.WriteFile(path, []byte(`{"latencies":[{"name":"switch_repeat","threshold_ms":100}]}`), 0o644); err != nil {
		t.Fatal(err)
	}

	// Act
	_, err := loadBudgets(path)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "has no budget for prompt_echo") {
		t.Fatalf("err = %v, want the missing kind named", err)
	}
}

func TestLoadBudgetsRefusesAnUnreadableVocabulary(t *testing.T) {
	// Act
	_, err := loadBudgets(filepath.Join(t.TempDir(), "absent.json"))

	// Assert
	if err == nil || !strings.Contains(err.Error(), "read the latency vocabulary") {
		t.Fatalf("err = %v, want the read refused", err)
	}
}

func TestSampleTop(t *testing.T) {
	report := "Call graph:\n    10 Thread_1\n\nTotal number in stack (recursive counted multiple, when >=5):\n\n" +
		"Sort by top of stack, same collapsed (when >= 5):\n" +
		"        mach_msg2_trap  (in libsystem_kernel.dylib)        900\n" +
		"        process_mark_stack  (in Emacs)        80\n" +
		"        exec_byte_code  (in Emacs)        20\n" +
		"\nBinary Images:\n    0x1 Emacs\n"
	tests := []struct {
		name    string
		content string
		n       int
		want    string
		wantErr string
	}{
		{name: "every leaf of the section", content: report, n: 15,
			want: "mach_msg2_trap  (in libsystem_kernel.dylib)        900\nprocess_mark_stack  (in Emacs)        80\nexec_byte_code  (in Emacs)        20\n"},
		{name: "the first n leaves", content: report, n: 2,
			want: "mach_msg2_trap  (in libsystem_kernel.dylib)        900\nprocess_mark_stack  (in Emacs)        80\n"},
		{name: "a report without the section", content: "Call graph:\n    10 Thread_1\n", n: 15,
			wantErr: `has no "Sort by top of stack" section`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := filepath.Join(t.TempDir(), "emacs-1.cpu.sample")
			if err := os.WriteFile(path, []byte(tt.content), 0o644); err != nil {
				t.Fatal(err)
			}
			// Act
			got, err := sampleTop(path, tt.n)
			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("sampleTop error = %v, want it to contain %q", err, tt.wantErr)
				}
				return
			}
			if err != nil {
				t.Fatalf("sampleTop: %v", err)
			}
			if got != tt.want {
				t.Fatalf("sampleTop = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestSampleTopRefusesAMissingFile(t *testing.T) {
	// Act
	_, err := sampleTop(filepath.Join(t.TempDir(), "absent.cpu.sample"), 15)
	// Assert
	if err == nil {
		t.Fatal("sampleTop of an absent file answered no error")
	}
}

// unloadedSwitch is the records of one switch whose page was loaded for it,
// each edge MS milliseconds after the key (a page.boot-timing record carries
// its offsets as data, against a time origin of ORIGIN milliseconds after it).
func unloadedSwitch(base time.Time, ws string, originMs float64, offsets map[string]float64) []record {
	at := func(ms int) time.Time { return base.Add(time.Duration(ms) * time.Millisecond) }
	timing := map[string]any{"time_origin_epoch_ms": float64(base.UnixMilli()) + originMs}
	for k, v := range offsets {
		timing[k] = v
	}
	return []record{
		{Runtime: "emacs", Message: "elisp.host.editor-switch ws=" + ws, WorkspaceID: ws, at: at(0)},
		{Runtime: "emacs", Message: "elisp.webhost.show ws=" + ws, WorkspaceID: ws, at: at(20)},
		{Runtime: "emacs", Message: "elisp.panels.webview-on-switch: ws=" + ws + " view=first ", WorkspaceID: ws, at: at(25)},
		{Runtime: "webapp", Operation: "page.host-joined", WorkspaceID: ws, at: at(300)},
		{Runtime: "webapp", Operation: "main.boot", WorkspaceID: ws, at: at(310)},
		{Runtime: "webapp", Operation: "page.boot-timing", WorkspaceID: ws, at: at(311), Context: timing},
		{Runtime: "webapp", Operation: "feed.open-asked", WorkspaceID: ws, at: at(330)},
		{Runtime: "webapp", Operation: "feed.page-placed", WorkspaceID: ws, at: at(400)},
		{Runtime: "webapp", Operation: "feed.page-painted", WorkspaceID: ws, at: at(420)},
	}
}

var healthyBootOffsets = map[string]float64{"fetch_start_ms": 5, "response_end_ms": 40, "last_resource_end_ms": 200}

func TestUnloadedPhaseDurationsSplitsALoadAtTheBrowsersOwnInstants(t *testing.T) {
	// Arrange: the page's time origin is 30ms after the key, so its fetch
	// starts at +35, its document ends at +70 and its last resource at +230.
	records := unloadedSwitch(time.Unix(2000, 0), "A", 30, healthyBootOffsets)

	// Act
	took, incomplete := unloadedPhaseDurations(records)

	// Assert
	want := []time.Duration{20, 15, 35, 160, 70, 10, 20, 70, 20}
	if incomplete != 0 || len(took) != len(want) {
		t.Fatalf("incomplete=%d phases=%d, want 0 and %d", incomplete, len(took), len(want))
	}
	for k, w := range want {
		if len(took[k]) != 1 || took[k][0] != w*time.Millisecond {
			t.Errorf("phase %d (%s) = %v, want %v", k, unloadedPhases[k].name, took[k], w*time.Millisecond)
		}
	}
}

func TestUnloadedPhaseDurationsLeavesOutASwitchMissingAnEdge(t *testing.T) {
	// Arrange: a page that never recorded the frame that painted its rows.
	records := unloadedSwitch(time.Unix(2000, 0), "A", 30, healthyBootOffsets)
	records = records[:len(records)-1]

	// Act
	took, incomplete := unloadedPhaseDurations(records)

	// Assert
	if incomplete != 1 || len(took[0]) != 0 {
		t.Fatalf("incomplete=%d, first phase durations=%v, want 1 and none", incomplete, took[0])
	}
}

func TestUnloadedPhaseDurationsLeavesOutAPhaseThatRunsBackwards(t *testing.T) {
	// Arrange: a resource that ended after the page's first JS ran (a lazy
	// chunk), so the fetch phase would end after the next edge.
	offsets := map[string]float64{"fetch_start_ms": 5, "response_end_ms": 40, "last_resource_end_ms": 400}
	records := unloadedSwitch(time.Unix(2000, 0), "A", 30, offsets)

	// Act
	_, incomplete := unloadedPhaseDurations(records)

	// Assert
	if incomplete != 1 {
		t.Fatalf("incomplete = %d, want the backwards switch counted out", incomplete)
	}
}

func TestUnloadedPhaseDurationsLeavesOutABootTimingWithoutItsOrigin(t *testing.T) {
	// Arrange
	records := unloadedSwitch(time.Unix(2000, 0), "A", 30, healthyBootOffsets)
	delete(records[5].Context, "time_origin_epoch_ms")

	// Act
	_, incomplete := unloadedPhaseDurations(records)

	// Assert
	if incomplete != 1 {
		t.Fatalf("incomplete = %d, want 1", incomplete)
	}
}

func TestShownSwitchPhasesIgnoreAnUnloadedSwitch(t *testing.T) {
	// Arrange
	records := unloadedSwitch(time.Unix(2000, 0), "A", 30, healthyBootOffsets)

	// Act
	took, incomplete := switchPhaseDurations(records)

	// Assert
	if incomplete != 0 || len(took[0]) != 0 {
		t.Fatalf("incomplete=%d first phase=%v, want the unloaded switch not counted at all", incomplete, took[0])
	}
}

func TestPairLatenciesEndsAnUnloadedSwitchAtThePaintedFrame(t *testing.T) {
	// Arrange
	records := unloadedSwitch(time.Unix(2000, 0), "A", 30, healthyBootOffsets)

	// Act
	got := pairLatencies(records)

	// Assert
	var first []latency
	for _, l := range got {
		if l.kind == "switch_first" {
			first = append(first, l)
		}
	}
	if len(first) != 1 || first[0].took != 420*time.Millisecond {
		t.Fatalf("switch_first = %v, want one of 420ms (the painted frame, not the placement at 400ms)", first)
	}
}

func TestPairLatenciesFallsBackToThePlacementWithoutAPaintedFrame(t *testing.T) {
	// Arrange: a page of a build that recorded no painted frame.
	records := unloadedSwitch(time.Unix(2000, 0), "A", 30, healthyBootOffsets)
	records = records[:len(records)-1]

	// Act
	got := pairLatencies(records)

	// Assert
	var first []latency
	for _, l := range got {
		if l.kind == "switch_first" {
			first = append(first, l)
		}
	}
	if len(first) != 1 || first[0].took != 400*time.Millisecond {
		t.Fatalf("switch_first = %v, want one of 400ms", first)
	}
}
