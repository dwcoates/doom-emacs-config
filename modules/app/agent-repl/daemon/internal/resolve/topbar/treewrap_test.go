package topbar

import (
	"testing"

	"agent-repld/internal/wsm"
)

func TestTreeWrapSelector(t *testing.T) {
	cols := func(n uint32) *uint32 { return &n }
	tests := []struct {
		name        string
		columns     *uint32
		wantAuto    bool
		wantColumns uint32
	}{
		{name: "no width draws automatic", columns: nil, wantAuto: true},
		{name: "a phone width draws its columns", columns: cols(40), wantColumns: 40},
		{name: "a width outside the presets still draws as set", columns: cols(33), wantColumns: 33},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := treeWrapSelector(tt.columns)

			// Assert
			if (got.GetAuto() != nil) != tt.wantAuto {
				t.Fatalf("auto arm = %v, want %v", got.GetAuto() != nil, tt.wantAuto)
			}
			if got.GetColumns().GetColumns() != tt.wantColumns {
				t.Fatalf("columns = %d, want %d", got.GetColumns().GetColumns(), tt.wantColumns)
			}
			if got.GetTooltip().GetText() == "" {
				t.Fatal("the selector has no hover text")
			}
			if len(got.GetOptions()) != len(wsm.TreeWrapPresets) {
				t.Fatalf("options = %d, want the %d presets", len(got.GetOptions()), len(wsm.TreeWrapPresets))
			}
			for i, o := range got.GetOptions() {
				if o.GetColumns() != wsm.TreeWrapPresets[i] {
					t.Fatalf("option %d = %d, want %d", i, o.GetColumns(), wsm.TreeWrapPresets[i])
				}
			}
		})
	}
}

func TestATreeWrapChangeIsPublished(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	forty := uint32(40)

	// Act
	h.r.SetTreeWrapColumns(testWS, &forty)

	// Assert
	if got := h.view(t).GetTreeWrap().GetColumns().GetColumns(); got != 40 {
		t.Fatalf("published columns = %d, want 40", got)
	}
}

func TestAClearedTreeWrapIsPublishedAsAutomatic(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	forty := uint32(40)
	h.r.SetTreeWrapColumns(testWS, &forty)

	// Act
	h.r.SetTreeWrapColumns(testWS, nil)

	// Assert
	if h.view(t).GetTreeWrap().GetAuto() == nil {
		t.Fatalf("view = %v, want the automatic arm after a clear", h.view(t).GetTreeWrap())
	}
}

func TestATreeWrapChangeKeepsTheRemoteControlMode(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.ready(t)
	h.r.SetRemoteControl(testWS, true)
	forty := uint32(40)

	// Act
	h.r.SetTreeWrapColumns(testWS, &forty)

	// Assert
	if h.view(t).GetRemoteControl().GetOn() == nil {
		t.Fatal("the tree-wrap change dropped the remote-control mode")
	}
}

func TestTheSelectorIsDrawnWithNoSession(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.r.SetNaming(testWS, Naming{Name: "topic", ConfigDir: "/Users/dev/.claude"})
	h.r.SetAccount(testWS, testAccount("dev@example.com"))

	// Assert
	if h.view(t).GetTreeWrap().GetAuto() == nil {
		t.Fatal("a strip with no width stated draws no automatic selector")
	}
}
