package convert

// toolnames_test.go — the tool vocabulary: Zettel's own tools classify to
// their own kinds, and their names agree with the cross-language vocabulary.

import (
	"encoding/json"
	"os"
	"testing"
)

// zettelToolsVocab is proto/vocab/zettel-tools.json's shape.
type zettelToolsVocab struct {
	Server string `json:"server"`
	Tools  []struct {
		Tool      string `json:"tool"`
		Qualified string `json:"qualified"`
	} `json:"tools"`
}

func readZettelToolsVocab(t *testing.T) zettelToolsVocab {
	t.Helper()
	raw, err := os.ReadFile("../../../../../proto/vocab/zettel-tools.json")
	if err != nil {
		t.Fatalf("read the zettel tools vocabulary: %v", err)
	}
	var vocab zettelToolsVocab
	if err := json.Unmarshal(raw, &vocab); err != nil {
		t.Fatalf("decode the zettel tools vocabulary: %v", err)
	}
	return vocab
}

func TestZettelToolNamesMatchTheVocabulary(t *testing.T) {
	// Arrange.
	vocab := readZettelToolsVocab(t)
	want := map[string]bool{}
	for _, tool := range vocab.Tools {
		want[tool.Qualified] = true
	}

	// Act.
	got := map[string]bool{}
	for name := range zettelTools {
		got[name] = true
	}

	// Assert.
	if len(got) != len(want) {
		t.Fatalf("zettel tools = %v, want exactly the vocabulary's %v", got, want)
	}
	for name := range want {
		if !got[name] {
			t.Fatalf("the vocabulary's %q has no conversion here", name)
		}
	}
}

func TestClassifyToolReadsZettelsOwnBoardTool(t *testing.T) {
	// Arrange, Act.
	kind, known := classifyTool(showChessBoardToolName)

	// Assert.
	if !known || kind != kindChessBoard {
		t.Fatalf("classifyTool(%q) = %v, %t; want kindChessBoard, true", showChessBoardToolName, kind, known)
	}
}

func TestClassifyToolLeavesAnotherMcpToolUnknown(t *testing.T) {
	// Arrange, Act.
	_, known := classifyTool("mcp__zettel__unknown_tool")

	// Assert.
	if known {
		t.Fatal("an zettel server tool with no conversion must stay unknown, for the MCP card")
	}
}
