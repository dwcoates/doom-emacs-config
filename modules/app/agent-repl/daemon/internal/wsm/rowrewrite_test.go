package wsm

import (
	"errors"
	"testing"

	frontendv1 "agentrepl/proto/frontend/v1"

	"google.golang.org/protobuf/encoding/protowire"
	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"
)

// withUnknown is MSG carrying the raw fields RAW as unknown ones.
func withUnknown(msg protoreflect.ProtoMessage, raw []byte) protoreflect.Message {
	m := msg.ProtoReflect()
	m.SetUnknown(raw)
	return m
}

func bytesField(num protowire.Number, value string) []byte {
	b := protowire.AppendTag(nil, num, protowire.BytesType)
	return protowire.AppendString(b, value)
}

func varintField(num protowire.Number, value uint64) []byte {
	return protowire.AppendVarint(protowire.AppendTag(nil, num, protowire.VarintType), value)
}

func TestPeekUnknown(t *testing.T) {
	tests := []struct {
		name      string
		raw       []byte
		wantValue string
		wantFound bool
		wantErr   bool
	}{
		{name: "an absent field is not found", raw: bytesField(7, "other")},
		{name: "a present field is answered", raw: append(bytesField(7, "other"), bytesField(1, "retired")...), wantValue: "retired", wantFound: true},
		{name: "a field of another wire type is refused", raw: varintField(1, 5), wantErr: true},
		{name: "unknown bytes that do not parse are refused", raw: []byte{0x0a, 0x09}, wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			m := withUnknown(&frontendv1.FeedResponseProse{}, tt.raw)

			// Act
			value, found, err := peekUnknown(m, 1)

			// Assert
			if (err != nil) != tt.wantErr || string(value) != tt.wantValue || found != tt.wantFound {
				t.Fatalf("peekUnknown = (%q, %v, %v), want (%q, %v, error %v)", value, found, err, tt.wantValue, tt.wantFound, tt.wantErr)
			}
			if string(m.GetUnknown()) != string(tt.raw) {
				t.Fatalf("peekUnknown changed the unknown fields to %x", m.GetUnknown())
			}
		})
	}
}

func TestDropUnknown(t *testing.T) {
	tests := []struct {
		name      string
		raw       []byte
		wantFound bool
		wantKept  []byte
	}{
		{name: "an absent field changes nothing", raw: bytesField(7, "other"), wantKept: bytesField(7, "other")},
		{name: "a length-delimited field is dropped and the rest kept", raw: append(bytesField(1, "retired"), bytesField(7, "other")...), wantFound: true, wantKept: bytesField(7, "other")},
		{name: "a varint field is dropped too", raw: append(varintField(1, 5), bytesField(7, "other")...), wantFound: true, wantKept: bytesField(7, "other")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			m := withUnknown(&frontendv1.FeedResponseProse{}, tt.raw)

			// Act
			found, err := dropUnknown(m, 1)

			// Assert
			if err != nil || found != tt.wantFound || string(m.GetUnknown()) != string(tt.wantKept) {
				t.Fatalf("dropUnknown = (%v, %v), unknown left %x; want (%v, nil), %x", found, err, m.GetUnknown(), tt.wantFound, tt.wantKept)
			}
		})
	}
}

func TestCarryUnknown(t *testing.T) {
	refused := errors.New("not a shape this step carries")
	tests := []struct {
		name        string
		raw         []byte
		successor   bool
		carryErr    error
		wantChanged bool
		wantErr     bool
		wantCarried string
		wantKept    []byte
	}{
		{name: "an absent field carries nothing", raw: bytesField(7, "other"), wantKept: bytesField(7, "other")},
		{name: "a field is carried and removed", raw: append(bytesField(1, "retired"), bytesField(7, "other")...), wantChanged: true, wantCarried: "retired", wantKept: bytesField(7, "other")},
		{name: "a field beside its successor is refused untouched", raw: bytesField(1, "retired"), successor: true, wantErr: true, wantKept: bytesField(1, "retired")},
		{name: "a carry that refuses leaves the field", raw: bytesField(1, "retired"), carryErr: refused, wantErr: true, wantCarried: "retired", wantKept: bytesField(1, "retired")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			m := withUnknown(&frontendv1.FeedResponseProse{}, tt.raw)
			var carried string

			// Act
			changed, err := carryUnknown(m, 1, tt.successor, func(v []byte) error {
				carried = string(v)
				return tt.carryErr
			})

			// Assert
			if changed != tt.wantChanged || (err != nil) != tt.wantErr || carried != tt.wantCarried {
				t.Fatalf("carryUnknown = (%v, %v) carrying %q, want (%v, error %v) carrying %q", changed, err, carried, tt.wantChanged, tt.wantErr, tt.wantCarried)
			}
			if string(m.GetUnknown()) != string(tt.wantKept) {
				t.Fatalf("unknown left %x, want %x", m.GetUnknown(), tt.wantKept)
			}
		})
	}
}

// TestWalkMessagesVisitsParentsBeforeChildren pins the walk's order and
// reach: a nested message and a list element are each visited, after the
// message holding them.
func TestWalkMessagesVisitsParentsBeforeChildren(t *testing.T) {
	// Arrange
	row := &frontendv1.FeedRow{Row: &frontendv1.FeedRow_MergeTab{MergeTab: &frontendv1.FeedMergeTab{
		Label: &frontendv1.FeedMergeTabLabel{},
	}}}
	var visited []protoreflect.FullName

	// Act
	changed, err := walkMessages(row.ProtoReflect(), func(m protoreflect.Message) (bool, error) {
		visited = append(visited, m.Descriptor().FullName())
		return m.Descriptor().FullName() == "frontend.v1.FeedMergeTabLabel", nil
	})

	// Assert
	if err != nil || !changed {
		t.Fatalf("walkMessages = (%v, %v), want a change and no error", changed, err)
	}
	want := []protoreflect.FullName{"frontend.v1.FeedRow", "frontend.v1.FeedMergeTab", "frontend.v1.FeedMergeTabLabel"}
	if len(visited) != len(want) {
		t.Fatalf("visited %v, want %v", visited, want)
	}
	for i := range want {
		if visited[i] != want[i] {
			t.Fatalf("visited %v, want %v", visited, want)
		}
	}
}

func TestEditFeedRow(t *testing.T) {
	prompt := &frontendv1.FeedRow{Row: &frontendv1.FeedRow_AgentPrompt{AgentPrompt: &frontendv1.FeedAgentPrompt{}}}
	tests := []struct {
		name        string
		edit        func(row *frontendv1.FeedRow) (bool, error)
		wantChanged bool
		wantTab     bool
	}{
		{
			name: "a row the edit changed is re-encoded as edited",
			edit: func(row *frontendv1.FeedRow) (bool, error) {
				row.Row = &frontendv1.FeedRow_MergeTab{MergeTab: &frontendv1.FeedMergeTab{}}
				return true, nil
			},
			wantChanged: true,
			wantTab:     true,
		},
		{
			name: "a row the edit left alone is answered as it was",
			edit: func(*frontendv1.FeedRow) (bool, error) { return false, nil },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			raw := marshalled(t, prompt)

			// Act
			out, changed, err := editFeedRow(raw, tt.edit)

			// Assert
			if err != nil || changed != tt.wantChanged {
				t.Fatalf("editFeedRow = (changed %v, %v), want (changed %v, nil)", changed, err, tt.wantChanged)
			}
			if !tt.wantChanged && string(out) != string(raw) {
				t.Fatal("a row the edit left alone was re-encoded")
			}
			row := &frontendv1.FeedRow{}
			if err := proto.Unmarshal(out, row); err != nil {
				t.Fatal(err)
			}
			if (row.GetMergeTab() != nil) != tt.wantTab {
				t.Fatalf("row = %+v, want a merge tab %v", row, tt.wantTab)
			}
		})
	}
}

func TestEditFeedRowRefusesARowThatDoesNotDecode(t *testing.T) {
	// Arrange
	called := false

	// Act
	_, _, err := editFeedRow([]byte{0xff, 0xff}, func(*frontendv1.FeedRow) (bool, error) {
		called = true
		return true, nil
	})

	// Assert
	if err == nil || called {
		t.Fatalf("editFeedRow = %v, edit called %v; want the decode refused before any edit", err, called)
	}
}

func TestEditFeedRowAnswersTheEditsError(t *testing.T) {
	// Arrange
	refused := errors.New("the row is not one this step understands")

	// Act
	out, changed, err := editFeedRow(marshalled(t, &frontendv1.FeedRow{}), func(*frontendv1.FeedRow) (bool, error) {
		return true, refused
	})

	// Assert
	if !errors.Is(err, refused) || changed || out != nil {
		t.Fatalf("editFeedRow = (%x, %v, %v), want the edit's error and no row", out, changed, err)
	}
}

// promptAt is a stored prompt row carrying ORDER.
func promptAt(order *frontendv1.FeedRowOrder) *frontendv1.FeedRow {
	return &frontendv1.FeedRow{Order: order, Row: &frontendv1.FeedRow_UserPrompt{UserPrompt: &frontendv1.FeedUserPrompt{}}}
}

func TestKeyFeedRow(t *testing.T) {
	const placed, other, pin = "20000000000000007000000000.00000001", "20000000000000009000000000.00000001", "~000000000000000700000000"
	tests := []struct {
		name        string
		stored      *frontendv1.FeedRow
		key         string
		wantChanged bool
		wantPinned  bool
	}{
		{name: "a row carrying another key takes the new one", stored: promptAt(&frontendv1.FeedRowOrder{Key: other}), key: placed, wantChanged: true},
		{name: "a row carrying no order takes the key", stored: promptAt(nil), key: placed, wantChanged: true},
		{name: "a row carrying the key is answered byte for byte", stored: promptAt(&frontendv1.FeedRowOrder{Key: placed}), key: placed},
		{name: "a row re-keyed at a pin key is pinned", stored: promptAt(&frontendv1.FeedRowOrder{Key: other}), key: pin, wantChanged: true, wantPinned: true},
		{name: "a pinned row carrying its pin key is answered byte for byte", stored: promptAt(&frontendv1.FeedRowOrder{Key: pin, Pinned: &frontendv1.FeedRowOrderPinned{}}), key: pin, wantPinned: true},
		{name: "a pin key stated unpinned is pinned", stored: promptAt(&frontendv1.FeedRowOrder{Key: pin}), key: pin, wantChanged: true, wantPinned: true},
		{name: "a pinned row re-keyed at a placed key is no longer pinned", stored: promptAt(&frontendv1.FeedRowOrder{Key: pin, Pinned: &frontendv1.FeedRowOrderPinned{}}), key: placed, wantChanged: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			raw := marshalled(t, tt.stored)

			// Act
			out, changed, err := keyFeedRow(raw, tt.key)

			// Assert
			if err != nil || changed != tt.wantChanged {
				t.Fatalf("keyFeedRow = (changed %v, %v), want (changed %v, nil)", changed, err, tt.wantChanged)
			}
			if !tt.wantChanged && string(out) != string(raw) {
				t.Fatal("a row already carrying its key was re-encoded")
			}
			row := &frontendv1.FeedRow{}
			if err := proto.Unmarshal(out, row); err != nil {
				t.Fatal(err)
			}
			if row.GetOrder().GetKey() != tt.key || (row.GetOrder().GetPinned() != nil) != tt.wantPinned || row.GetUserPrompt() == nil {
				t.Fatalf("row = %+v, want the prompt at %q, pinned %v", row, tt.key, tt.wantPinned)
			}
		})
	}
}

func TestKeyFeedRowRefusesARowThatDoesNotDecode(t *testing.T) {
	// Arrange / Act
	_, _, err := keyFeedRow([]byte{0xff, 0xff}, "2")

	// Assert
	if err == nil {
		t.Fatal("keyFeedRow re-keyed a row that does not decode")
	}
}
