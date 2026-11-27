package db

import (
	"errors"
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"
	storev1 "agentrepl/proto/store/v1"
	"agentrepl/shim-store/internal/logging"
)

// ---- a call to a tool the session does not offer stays one ----

const notOfferedKey = "activity:toolu-bash"

// unmodeledWrite is one write of the unmodeled unit under notOfferedKey.
func unmodeledWrite(writeID string, unmodeled *conversationv1.AgentUnmodeled) *storev1.StoreEntry {
	return pageEntry(writeID, notOfferedKey, "agent-1", frameItem(activityFrame("agent-1", "toolu-bash", unmodeled)))
}

// unmodeledStart is the unit's start, stating NOTOFFERED.
func unmodeledStart(notOffered bool) *conversationv1.AgentUnmodeled {
	return &conversationv1.AgentUnmodeled{Result: &conversationv1.AgentUnmodeled_Start{
		Start: &conversationv1.AgentUnmodeledStart{ToolName: "bash", NotOffered: notOffered}}}
}

// unmodeledFailure is the unit's failure, stating NOTOFFERED.
func unmodeledFailure(notOffered bool) *conversationv1.AgentUnmodeled {
	return &conversationv1.AgentUnmodeled{Result: &conversationv1.AgentUnmodeled_Failure{
		Failure: &conversationv1.AgentUnmodeledFailure{ToolName: "bash", NotOffered: notOffered}}}
}

// storedUnmodeled is the stored unit's unmodeled frame.
func storedUnmodeled(t *testing.T, d *DB) *conversationv1.AgentUnmodeled {
	t.Helper()
	return storedEntry(t, d, notOfferedKey).GetAgentUpdate().GetServeableFrame().GetAgentItem().GetAgentFrame().GetUpdate().GetActivity().GetUnmodeled()
}

func TestACallToAToolTheSessionDoesNotOfferStaysOneAcrossPlanes(t *testing.T) {
	tests := []struct {
		name        string
		writes      []*storev1.StoreEntry
		wantFailure bool
	}{
		{"the file plane's start keeps the stream's start's mark",
			[]*storev1.StoreEntry{unmodeledWrite("stream-1", unmodeledStart(true)), onFilePlane(unmodeledWrite("file-1", unmodeledStart(false)))}, false},
		{"the file plane's failure keeps the stream's start's mark",
			[]*storev1.StoreEntry{unmodeledWrite("stream-1", unmodeledStart(true)), onFilePlane(unmodeledWrite("file-1", unmodeledFailure(false)))}, true},
		{"the file plane's late start keeps the stream's failure's mark, and the failure is re-landed",
			[]*storev1.StoreEntry{unmodeledWrite("stream-1", unmodeledFailure(true)), onFilePlane(unmodeledWrite("file-1", unmodeledStart(false)))}, true},
		{"the stream plane's start marks the file plane's earlier start",
			[]*storev1.StoreEntry{onFilePlane(unmodeledWrite("file-1", unmodeledStart(false))), unmodeledWrite("stream-1", unmodeledStart(true))}, false},
		{"the stream plane's late start marks the file plane's re-landed failure",
			[]*storev1.StoreEntry{onFilePlane(unmodeledWrite("file-1", unmodeledFailure(false))), unmodeledWrite("stream-1", unmodeledStart(true))}, true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			d, _ := newStore(t)

			// Act
			for _, write := range tc.writes {
				writeOK(t, d, write)
			}

			// Assert
			stored := storedUnmodeled(t, d)
			if (stored.GetFailure() != nil) != tc.wantFailure {
				t.Fatalf("stored unit = %v, want a failure: %v", stored, tc.wantFailure)
			}
			if !stored.GetStart().GetNotOffered() && !stored.GetFailure().GetNotOffered() {
				t.Fatalf("stored unit = %v, want it marked as a call to a tool the session does not offer", stored)
			}
		})
	}
}

func TestACallToAnOfferedToolIsNeverMarkedNotOffered(t *testing.T) {
	// Arrange
	d, _ := newStore(t)
	writeOK(t, d, unmodeledWrite("stream-1", unmodeledStart(false)))

	// Act
	writeOK(t, d, onFilePlane(unmodeledWrite("file-1", unmodeledFailure(false))))

	// Assert
	if stored := storedUnmodeled(t, d); stored.GetFailure().GetNotOffered() {
		t.Fatalf("stored unit = %v, want it unmarked", stored)
	}
}

func TestAStoredFrameThatCannotBeDecodedRefusesToCarryTheMark(t *testing.T) {
	// Arrange
	d, _ := newStore(t)
	r, err := classify(onFilePlane(unmodeledWrite("file-1", unmodeledStart(false))), 0)
	if err != nil {
		t.Fatalf("classify: %v", err)
	}
	written := append([]byte(nil), r.frame...)
	prior := &storedRow{kind: kindPageLine, frame: []byte{0xff}}

	// Act
	err = d.carryNotOffered(logging.Fields{Operation: "store.db.test"}, &r, prior)

	// Assert
	if !errors.Is(err, ErrStorage) {
		t.Fatalf("carryNotOffered error = %v, want a storage failure", err)
	}
	if string(r.frame) != string(written) || unmodeledNotOffered(pageLineActivity(r.pageLine)) {
		t.Fatalf("the write was changed by a refused carry")
	}
}

func TestUnmodeledNotOffered(t *testing.T) {
	tests := []struct {
		name string
		act  *conversationv1.AgentActivity
		want bool
	}{
		{"a marked start", activityFrame("a", "u", unmodeledStart(true)).GetUpdate().GetActivity(), true},
		{"a marked failure", activityFrame("a", "u", unmodeledFailure(true)).GetUpdate().GetActivity(), true},
		{"an unmarked start", activityFrame("a", "u", unmodeledStart(false)).GetUpdate().GetActivity(), false},
		{"another tool's frame", activityFrame("a", "u", prose()).GetUpdate().GetActivity(), false},
		{"no activity", nil, false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act / Assert
			if got := unmodeledNotOffered(tc.act); got != tc.want {
				t.Fatalf("unmodeledNotOffered = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestMarkNotOffered(t *testing.T) {
	tests := []struct {
		name        string
		act         *conversationv1.AgentActivity
		wantChanged bool
		wantMarked  bool
	}{
		{"an unmarked start is marked", activityFrame("a", "u", unmodeledStart(false)).GetUpdate().GetActivity(), true, true},
		{"an unmarked failure is marked", activityFrame("a", "u", unmodeledFailure(false)).GetUpdate().GetActivity(), true, true},
		{"a marked start is left as it is", activityFrame("a", "u", unmodeledStart(true)).GetUpdate().GetActivity(), false, true},
		{"another tool's frame is left as it is", activityFrame("a", "u", prose()).GetUpdate().GetActivity(), false, false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			changed := markNotOffered(tc.act)

			// Assert
			if changed != tc.wantChanged || unmodeledNotOffered(tc.act) != tc.wantMarked {
				t.Fatalf("markNotOffered = %v (marked %v), want %v (marked %v)", changed, unmodeledNotOffered(tc.act), tc.wantChanged, tc.wantMarked)
			}
		})
	}
}
