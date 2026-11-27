package db

import (
	"google.golang.org/protobuf/proto"

	conversationv1 "agentrepl/proto/conversation/v1"
	storev1 "agentrepl/proto/store/v1"
	"agentrepl/shim-store/internal/logging"
)

// notoffered.go — a call to a tool the session does not offer stays one, whichever
// plane wrote the unit last.
//
// ONLY THE STREAM PLANE KNOWS. The shim learns the session's tools from the
// vendor's init and marks a call naming any other `not_offered` (the model
// called `bash` for `Bash`, and the vendor refused it). The sidecar reads the
// transcript, which names no tool list, so its copy of the same unit arrives
// unmarked. On 2026-11-27 the sidecar's start landed 650ms after the shim's
// and superseded it whole: the row read as a tool the schema has yet to
// model, and the daemon recorded the refused call at WARN. A unit's
// not-offered fact therefore sticks the way its first turn stamp does
// (carryStoredStamps): once any write of the unit stated it, every later
// write of the unit states it, and so does the conclusion the store re-lands
// after a late write (concludedAfter).

// unmodeledNotOffered reports whether ACT is an unmodeled call's start or
// failure stating that the session does not offer its tool. No other frame
// of an unmodeled unit can state it: a refused call never succeeds, and a
// progress beat names no tool.
func unmodeledNotOffered(act *conversationv1.AgentActivity) bool {
	unmodeled := act.GetUnmodeled()
	return unmodeled.GetStart().GetNotOffered() || unmodeled.GetFailure().GetNotOffered()
}

// markNotOffered states on ACT, an unmodeled start or failure, that the
// session does not offer its tool. It reports whether ACT is such a frame and
// did not already state it, which is when the caller must re-serialize.
func markNotOffered(act *conversationv1.AgentActivity) bool {
	unmodeled := act.GetUnmodeled()
	switch {
	case unmodeled.GetStart() != nil && !unmodeled.GetStart().GetNotOffered():
		unmodeled.GetStart().NotOffered = true
		return true
	case unmodeled.GetFailure() != nil && !unmodeled.GetFailure().GetNotOffered():
		unmodeled.GetFailure().NotOffered = true
		return true
	default:
		return false
	}
}

// pageLineActivity is the activity a page line's agent frame carries, nil for
// every other line.
func pageLineActivity(line *storev1.StorePageLine) *conversationv1.AgentActivity {
	return line.GetAgentItem().GetAgentFrame().GetUpdate().GetActivity()
}

// carryNotOffered states on R the not-offered fact PRIOR, the row R
// supersedes, holds for their unit, and re-serializes R's frame when it did.
func (d *DB) carryNotOffered(fields logging.Fields, r *routed, prior *storedRow) error {
	if prior == nil || r.kind != kindPageLine || prior.kind != kindPageLine {
		return nil
	}
	incoming := pageLineActivity(r.pageLine)
	if incoming.GetUnmodeled() == nil || unmodeledNotOffered(incoming) {
		return nil
	}
	stored := &storev1.StoreEntry{}
	if err := proto.Unmarshal(prior.frame, stored); err != nil {
		return storagef(err, "the stored frame of row %q cannot be decoded to read whether its call was to a tool the session does not offer", r.upsertKey)
	}
	if !unmodeledNotOffered(pageLineActivity(stored.GetAgentUpdate().GetServeableFrame())) || !markNotOffered(incoming) {
		return nil
	}
	frame, err := proto.Marshal(r.entry)
	if err != nil {
		return storagef(err, "re-serializing row %q with its call marked as to a tool the session does not offer", r.upsertKey)
	}
	r.frame = frame
	d.log.LogVerbose(fields, "the row keeps its call marked as to a tool the session does not offer, which this write's producer could not know entries_index={entries_index}", logging.Values{"entries_index": r.index})
	return nil
}
