package runtimemetrics

import (
	"fmt"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
)

// The editor's memory counters, each fed by the windows Emacs reports
// (agentrepl.v1.ReportedEditorMemory): how many garbage collections ran, how
// long they took together, and how many bytes the editor allocated. A
// collection's mean length over a range is the seconds counter's increase
// over the collections counter's.
const (
	EditorGCCollectionsName  = "agentrepl_editor_gc_collections_total"
	EditorGCSecondsName      = "agentrepl_editor_gc_seconds_total"
	EditorAllocatedBytesName = "agentrepl_editor_allocated_bytes_total"
)

// EditorMemory is one validated window of the editor's memory work.
type EditorMemory struct {
	Collections, AllocatedBytes uint64
	CollectionSeconds           float64
}

// ValidateEditorMemory checks one window Emacs reported. Every error wraps
// ErrInvalidLatency, the one refusal ReportLatencies answers for a malformed
// figure.
func ValidateEditorMemory(m *agentreplv1.ReportedEditorMemory) (EditorMemory, error) {
	if sec := m.GetCollectionSeconds(); !validSeconds(sec) {
		return EditorMemory{}, fmt.Errorf("%w: the editor's collections took %v seconds", ErrInvalidLatency, sec)
	}
	return EditorMemory{
		Collections:       m.GetCollections(),
		CollectionSeconds: m.GetCollectionSeconds(),
		AllocatedBytes:    m.GetAllocatedBytes(),
	}, nil
}

// ObserveEditorMemory adds one validated window to the editor's memory
// counters. The off surface records nothing.
func (s *Surface) ObserveEditorMemory(m EditorMemory) {
	if s == nil {
		return
	}
	s.latencies.observeMemory(m)
}

// observeMemory adds one window to the counters.
func (l *latencies) observeMemory(m EditorMemory) {
	l.mu.Lock()
	defer l.mu.Unlock()
	l.memory.Collections += m.Collections
	l.memory.CollectionSeconds += m.CollectionSeconds
	l.memory.AllocatedBytes += m.AllocatedBytes
}
