package runtimemetrics

import (
	"errors"
	"math"
	"testing"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
)

func TestValidateEditorMemory(t *testing.T) {
	tests := []struct {
		name    string
		window  *agentreplv1.ReportedEditorMemory
		want    EditorMemory
		invalid bool
	}{
		{name: "a window with collections", window: &agentreplv1.ReportedEditorMemory{Collections: 3, CollectionSeconds: 0.6, AllocatedBytes: 50 << 20}, want: EditorMemory{Collections: 3, CollectionSeconds: 0.6, AllocatedBytes: 50 << 20}},
		{name: "a quiet window", window: &agentreplv1.ReportedEditorMemory{}, want: EditorMemory{}},
		{name: "negative seconds", window: &agentreplv1.ReportedEditorMemory{Collections: 1, CollectionSeconds: -0.1}, invalid: true},
		{name: "NaN seconds", window: &agentreplv1.ReportedEditorMemory{Collections: 1, CollectionSeconds: math.NaN()}, invalid: true},
		{name: "infinite seconds", window: &agentreplv1.ReportedEditorMemory{Collections: 1, CollectionSeconds: math.Inf(1)}, invalid: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ValidateEditorMemory(tt.window)

			// Assert
			if tt.invalid {
				if !errors.Is(err, ErrInvalidLatency) {
					t.Fatalf("ValidateEditorMemory = %+v, %v; want ErrInvalidLatency", got, err)
				}
				return
			}
			if err != nil || got != tt.want {
				t.Fatalf("ValidateEditorMemory = %+v, %v; want %+v", got, err, tt.want)
			}
		})
	}
}

func TestEditorMemoryWindowsAreServedAsCounters(t *testing.T) {
	// Arrange
	s, _ := openSurface(t)

	// Act
	s.ObserveEditorMemory(EditorMemory{Collections: 4, CollectionSeconds: 0.5, AllocatedBytes: 1000})
	s.ObserveEditorMemory(EditorMemory{Collections: 2, CollectionSeconds: 0.25, AllocatedBytes: 24})
	body := scrape(t, s)

	// Assert
	mustContain(t, body,
		`agentrepl_editor_gc_collections_total 6`,
		`agentrepl_editor_gc_seconds_total 0.75`,
		`agentrepl_editor_allocated_bytes_total 1024`,
	)
}

func TestTheOffSurfaceRecordsNoEditorMemory(t *testing.T) {
	// Arrange
	var s *Surface

	// Act / Assert: the off surface takes the window and records nothing.
	s.ObserveEditorMemory(EditorMemory{Collections: 1})
}
