package runtimemetrics

import (
	"errors"
	"math"
	"testing"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/restarttiming"
)

func TestValidateEditorStartupAnswersTheMilestonesObservation(t *testing.T) {
	spawned := &zettelv1.ReportedEditorStartup_Spawned{Spawned: &zettelv1.EditorStartupDaemonSpawned{}}
	running := &zettelv1.ReportedEditorStartup_Running{Running: &zettelv1.EditorStartupDaemonRunning{}}
	tests := []struct {
		name      string
		milestone zettelv1.EditorStartupMilestone
		daemon    any
		phase     string
		cause     string
	}{
		{"init from a spawned daemon", zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_INIT, spawned, "init", "spawned"},
		{"linked to a running daemon", zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_DAEMON_LINKED, running, "daemon_linked", "running"},
		{"the first tab", zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_FIRST_TAB, running, "first_tab", "running"},
		{"every tab", zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_ALL_TABS, spawned, "all_tabs", "spawned"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			m := &zettelv1.ReportedEditorStartup{Milestone: tt.milestone, SecondsSinceProcessStart: 4.5}
			switch d := tt.daemon.(type) {
			case *zettelv1.ReportedEditorStartup_Spawned:
				m.Daemon = d
			case *zettelv1.ReportedEditorStartup_Running:
				m.Daemon = d
			}

			// Act
			o, err := ValidateEditorStartup(m)

			// Assert
			if err != nil || o.Restart() != restarttiming.EditorStart || o.Phase() != tt.phase || o.Cause() != tt.cause ||
				o.Seconds() != 4.5 || o.Workspace() != "" || o.Outcome() != restarttiming.OK {
				t.Fatalf("ValidateEditorStartup = %+v, %v; want editor_start %s/%s at 4.5s", o, err, tt.phase, tt.cause)
			}
		})
	}
}

func TestValidateEditorStartupRefusesAMalformedMilestone(t *testing.T) {
	spawned := &zettelv1.ReportedEditorStartup_Spawned{Spawned: &zettelv1.EditorStartupDaemonSpawned{}}
	init := zettelv1.EditorStartupMilestone_EDITOR_STARTUP_MILESTONE_INIT
	tests := []struct {
		name string
		m    *zettelv1.ReportedEditorStartup
	}{
		{"an unspecified milestone", &zettelv1.ReportedEditorStartup{Daemon: spawned, SecondsSinceProcessStart: 1}},
		{"no daemon arm", &zettelv1.ReportedEditorStartup{Milestone: init, SecondsSinceProcessStart: 1}},
		{"a negative time", &zettelv1.ReportedEditorStartup{Milestone: init, Daemon: spawned, SecondsSinceProcessStart: -1}},
		{"a NaN time", &zettelv1.ReportedEditorStartup{Milestone: init, Daemon: spawned, SecondsSinceProcessStart: math.NaN()}},
		{"an infinite time", &zettelv1.ReportedEditorStartup{Milestone: init, Daemon: spawned, SecondsSinceProcessStart: math.Inf(1)}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if _, err := ValidateEditorStartup(tt.m); !errors.Is(err, ErrInvalidLatency) {
				t.Fatalf("ValidateEditorStartup err = %v, want ErrInvalidLatency", err)
			}
		})
	}
}
