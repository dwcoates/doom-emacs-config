package workspace

import (
	"context"
	"errors"
	"fmt"
	"testing"

	workspacev1 "zettel/proto/workspace/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

func TestFileIntoSpaceFilesTheWorkspaceAndTellsNobody(t *testing.T) {
	// Arrange
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())
	space := ids.WorkspaceID("ws-sidebar")
	f.db.fileLead = space

	// Act
	err := f.verbs.FileIntoSpace(context.Background(), ws.ID, wsm.Filing{Space: &space})

	// Assert
	if err != nil || len(f.db.filings) != 1 || *f.db.filings[0].Space != space {
		t.Fatalf("FileIntoSpace = %v, filings %+v; want one filing into %q", err, f.db.filings, space)
	}
	if len(f.queue.submissions) != 0 {
		t.Fatalf("submissions %+v, want no notice", f.queue.submissions)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info", Operation: opFileIntoSpace,
		Message: "filed the workspace into its space; its merge lands where it did"}); !ok {
		t.Fatalf("records = %+v, want the filing at INFO", f.log.logger.Records())
	}
}

func TestFileIntoSpaceRefusals(t *testing.T) {
	tests := []struct {
		name    string
		err     error
		wantArm string
	}{
		{name: "a lead", err: fmt.Errorf("wrapped: %w", wsm.ErrLeadsASpace), wantArm: ArmLeadsASpace},
		{name: "the merge queue's space", err: wsm.ErrMergeQueueSpace, wantArm: ArmMergeQueueSpace},
		{name: "a subsection's name taken", err: &wsm.SubsectionExistsError{Lead: "ws-sidebar", Name: "Sidebar"}, wantArm: ArmSubsectionExists},
		{name: "a space of another repository", err: wsm.ErrOtherRepository, wantArm: ArmUnknownParent},
		{name: "a forget raced the filing", err: wsm.ErrNotFound, wantArm: ArmUnknownWorkspace},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			ws := f.workspace("w1", t.TempDir())
			space := ids.WorkspaceID("ws-sidebar")
			f.db.fileErr = tt.err

			// Act
			err := f.verbs.FileIntoSpace(context.Background(), ws.ID, wsm.Filing{Space: &space})

			// Assert
			if refusal, ok := AsRefusal(err); !ok || refusal.Arm != tt.wantArm {
				t.Fatalf("FileIntoSpace = %v, want the %s refusal", err, tt.wantArm)
			}
		})
	}
}

func TestFileIntoSpaceSubsectionExistsNamesTheSubsection(t *testing.T) {
	// Arrange
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())
	f.db.fileErr = &wsm.SubsectionExistsError{Lead: "ws-sidebar", Name: "Sidebar"}

	// Act
	err := f.verbs.FileIntoSpace(context.Background(), ws.ID, wsm.Filing{NewSubsection: "Sidebar"})

	// Assert
	refusal, ok := AsRefusal(err)
	ref, isRef := refusal.Fields["subsection"].(*workspacev1.WorkspaceRef)
	if !ok || !isRef || ref.GetId() != "ws-sidebar" {
		t.Fatalf("FileIntoSpace = %v, want the refusal naming the standing subsection", err)
	}
}

func TestFileIntoSpaceThatFailsIsRecorded(t *testing.T) {
	// Arrange
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())
	cause := errors.New("disk I/O error")
	f.db.fileErr = cause

	// Act
	err := f.verbs.FileIntoSpace(context.Background(), ws.ID, wsm.Filing{NewSubsection: "Spaces"})

	// Assert
	if !errors.Is(err, cause) {
		t.Fatalf("FileIntoSpace = %v, want the cause", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opFileIntoSpace,
		Message: "could not file the workspace into its space"}); !ok {
		t.Fatalf("records = %+v, want the failure at ERROR", f.log.logger.Records())
	}
}
