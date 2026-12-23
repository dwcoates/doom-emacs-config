package drain

import (
	"reflect"
	"testing"
	"time"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

func TestEncodeReasonRoundTripsTheOperatorNote(t *testing.T) {
	// Arrange
	reason := &zettelv1.DrainReason{
		Kind: &zettelv1.DrainReason_Operator{
			Operator: &zettelv1.DrainReasonOperator{Note: "swapping the disk"},
		},
	}

	// Act
	encoded, err := EncodeReason(reason)
	if err != nil {
		t.Fatalf("EncodeReason: %v", err)
	}
	decoded, err := DecodeReason(encoded)

	// Assert
	if err != nil {
		t.Fatalf("DecodeReason: %v", err)
	}
	if decoded.GetOperator().GetNote() != "swapping the disk" {
		t.Fatalf("note = %q, want the operator's own sentence back", decoded.GetOperator().GetNote())
	}
}

func TestEncodeReasonRefusesAnArmlessReason(t *testing.T) {
	// Arrange
	reason := &zettelv1.DrainReason{}

	// Act
	_, err := EncodeReason(reason)

	// Assert
	if err == nil {
		t.Fatalf("EncodeReason accepted a reason with no arm")
	}
}

func TestEncodeReasonRefusesABlankOperatorNote(t *testing.T) {
	// Arrange
	reason := &zettelv1.DrainReason{
		Kind: &zettelv1.DrainReason_Operator{Operator: &zettelv1.DrainReasonOperator{}},
	}

	// Act
	_, err := EncodeReason(reason)

	// Assert
	if err == nil {
		t.Fatalf("EncodeReason accepted a blank operator note")
	}
}

func TestDecodeReasonRefusesAStoredRowThatNamesNoArm(t *testing.T) {
	// Arrange
	stored := "{}"

	// Act
	_, err := DecodeReason(stored)

	// Assert
	if err == nil {
		t.Fatalf("DecodeReason accepted a stored reason naming no arm")
	}
}

func TestScheduleIDIsStableAcrossReadsOfTheSameSchedule(t *testing.T) {
	// Arrange
	s := wsm.DrainSchedule{Reason: "{}", Deadline: instant.Add(time.Hour), SetAt: instant}

	// Act
	first, second := ScheduleID(s), ScheduleID(s)

	// Assert
	if first != second || first == "" {
		t.Fatalf("schedule id = %q then %q, want one stable non-empty id", first, second)
	}
}

func TestScheduleIDDistinguishesTwoSchedules(t *testing.T) {
	// Arrange
	earlier := wsm.DrainSchedule{SetAt: instant}
	later := wsm.DrainSchedule{SetAt: instant.Add(time.Second)}

	// Act
	got := ScheduleID(earlier) == ScheduleID(later)

	// Assert
	if got {
		t.Fatalf("two schedules put in force at different instants share an id")
	}
}

func TestReasonFieldsNamesTheArm(t *testing.T) {
	tests := []struct {
		name   string
		reason *zettelv1.DrainReason
		want   dlog.Context
	}{
		{
			name:   "deploy",
			reason: &zettelv1.DrainReason{Kind: &zettelv1.DrainReason_Deploy{Deploy: &zettelv1.DrainReasonDeploy{}}},
			want:   dlog.Context{"reason": "deploy"},
		},
		{
			name:   "maintenance",
			reason: &zettelv1.DrainReason{Kind: &zettelv1.DrainReason_Maintenance{Maintenance: &zettelv1.DrainReasonMaintenance{}}},
			want:   dlog.Context{"reason": "maintenance"},
		},
		{
			name: "operator, with its note",
			reason: &zettelv1.DrainReason{Kind: &zettelv1.DrainReason_Operator{
				Operator: &zettelv1.DrainReasonOperator{Note: "swapping the disk"},
			}},
			want: dlog.Context{"reason": "operator", "note": "swapping the disk"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange / Act
			got := reasonFields(tt.reason)
			// Assert
			if !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("reasonFields = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestReasonFieldsPanicsOnAnArmlessReason(t *testing.T) {
	// Arrange: every caller has already refused or failed to decode such a
	// reason, so one reaching here is a broken invariant.
	defer func() {
		if recover() == nil {
			t.Fatal("reasonFields of an armless reason did not panic")
		}
	}()
	// Act
	reasonFields(&zettelv1.DrainReason{})
}
