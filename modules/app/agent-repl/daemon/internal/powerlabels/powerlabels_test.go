package powerlabels

import (
	"errors"
	"reflect"
	"testing"

	"agent-repld/internal/dlog"

	"agentrepl/logging/hostpower"
)

type fakeSource struct {
	power     hostpower.Power
	powerErr  error
	energy    string
	energyErr error
}

func (f fakeSource) Power() (hostpower.Power, error) { return f.power, f.powerErr }
func (f fakeSource) EnergyMode() (string, error)     { return f.energy, f.energyErr }

func TestModeOf(t *testing.T) {
	tests := []struct{ name, energy, want string }{
		{"low power", "1", ModeLow},
		{"high power", "2", ModeHigh},
		{"automatic", "0", ModeStandard},
		{"a machine with no energy mode", "", ModeStandard},
		{"a value the vocabulary does not name", "7", Unknown},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := ModeOf(tt.energy)

			// Assert
			if got != tt.want {
				t.Fatalf("ModeOf(%q) = %q, want %q", tt.energy, got, tt.want)
			}
		})
	}
}

func TestWithNamesAndAppendShareOneOrder(t *testing.T) {
	// Arrange
	l := Labels{Source: "battery", Mode: ModeLow}

	// Act
	names := WithNames("restart", "phase")
	values := l.Append("deploy", "build")

	// Assert
	if want := []string{"restart", "phase", "power_source", "power_mode"}; !reflect.DeepEqual(names, want) {
		t.Fatalf("WithNames = %v, want %v", names, want)
	}
	if want := []string{"deploy", "build", "battery", "low"}; !reflect.DeepEqual(values, want) {
		t.Fatalf("Append = %v, want %v", values, want)
	}
}

func TestHostRead(t *testing.T) {
	tests := []struct {
		name       string
		source     fakeSource
		want       Labels
		wantErrors []string
	}{
		{"ac and high power", fakeSource{power: hostpower.PowerAC, energy: "2"}, Labels{"ac", ModeHigh}, nil},
		{"battery and low power", fakeSource{power: hostpower.PowerBattery, energy: "1"}, Labels{"battery", ModeLow}, nil},
		{"the power source unreadable", fakeSource{powerErr: errors.New("ioreg gone"), energy: "1"}, Labels{"unknown", ModeLow}, []string{"the host's power source could not be read"}},
		{"the energy mode unreadable", fakeSource{power: hostpower.PowerAC, energyErr: errors.New("pmset timed out")}, Labels{"ac", Unknown}, []string{"the host's energy mode could not be read"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()

			// Act
			got := NewHost(tt.source, log).Read()

			// Assert
			if got != tt.want {
				t.Fatalf("Read = %+v, want %+v", got, tt.want)
			}
			for _, msg := range tt.wantErrors {
				rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: Operation, Message: msg})
				if !ok || rec.Context["read"] == "" || rec.Context["error"] == "" {
					t.Fatalf("no ERROR record %q naming its read and cause in %v", msg, log.Records())
				}
			}
		})
	}
}
