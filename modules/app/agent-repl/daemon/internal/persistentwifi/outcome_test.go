package persistentwifi

import (
	"testing"

	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"
)

func TestOutcomeArmNamesTheSetArm(t *testing.T) {
	cases := []struct {
		name string
		got  string
		want string
	}{
		{"a hotspot outcome", hotspotArm(&persistentwifiv1.UpdatePersistentWifiModeHotspot{
			Outcome: &persistentwifiv1.UpdatePersistentWifiModeHotspot_NotOnHotspot{NotOnHotspot: &persistentwifiv1.UpdatePersistentWifiModeHotspotNotOnHotspot{}},
		}), "not_on_hotspot"},
		{"an energy mode outcome", energyModeArm(&persistentwifiv1.UpdatePersistentWifiModeEnergyMode{
			Outcome: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode_Restored{Restored: &persistentwifiv1.UpdatePersistentWifiModeEnergyModeRestored{PowerMode: "2"}},
		}), "restored"},
		{"a display outcome", displayArm(&persistentwifiv1.UpdatePersistentWifiModeDisplay{
			Outcome: &persistentwifiv1.UpdatePersistentWifiModeDisplay_Slept{Slept: &persistentwifiv1.UpdatePersistentWifiModeDisplaySlept{}},
		}), "slept"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Assert.
			if tc.got != tc.want {
				t.Fatalf("arm = %q, want %q", tc.got, tc.want)
			}
		})
	}
}

func TestOutcomeArmPanicsOnAnUnsetOutcome(t *testing.T) {
	// Assert.
	defer func() {
		if recover() == nil {
			t.Fatal("outcomeArm() did not panic on an unset outcome")
		}
	}()

	// Act.
	outcomeArm(&persistentwifiv1.UpdatePersistentWifiModeDisplay{})
}

func TestOutcomeArmPanicsOnAMessageWithNoOutcome(t *testing.T) {
	// Assert.
	defer func() {
		if recover() == nil {
			t.Fatal("outcomeArm() did not panic on a message with no outcome oneof")
		}
	}()

	// Act.
	outcomeArm(&persistentwifiv1.PersistentWifiState{})
}
