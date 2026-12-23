package main

import (
	"testing"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/hotspotpace"
	"zettel/daemon/internal/viewquiet"
)

type recordingTopbar struct {
	took []*zettelv1.PersistentWifiState
}

func (r *recordingTopbar) SetPersistentWifi(s *zettelv1.PersistentWifiState) {
	r.took = append(r.took, s)
}

func TestWifiStandingReceiverMovesTheViewGateWithTheQuietStateAndHandsTheChipEveryStanding(t *testing.T) {
	quiet := &zettelv1.PersistentWifiState{Quiet: &zettelv1.PersistentWifiQuiet{}}
	open := &zettelv1.PersistentWifiState{}
	unreachable := &zettelv1.PersistentWifiState{ServiceUnreachable: &zettelv1.PersistentWifiServiceUnreachable{Detail: "down"}}
	tests := []struct {
		name      string
		standings []*zettelv1.PersistentWifiState
		wantQuiet bool
	}{
		{"a quiet standing stops the views", []*zettelv1.PersistentWifiState{quiet}, true},
		{"a standing without the quiet state lifts them", []*zettelv1.PersistentWifiState{quiet, open}, false},
		{"an unreachable service lifts them, since nothing holds the machine quiet", []*zettelv1.PersistentWifiState{quiet, unreachable}, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			gate := viewquiet.New(nil)
			topbar := &recordingTopbar{}
			receive := wifiStandingReceiver(gate, hotspotpace.New(dlog.NewTestLogger()), topbar)

			// Act
			for _, s := range tt.standings {
				receive(s)
			}

			// Assert
			if gate.Quiet() != tt.wantQuiet {
				t.Fatalf("gate quiet = %v, want %v", gate.Quiet(), tt.wantQuiet)
			}
			if len(topbar.took) != len(tt.standings) || topbar.took[len(topbar.took)-1] != tt.standings[len(tt.standings)-1] {
				t.Fatalf("the chip took %v, want every standing in order", topbar.took)
			}
		})
	}
}

func TestWifiStandingReceiverMovesTheHotspotPace(t *testing.T) {
	onHotspot := &zettelv1.PersistentWifiState{OnHotspot: &zettelv1.PersistentWifiOnHotspot{}}
	off := &zettelv1.PersistentWifiState{}
	unreachable := &zettelv1.PersistentWifiState{ServiceUnreachable: &zettelv1.PersistentWifiServiceUnreachable{Detail: "down"}}
	tests := []struct {
		name      string
		standings []*zettelv1.PersistentWifiState
		wantOn    bool
	}{
		{"a standing on the hotspot slows the pace", []*zettelv1.PersistentWifiState{onHotspot}, true},
		{"a standing off the hotspot restores it", []*zettelv1.PersistentWifiState{onHotspot, off}, false},
		{"an unreachable service restores it", []*zettelv1.PersistentWifiState{onHotspot, unreachable}, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			pace := hotspotpace.New(dlog.NewTestLogger())
			receive := wifiStandingReceiver(viewquiet.New(nil), pace, &recordingTopbar{})

			// Act
			for _, s := range tt.standings {
				receive(s)
			}

			// Assert
			if pace.On() != tt.wantOn {
				t.Fatalf("pace on the hotspot = %v, want %v", pace.On(), tt.wantOn)
			}
		})
	}
}
