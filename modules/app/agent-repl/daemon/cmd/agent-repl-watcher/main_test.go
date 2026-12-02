package main

import (
	"context"
	"encoding/hex"
	"errors"
	"testing"

	"agentrepl/logging/buildreport"
	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/hotspotpace"
)

func TestNewNonceIsSixteenHexDigitsAndFresh(t *testing.T) {
	// Act
	first, err1 := newNonce()
	second, err2 := newNonce()

	// Assert
	if err1 != nil || err2 != nil || len(first) != 16 || first == second {
		t.Fatalf("newNonce = %q, %q (%v, %v)", first, second, err1, err2)
	}
	if _, err := hex.DecodeString(first); err != nil {
		t.Fatalf("%q is not hex: %v", first, err)
	}
}

func TestTheServiceIsTheWatchersOwn(t *testing.T) {
	// Assert: the shared steps (servicemain) name this service.
	if service.Program != "agent-repl-watcher" || service.Op != "watcher.service" || service.HolderSocket != holderSocketName || service.Build != buildreport.ServiceWatcher {
		t.Fatalf("service = %+v", service)
	}
}

func TestWifiSocketDefault(t *testing.T) {
	tests := []struct {
		name, env, want string
	}{
		{"the environment's", "/tmp/w.sock", "/tmp/w.sock"},
		{"the service's own under HOME", "", "/home/u/.cache/agent-repl/sock/persistent-wifi.sock"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := wifiSocketDefault(tt.env, "/home/u")

			// Assert
			if got != tt.want {
				t.Fatalf("wifiSocketDefault() = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestHotspotStandingMovesThePace(t *testing.T) {
	tests := []struct {
		name     string
		standing *persistentwifiv1.PersistentWifiState
		want     bool
	}{
		{"on the hotspot", &persistentwifiv1.PersistentWifiState{OnHotspot: &persistentwifiv1.PersistentWifiOnHotspot{}}, true},
		{"off it", &persistentwifiv1.PersistentWifiState{}, false},
		{"the service unreachable", &persistentwifiv1.PersistentWifiState{ServiceUnreachable: &persistentwifiv1.PersistentWifiServiceUnreachable{Detail: "down"}}, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			pace := hotspotpace.New(dlog.NewTestLogger())
			pace.Set(!tt.want)

			// Act
			hotspotStanding(pace)(tt.standing)

			// Assert
			if pace.On() != tt.want {
				t.Fatalf("pace on the hotspot = %v, want %v", pace.On(), tt.want)
			}
		})
	}
}

func TestFollowStandingEndsAloneOnAFailureAndRecordsIt(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	run := followStanding(func(context.Context) error { return errors.New("no socket") }, log)

	// Act
	err := run(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("the loop = %v, want nil so the service keeps serving", err)
	}
	recs := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: op})
	if len(recs) != 1 || recs[0].Context["cause"] != "no socket" {
		t.Fatalf("records = %v, want one ERROR naming the cause", recs)
	}
}

func TestFollowStandingEndingWithItsContextRecordsNothing(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	run := followStanding(func(context.Context) error { return nil }, log)

	// Act
	err := run(context.Background())

	// Assert
	if err != nil || len(log.Records()) != 0 {
		t.Fatalf("the loop = %v with records %v, want nil and none", err, log.Records())
	}
}
