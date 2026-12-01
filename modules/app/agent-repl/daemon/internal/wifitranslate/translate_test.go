package wifitranslate

import (
	"testing"

	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"
)

// reencode answers what the service's message decodes to as the daemon's
// message: the two packages share field numbers, so the wire form of one is a
// valid form of the other, which makes it the expected value of a one to one
// translation.
func reencode(t *testing.T, from proto.Message, into proto.Message) proto.Message {
	t.Helper()
	wire, err := proto.Marshal(from)
	if err != nil {
		t.Fatalf("marshal %T: %v", from, err)
	}
	if err := proto.Unmarshal(wire, into); err != nil {
		t.Fatalf("unmarshal into %T: %v", into, err)
	}
	return into
}

func name(s string) *string { return &s }

func TestRequestToServiceTranslatesEveryAction(t *testing.T) {
	tests := []struct {
		name string
		in   *agentreplv1.UpdatePersistentWifiModeRequest
		want *persistentwifiv1.UpdatePersistentWifiModeRequest
	}{
		{"on", &agentreplv1.UpdatePersistentWifiModeRequest{Action: &agentreplv1.UpdatePersistentWifiModeRequest_On{On: &agentreplv1.UpdatePersistentWifiModeOn{}}},
			&persistentwifiv1.UpdatePersistentWifiModeRequest{Action: &persistentwifiv1.UpdatePersistentWifiModeRequest_On{On: &persistentwifiv1.UpdatePersistentWifiModeOn{}}}},
		{"off", &agentreplv1.UpdatePersistentWifiModeRequest{Action: &agentreplv1.UpdatePersistentWifiModeRequest_Off{Off: &agentreplv1.UpdatePersistentWifiModeOff{}}},
			&persistentwifiv1.UpdatePersistentWifiModeRequest{Action: &persistentwifiv1.UpdatePersistentWifiModeRequest_Off{Off: &persistentwifiv1.UpdatePersistentWifiModeOff{}}}},
		{"toggle", &agentreplv1.UpdatePersistentWifiModeRequest{Action: &agentreplv1.UpdatePersistentWifiModeRequest_Toggle{Toggle: &agentreplv1.UpdatePersistentWifiModeToggle{}}},
			&persistentwifiv1.UpdatePersistentWifiModeRequest{Action: &persistentwifiv1.UpdatePersistentWifiModeRequest_Toggle{Toggle: &persistentwifiv1.UpdatePersistentWifiModeToggle{}}}},
		{"no action stays no action, for the service's validator to refuse", &agentreplv1.UpdatePersistentWifiModeRequest{}, &persistentwifiv1.UpdatePersistentWifiModeRequest{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := RequestToService(tt.in)

			// Assert
			if err != nil {
				t.Fatalf("RequestToService: %v", err)
			}
			if !proto.Equal(got, tt.want) {
				t.Fatalf("got %v, want %v", got, tt.want)
			}
			if !proto.Equal(reencode(t, got, &agentreplv1.UpdatePersistentWifiModeRequest{}), tt.in) {
				t.Fatalf("the translation does not round-trip the wire form of %v", tt.in)
			}
		})
	}
}

func hotspot(o interface{}) *persistentwifiv1.UpdatePersistentWifiModeHotspot {
	h := &persistentwifiv1.UpdatePersistentWifiModeHotspot{}
	switch v := o.(type) {
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_Joined:
		h.Outcome = v
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_AlreadyJoined:
		h.Outcome = v
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_Left:
		h.Outcome = v
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_NotOnHotspot:
		h.Outcome = v
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_NetworkUnreadable:
		h.Outcome = v
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_NoWifiInterface:
		h.Outcome = v
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_Failed:
		h.Outcome = v
	}
	return h
}

func TestResponseFromServiceTranslatesEveryOutcome(t *testing.T) {
	success := func(s *persistentwifiv1.UpdatePersistentWifiModeSuccess) *persistentwifiv1.UpdatePersistentWifiModeResponse {
		return &persistentwifiv1.UpdatePersistentWifiModeResponse{Result: &persistentwifiv1.UpdatePersistentWifiModeResponse_Success{Success: s}}
	}
	failure := func(c *persistentwifiv1.UpdatePersistentWifiModeError) *persistentwifiv1.UpdatePersistentWifiModeResponse {
		return &persistentwifiv1.UpdatePersistentWifiModeResponse{Result: &persistentwifiv1.UpdatePersistentWifiModeResponse_Error{Error: c}}
	}
	tests := []struct {
		name string
		in   *persistentwifiv1.UpdatePersistentWifiModeResponse
	}{
		{"an empty response", &persistentwifiv1.UpdatePersistentWifiModeResponse{}},
		{"an error with no cause", failure(&persistentwifiv1.UpdatePersistentWifiModeError{})},
		{"power settings refused", failure(&persistentwifiv1.UpdatePersistentWifiModeError{Cause: &persistentwifiv1.UpdatePersistentWifiModeError_PowerSettingsRefused{PowerSettingsRefused: &persistentwifiv1.UpdatePersistentWifiModePowerSettingsRefused{Detail: "sudo: a password is required"}}})},
		{"mode unreadable", failure(&persistentwifiv1.UpdatePersistentWifiModeError{Cause: &persistentwifiv1.UpdatePersistentWifiModeError_ModeUnreadable{ModeUnreadable: &persistentwifiv1.UpdatePersistentWifiModeModeUnreadable{Detail: "pmset unreadable"}}})},
		{"a success carrying only the standing", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{State: &persistentwifiv1.PersistentWifiState{}})},
		{"hotspot joined", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Hotspot: hotspot(&persistentwifiv1.UpdatePersistentWifiModeHotspot_Joined{Joined: &persistentwifiv1.UpdatePersistentWifiModeHotspotJoined{NetworkName: "phone"}})})},
		{"hotspot already joined", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Hotspot: hotspot(&persistentwifiv1.UpdatePersistentWifiModeHotspot_AlreadyJoined{AlreadyJoined: &persistentwifiv1.UpdatePersistentWifiModeHotspotAlreadyJoined{NetworkName: "phone"}})})},
		{"hotspot left", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Hotspot: hotspot(&persistentwifiv1.UpdatePersistentWifiModeHotspot_Left{Left: &persistentwifiv1.UpdatePersistentWifiModeHotspotLeft{NetworkName: "phone"}})})},
		{"hotspot not on hotspot", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Hotspot: hotspot(&persistentwifiv1.UpdatePersistentWifiModeHotspot_NotOnHotspot{NotOnHotspot: &persistentwifiv1.UpdatePersistentWifiModeHotspotNotOnHotspot{}})})},
		{"hotspot network unreadable", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Hotspot: hotspot(&persistentwifiv1.UpdatePersistentWifiModeHotspot_NetworkUnreadable{NetworkUnreadable: &persistentwifiv1.UpdatePersistentWifiModeHotspotNetworkUnreadable{}})})},
		{"hotspot no wifi interface", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Hotspot: hotspot(&persistentwifiv1.UpdatePersistentWifiModeHotspot_NoWifiInterface{NoWifiInterface: &persistentwifiv1.UpdatePersistentWifiModeHotspotNoWifiInterface{}})})},
		{"hotspot failed", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Hotspot: hotspot(&persistentwifiv1.UpdatePersistentWifiModeHotspot_Failed{Failed: &persistentwifiv1.UpdatePersistentWifiModeHotspotFailed{NetworkName: "phone", Detail: "timed out"}})})},
		{"hotspot with no outcome", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Hotspot: &persistentwifiv1.UpdatePersistentWifiModeHotspot{}})},
		{"display failed", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Display: &persistentwifiv1.UpdatePersistentWifiModeDisplay{Outcome: &persistentwifiv1.UpdatePersistentWifiModeDisplay_Failed{Failed: &persistentwifiv1.UpdatePersistentWifiModeDisplayFailed{Detail: "no display"}}}})},
		{"display unchanged", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Display: &persistentwifiv1.UpdatePersistentWifiModeDisplay{Outcome: &persistentwifiv1.UpdatePersistentWifiModeDisplay_Unchanged{Unchanged: &persistentwifiv1.UpdatePersistentWifiModeDisplayUnchanged{}}}})},
		{"display slept", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Display: &persistentwifiv1.UpdatePersistentWifiModeDisplay{Outcome: &persistentwifiv1.UpdatePersistentWifiModeDisplay_Slept{Slept: &persistentwifiv1.UpdatePersistentWifiModeDisplaySlept{}}}})},
		{"display woke", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Display: &persistentwifiv1.UpdatePersistentWifiModeDisplay{Outcome: &persistentwifiv1.UpdatePersistentWifiModeDisplay_Woke{Woke: &persistentwifiv1.UpdatePersistentWifiModeDisplayWoke{}}}})},
		{"display with no outcome", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{Display: &persistentwifiv1.UpdatePersistentWifiModeDisplay{}})},
		{"energy low power", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{EnergyMode: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode{Outcome: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode_LowPower{LowPower: &persistentwifiv1.UpdatePersistentWifiModeEnergyModeLowPower{}}}})},
		{"energy failed", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{EnergyMode: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode{Outcome: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode_Failed{Failed: &persistentwifiv1.UpdatePersistentWifiModeEnergyModeFailed{Detail: "pmset refused"}}}})},
		{"energy restored", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{EnergyMode: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode{Outcome: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode_Restored{Restored: &persistentwifiv1.UpdatePersistentWifiModeEnergyModeRestored{PowerMode: "automatic"}}}})},
		{"energy unchanged", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{EnergyMode: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode{Outcome: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode_Unchanged{Unchanged: &persistentwifiv1.UpdatePersistentWifiModeEnergyModeUnchanged{}}}})},
		{"energy high power held", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{EnergyMode: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode{Outcome: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode_HighPowerHeld{HighPowerHeld: &persistentwifiv1.UpdatePersistentWifiModeEnergyModeHighPowerHeld{}}}})},
		{"energy with no outcome", success(&persistentwifiv1.UpdatePersistentWifiModeSuccess{EnergyMode: &persistentwifiv1.UpdatePersistentWifiModeEnergyMode{}})},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ResponseFromService(tt.in)

			// Assert
			if err != nil {
				t.Fatalf("ResponseFromService: %v", err)
			}
			if want := reencode(t, tt.in, &agentreplv1.UpdatePersistentWifiModeResponse{}); !proto.Equal(got, want) {
				t.Fatalf("got %v, want %v", got, want)
			}
		})
	}
}

func TestStateFromServiceTranslatesEveryArm(t *testing.T) {
	st := func(f func(*persistentwifiv1.PersistentWifiState)) *persistentwifiv1.PersistentWifiState {
		s := &persistentwifiv1.PersistentWifiState{}
		f(s)
		return s
	}
	tests := []struct {
		name string
		in   *persistentwifiv1.PersistentWifiState
	}{
		{"nothing read", &persistentwifiv1.PersistentWifiState{}},
		{"joined with a name", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.Wifi = &persistentwifiv1.PersistentWifiState_Joined{Joined: &persistentwifiv1.PersistentWifiJoined{NetworkName: name("phone")}}
		})},
		{"joined with the name withheld", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.Wifi = &persistentwifiv1.PersistentWifiState_Joined{Joined: &persistentwifiv1.PersistentWifiJoined{}}
		})},
		{"not joined", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.Wifi = &persistentwifiv1.PersistentWifiState_NotJoined{NotJoined: &persistentwifiv1.PersistentWifiNotJoined{}}
		})},
		{"mode on", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.Mode = &persistentwifiv1.PersistentWifiState_On{On: &persistentwifiv1.PersistentWifiModeOn{}}
		})},
		{"mode off", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.Mode = &persistentwifiv1.PersistentWifiState_Off{Off: &persistentwifiv1.PersistentWifiModeOff{}}
		})},
		{"lid open", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.Lid = &persistentwifiv1.PersistentWifiState_LidOpen{LidOpen: &persistentwifiv1.PersistentWifiLidOpen{}}
		})},
		{"lid closed", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.Lid = &persistentwifiv1.PersistentWifiState_LidClosed{LidClosed: &persistentwifiv1.PersistentWifiLidClosed{}}
		})},
		{"no lid", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.Lid = &persistentwifiv1.PersistentWifiState_NoLid{NoLid: &persistentwifiv1.PersistentWifiNoLid{}}
		})},
		{"lid unwatched", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.Lid = &persistentwifiv1.PersistentWifiState_LidUnwatched{LidUnwatched: &persistentwifiv1.PersistentWifiLidUnwatched{Detail: "no iokit"}}
		})},
		{"quiet with the display asleep and frozen apps", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.Quiet = &persistentwifiv1.PersistentWifiQuiet{
				FrozenApps: []*persistentwifiv1.PersistentWifiFrozenApp{{Name: "Google Chrome", Processes: 7}, {Name: "Slack", Processes: 3}},
				Display:    &persistentwifiv1.PersistentWifiQuiet_DisplayAsleep{DisplayAsleep: &persistentwifiv1.PersistentWifiQuietDisplayAsleep{}},
			}
		})},
		{"quiet with the display awake", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.Quiet = &persistentwifiv1.PersistentWifiQuiet{Display: &persistentwifiv1.PersistentWifiQuiet_DisplayAwake{DisplayAwake: &persistentwifiv1.PersistentWifiQuietDisplayAwake{Detail: "pmset failed"}}}
		})},
		{"quiet with nothing frozen and no display", st(func(s *persistentwifiv1.PersistentWifiState) { s.Quiet = &persistentwifiv1.PersistentWifiQuiet{} })},
		{"service unreachable", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.ServiceUnreachable = &persistentwifiv1.PersistentWifiServiceUnreachable{Detail: "not yet answered"}
		})},
		{"ac hold over a stored choice of off", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.AcHold = &persistentwifiv1.PersistentWifiAcHold{StoredOn: false}
		})},
		{"ac hold over a stored choice of on", st(func(s *persistentwifiv1.PersistentWifiState) {
			s.AcHold = &persistentwifiv1.PersistentWifiAcHold{StoredOn: true}
		})},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := StateFromService(tt.in)

			// Assert
			if err != nil {
				t.Fatalf("StateFromService: %v", err)
			}
			if want := reencode(t, tt.in, &agentreplv1.PersistentWifiState{}); !proto.Equal(got, want) {
				t.Fatalf("got %v, want %v", got, want)
			}
		})
	}
}

func TestStateFromServiceOfNothingIsNothing(t *testing.T) {
	// Act
	got, err := StateFromService(nil)

	// Assert
	if err != nil || got != nil {
		t.Fatalf("got %v, %v, want nil, nil", got, err)
	}
}

// TestEveryTranslatedMessageHasTheSameShapeInBothPackages is the check that
// the one to one translation stays one to one: for each message the daemon
// translates, the service's and the daemon's messages declare the same fields
// (numbers, names, kinds, and the oneof each belongs to), and each message
// reached through a field has its counterpart checked in turn. A field added
// to one package and not the other fails here, rather than being dropped.
func TestEveryTranslatedMessageHasTheSameShapeInBothPackages(t *testing.T) {
	roots := []struct {
		daemon  protoreflect.MessageDescriptor
		service protoreflect.MessageDescriptor
	}{
		{(&agentreplv1.UpdatePersistentWifiModeRequest{}).ProtoReflect().Descriptor(), (&persistentwifiv1.UpdatePersistentWifiModeRequest{}).ProtoReflect().Descriptor()},
		{(&agentreplv1.UpdatePersistentWifiModeResponse{}).ProtoReflect().Descriptor(), (&persistentwifiv1.UpdatePersistentWifiModeResponse{}).ProtoReflect().Descriptor()},
		{(&agentreplv1.PersistentWifiState{}).ProtoReflect().Descriptor(), (&persistentwifiv1.PersistentWifiState{}).ProtoReflect().Descriptor()},
	}
	seen := map[protoreflect.FullName]bool{}
	var compare func(d, s protoreflect.MessageDescriptor)
	compare = func(d, s protoreflect.MessageDescriptor) {
		if seen[d.FullName()] {
			return
		}
		seen[d.FullName()] = true
		if d.Name() != s.Name() {
			t.Errorf("%s pairs with %s: the names differ", d.FullName(), s.FullName())
		}
		if d.Fields().Len() != s.Fields().Len() {
			t.Errorf("%s has %d fields, %s has %d", d.FullName(), d.Fields().Len(), s.FullName(), s.Fields().Len())
			return
		}
		for i := 0; i < d.Fields().Len(); i++ {
			df, sf := d.Fields().Get(i), s.Fields().ByNumber(d.Fields().Get(i).Number())
			if sf == nil {
				t.Errorf("%s.%s (field %d) has no counterpart in %s", d.FullName(), df.Name(), df.Number(), s.FullName())
				continue
			}
			if df.Name() != sf.Name() || df.Kind() != sf.Kind() || df.Cardinality() != sf.Cardinality() ||
				df.HasPresence() != sf.HasPresence() || (df.ContainingOneof() == nil) != (sf.ContainingOneof() == nil) {
				t.Errorf("%s.%s and %s.%s differ in name, kind, cardinality or oneof", d.FullName(), df.Name(), s.FullName(), sf.Name())
			}
			if df.Kind() == protoreflect.MessageKind {
				compare(df.Message(), sf.Message())
			}
		}
	}
	for _, r := range roots {
		compare(r.daemon, r.service)
	}
	if len(seen) < 30 {
		t.Fatalf("the shape check reached only %d messages: it walks nothing", len(seen))
	}
}
