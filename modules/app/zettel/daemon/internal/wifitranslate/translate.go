// Package wifitranslate is the daemon's translation between the topbar's
// zettel.v1 persistent-wifi messages and persistentwifi.v1, the
// persistent-wifi service's own spelling of the same facts.
//
// The service imports no core proto package, so a change to zettel.v1
// never rebuilds, retests or redeploys it. The translation lives here, on the
// daemon's side of the wire, and is one to one: every message and every oneof
// arm of one package has exactly one counterpart in the other. A message or
// arm that has no counterpart (a service newer than this daemon, or the
// reverse) is an error naming it, never a guess.
package wifitranslate

import (
	"fmt"

	persistentwifiv1 "zettel/proto/persistentwifi/v1"
	zettelv1 "zettel/proto/zettel/v1"
)

// RequestToService translates the topbar's mode change into the service's.
func RequestToService(req *zettelv1.UpdatePersistentWifiModeRequest) (*persistentwifiv1.UpdatePersistentWifiModeRequest, error) {
	out := &persistentwifiv1.UpdatePersistentWifiModeRequest{}
	switch a := req.GetAction().(type) {
	case nil:
	case *zettelv1.UpdatePersistentWifiModeRequest_On:
		out.Action = &persistentwifiv1.UpdatePersistentWifiModeRequest_On{On: &persistentwifiv1.UpdatePersistentWifiModeOn{}}
	case *zettelv1.UpdatePersistentWifiModeRequest_Off:
		out.Action = &persistentwifiv1.UpdatePersistentWifiModeRequest_Off{Off: &persistentwifiv1.UpdatePersistentWifiModeOff{}}
	case *zettelv1.UpdatePersistentWifiModeRequest_Toggle:
		out.Action = &persistentwifiv1.UpdatePersistentWifiModeRequest_Toggle{Toggle: &persistentwifiv1.UpdatePersistentWifiModeToggle{}}
	default:
		return nil, fmt.Errorf("wifitranslate: request action %T has no persistentwifi.v1 counterpart", a)
	}
	return out, nil
}

// ResponseFromService translates the service's answer into the topbar's.
func ResponseFromService(resp *persistentwifiv1.UpdatePersistentWifiModeResponse) (*zettelv1.UpdatePersistentWifiModeResponse, error) {
	out := &zettelv1.UpdatePersistentWifiModeResponse{}
	switch r := resp.GetResult().(type) {
	case nil:
	case *persistentwifiv1.UpdatePersistentWifiModeResponse_Success:
		success, err := successFromService(r.Success)
		if err != nil {
			return nil, err
		}
		out.Result = &zettelv1.UpdatePersistentWifiModeResponse_Success{Success: success}
	case *persistentwifiv1.UpdatePersistentWifiModeResponse_Error:
		e, err := errorFromService(r.Error)
		if err != nil {
			return nil, err
		}
		out.Result = &zettelv1.UpdatePersistentWifiModeResponse_Error{Error: e}
	default:
		return nil, fmt.Errorf("wifitranslate: response result %T has no zettel.v1 counterpart", r)
	}
	return out, nil
}

func successFromService(s *persistentwifiv1.UpdatePersistentWifiModeSuccess) (*zettelv1.UpdatePersistentWifiModeSuccess, error) {
	state, err := StateFromService(s.GetState())
	if err != nil {
		return nil, err
	}
	display, err := displayFromService(s.GetDisplay())
	if err != nil {
		return nil, err
	}
	energy, err := energyFromService(s.GetEnergyMode())
	if err != nil {
		return nil, err
	}
	return &zettelv1.UpdatePersistentWifiModeSuccess{State: state, Display: display, EnergyMode: energy}, nil
}

func errorFromService(e *persistentwifiv1.UpdatePersistentWifiModeError) (*zettelv1.UpdatePersistentWifiModeError, error) {
	out := &zettelv1.UpdatePersistentWifiModeError{}
	switch c := e.GetCause().(type) {
	case nil:
	case *persistentwifiv1.UpdatePersistentWifiModeError_PowerSettingsRefused:
		out.Cause = &zettelv1.UpdatePersistentWifiModeError_PowerSettingsRefused{
			PowerSettingsRefused: &zettelv1.UpdatePersistentWifiModePowerSettingsRefused{Detail: c.PowerSettingsRefused.GetDetail()},
		}
	case *persistentwifiv1.UpdatePersistentWifiModeError_ModeUnreadable:
		out.Cause = &zettelv1.UpdatePersistentWifiModeError_ModeUnreadable{
			ModeUnreadable: &zettelv1.UpdatePersistentWifiModeModeUnreadable{Detail: c.ModeUnreadable.GetDetail()},
		}
	case *persistentwifiv1.UpdatePersistentWifiModeError_ChoiceUnkept:
		out.Cause = &zettelv1.UpdatePersistentWifiModeError_ChoiceUnkept{
			ChoiceUnkept: &zettelv1.UpdatePersistentWifiModeChoiceUnkept{Detail: c.ChoiceUnkept.GetDetail()},
		}
	default:
		return nil, fmt.Errorf("wifitranslate: error cause %T has no zettel.v1 counterpart", c)
	}
	return out, nil
}

func displayFromService(d *persistentwifiv1.UpdatePersistentWifiModeDisplay) (*zettelv1.UpdatePersistentWifiModeDisplay, error) {
	if d == nil {
		return nil, nil
	}
	out := &zettelv1.UpdatePersistentWifiModeDisplay{}
	switch o := d.GetOutcome().(type) {
	case nil:
	case *persistentwifiv1.UpdatePersistentWifiModeDisplay_Failed:
		out.Outcome = &zettelv1.UpdatePersistentWifiModeDisplay_Failed{Failed: &zettelv1.UpdatePersistentWifiModeDisplayFailed{Detail: o.Failed.GetDetail()}}
	case *persistentwifiv1.UpdatePersistentWifiModeDisplay_Unchanged:
		out.Outcome = &zettelv1.UpdatePersistentWifiModeDisplay_Unchanged{Unchanged: &zettelv1.UpdatePersistentWifiModeDisplayUnchanged{}}
	case *persistentwifiv1.UpdatePersistentWifiModeDisplay_Slept:
		out.Outcome = &zettelv1.UpdatePersistentWifiModeDisplay_Slept{Slept: &zettelv1.UpdatePersistentWifiModeDisplaySlept{}}
	case *persistentwifiv1.UpdatePersistentWifiModeDisplay_Woke:
		out.Outcome = &zettelv1.UpdatePersistentWifiModeDisplay_Woke{Woke: &zettelv1.UpdatePersistentWifiModeDisplayWoke{}}
	default:
		return nil, fmt.Errorf("wifitranslate: display outcome %T has no zettel.v1 counterpart", o)
	}
	return out, nil
}

func energyFromService(e *persistentwifiv1.UpdatePersistentWifiModeEnergyMode) (*zettelv1.UpdatePersistentWifiModeEnergyMode, error) {
	if e == nil {
		return nil, nil
	}
	out := &zettelv1.UpdatePersistentWifiModeEnergyMode{}
	switch o := e.GetOutcome().(type) {
	case nil:
	case *persistentwifiv1.UpdatePersistentWifiModeEnergyMode_LowPower:
		out.Outcome = &zettelv1.UpdatePersistentWifiModeEnergyMode_LowPower{LowPower: &zettelv1.UpdatePersistentWifiModeEnergyModeLowPower{}}
	case *persistentwifiv1.UpdatePersistentWifiModeEnergyMode_Failed:
		out.Outcome = &zettelv1.UpdatePersistentWifiModeEnergyMode_Failed{Failed: &zettelv1.UpdatePersistentWifiModeEnergyModeFailed{Detail: o.Failed.GetDetail()}}
	case *persistentwifiv1.UpdatePersistentWifiModeEnergyMode_Restored:
		out.Outcome = &zettelv1.UpdatePersistentWifiModeEnergyMode_Restored{Restored: &zettelv1.UpdatePersistentWifiModeEnergyModeRestored{PowerMode: o.Restored.GetPowerMode()}}
	case *persistentwifiv1.UpdatePersistentWifiModeEnergyMode_Unchanged:
		out.Outcome = &zettelv1.UpdatePersistentWifiModeEnergyMode_Unchanged{Unchanged: &zettelv1.UpdatePersistentWifiModeEnergyModeUnchanged{}}
	case *persistentwifiv1.UpdatePersistentWifiModeEnergyMode_HighPowerHeld:
		out.Outcome = &zettelv1.UpdatePersistentWifiModeEnergyMode_HighPowerHeld{HighPowerHeld: &zettelv1.UpdatePersistentWifiModeEnergyModeHighPowerHeld{}}
	default:
		return nil, fmt.Errorf("wifitranslate: energy mode outcome %T has no zettel.v1 counterpart", o)
	}
	return out, nil
}

// StateFromService translates the service's standing into the topbar's.
func StateFromService(s *persistentwifiv1.PersistentWifiState) (*zettelv1.PersistentWifiState, error) {
	if s == nil {
		return nil, nil
	}
	out := &zettelv1.PersistentWifiState{}
	switch w := s.GetWifi().(type) {
	case nil:
	case *persistentwifiv1.PersistentWifiState_Joined:
		out.Wifi = &zettelv1.PersistentWifiState_Joined{Joined: &zettelv1.PersistentWifiJoined{NetworkName: w.Joined.NetworkName}}
	case *persistentwifiv1.PersistentWifiState_NotJoined:
		out.Wifi = &zettelv1.PersistentWifiState_NotJoined{NotJoined: &zettelv1.PersistentWifiNotJoined{}}
	default:
		return nil, fmt.Errorf("wifitranslate: standing wifi %T has no zettel.v1 counterpart", w)
	}
	switch m := s.GetMode().(type) {
	case nil:
	case *persistentwifiv1.PersistentWifiState_On:
		out.Mode = &zettelv1.PersistentWifiState_On{On: &zettelv1.PersistentWifiModeOn{}}
	case *persistentwifiv1.PersistentWifiState_Off:
		out.Mode = &zettelv1.PersistentWifiState_Off{Off: &zettelv1.PersistentWifiModeOff{}}
	default:
		return nil, fmt.Errorf("wifitranslate: standing mode %T has no zettel.v1 counterpart", m)
	}
	switch l := s.GetLid().(type) {
	case nil:
	case *persistentwifiv1.PersistentWifiState_LidOpen:
		out.Lid = &zettelv1.PersistentWifiState_LidOpen{LidOpen: &zettelv1.PersistentWifiLidOpen{}}
	case *persistentwifiv1.PersistentWifiState_LidClosed:
		out.Lid = &zettelv1.PersistentWifiState_LidClosed{LidClosed: &zettelv1.PersistentWifiLidClosed{}}
	case *persistentwifiv1.PersistentWifiState_NoLid:
		out.Lid = &zettelv1.PersistentWifiState_NoLid{NoLid: &zettelv1.PersistentWifiNoLid{}}
	case *persistentwifiv1.PersistentWifiState_LidUnwatched:
		out.Lid = &zettelv1.PersistentWifiState_LidUnwatched{LidUnwatched: &zettelv1.PersistentWifiLidUnwatched{Detail: l.LidUnwatched.GetDetail()}}
	default:
		return nil, fmt.Errorf("wifitranslate: standing lid %T has no zettel.v1 counterpart", l)
	}
	if s.Quiet != nil {
		quiet, err := quietFromService(s.Quiet)
		if err != nil {
			return nil, err
		}
		out.Quiet = quiet
	}
	if s.ServiceUnreachable != nil {
		out.ServiceUnreachable = &zettelv1.PersistentWifiServiceUnreachable{Detail: s.ServiceUnreachable.GetDetail()}
	}
	if s.AcHold != nil {
		out.AcHold = &zettelv1.PersistentWifiAcHold{StoredOn: s.AcHold.GetStoredOn()}
	}
	if s.OnHotspot != nil {
		out.OnHotspot = &zettelv1.PersistentWifiOnHotspot{}
	}
	return out, nil
}

func quietFromService(q *persistentwifiv1.PersistentWifiQuiet) (*zettelv1.PersistentWifiQuiet, error) {
	out := &zettelv1.PersistentWifiQuiet{}
	for _, app := range q.GetFrozenApps() {
		out.FrozenApps = append(out.FrozenApps, &zettelv1.PersistentWifiFrozenApp{Name: app.GetName(), Processes: app.GetProcesses()})
	}
	switch d := q.GetDisplay().(type) {
	case nil:
	case *persistentwifiv1.PersistentWifiQuiet_DisplayAsleep:
		out.Display = &zettelv1.PersistentWifiQuiet_DisplayAsleep{DisplayAsleep: &zettelv1.PersistentWifiQuietDisplayAsleep{}}
	case *persistentwifiv1.PersistentWifiQuiet_DisplayAwake:
		out.Display = &zettelv1.PersistentWifiQuiet_DisplayAwake{DisplayAwake: &zettelv1.PersistentWifiQuietDisplayAwake{Detail: d.DisplayAwake.GetDetail()}}
	default:
		return nil, fmt.Errorf("wifitranslate: quiet display %T has no zettel.v1 counterpart", d)
	}
	return out, nil
}
