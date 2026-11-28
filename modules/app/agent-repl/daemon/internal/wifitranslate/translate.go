// Package wifitranslate is the daemon's translation between the topbar's
// agentrepl.v1 persistent-wifi messages and persistentwifi.v1, the
// persistent-wifi service's own spelling of the same facts.
//
// The service imports no core proto package, so a change to agentrepl.v1
// never rebuilds, retests or redeploys it. The translation lives here, on the
// daemon's side of the wire, and is one to one: every message and every oneof
// arm of one package has exactly one counterpart in the other. A message or
// arm that has no counterpart (a service newer than this daemon, or the
// reverse) is an error naming it, never a guess.
package wifitranslate

import (
	"fmt"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"
)

// RequestToService translates the topbar's mode change into the service's.
func RequestToService(req *agentreplv1.UpdatePersistentWifiModeRequest) (*persistentwifiv1.UpdatePersistentWifiModeRequest, error) {
	out := &persistentwifiv1.UpdatePersistentWifiModeRequest{}
	switch a := req.GetAction().(type) {
	case nil:
	case *agentreplv1.UpdatePersistentWifiModeRequest_On:
		out.Action = &persistentwifiv1.UpdatePersistentWifiModeRequest_On{On: &persistentwifiv1.UpdatePersistentWifiModeOn{}}
	case *agentreplv1.UpdatePersistentWifiModeRequest_Off:
		out.Action = &persistentwifiv1.UpdatePersistentWifiModeRequest_Off{Off: &persistentwifiv1.UpdatePersistentWifiModeOff{}}
	case *agentreplv1.UpdatePersistentWifiModeRequest_Toggle:
		out.Action = &persistentwifiv1.UpdatePersistentWifiModeRequest_Toggle{Toggle: &persistentwifiv1.UpdatePersistentWifiModeToggle{}}
	default:
		return nil, fmt.Errorf("wifitranslate: request action %T has no persistentwifi.v1 counterpart", a)
	}
	return out, nil
}

// ResponseFromService translates the service's answer into the topbar's.
func ResponseFromService(resp *persistentwifiv1.UpdatePersistentWifiModeResponse) (*agentreplv1.UpdatePersistentWifiModeResponse, error) {
	out := &agentreplv1.UpdatePersistentWifiModeResponse{}
	switch r := resp.GetResult().(type) {
	case nil:
	case *persistentwifiv1.UpdatePersistentWifiModeResponse_Success:
		success, err := successFromService(r.Success)
		if err != nil {
			return nil, err
		}
		out.Result = &agentreplv1.UpdatePersistentWifiModeResponse_Success{Success: success}
	case *persistentwifiv1.UpdatePersistentWifiModeResponse_Error:
		e, err := errorFromService(r.Error)
		if err != nil {
			return nil, err
		}
		out.Result = &agentreplv1.UpdatePersistentWifiModeResponse_Error{Error: e}
	default:
		return nil, fmt.Errorf("wifitranslate: response result %T has no agentrepl.v1 counterpart", r)
	}
	return out, nil
}

func successFromService(s *persistentwifiv1.UpdatePersistentWifiModeSuccess) (*agentreplv1.UpdatePersistentWifiModeSuccess, error) {
	state, err := StateFromService(s.GetState())
	if err != nil {
		return nil, err
	}
	hotspot, err := hotspotFromService(s.GetHotspot())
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
	return &agentreplv1.UpdatePersistentWifiModeSuccess{State: state, Hotspot: hotspot, Display: display, EnergyMode: energy}, nil
}

func errorFromService(e *persistentwifiv1.UpdatePersistentWifiModeError) (*agentreplv1.UpdatePersistentWifiModeError, error) {
	out := &agentreplv1.UpdatePersistentWifiModeError{}
	switch c := e.GetCause().(type) {
	case nil:
	case *persistentwifiv1.UpdatePersistentWifiModeError_PowerSettingsRefused:
		out.Cause = &agentreplv1.UpdatePersistentWifiModeError_PowerSettingsRefused{
			PowerSettingsRefused: &agentreplv1.UpdatePersistentWifiModePowerSettingsRefused{Detail: c.PowerSettingsRefused.GetDetail()},
		}
	case *persistentwifiv1.UpdatePersistentWifiModeError_ModeUnreadable:
		out.Cause = &agentreplv1.UpdatePersistentWifiModeError_ModeUnreadable{
			ModeUnreadable: &agentreplv1.UpdatePersistentWifiModeModeUnreadable{Detail: c.ModeUnreadable.GetDetail()},
		}
	default:
		return nil, fmt.Errorf("wifitranslate: error cause %T has no agentrepl.v1 counterpart", c)
	}
	return out, nil
}

func hotspotFromService(h *persistentwifiv1.UpdatePersistentWifiModeHotspot) (*agentreplv1.UpdatePersistentWifiModeHotspot, error) {
	if h == nil {
		return nil, nil
	}
	out := &agentreplv1.UpdatePersistentWifiModeHotspot{}
	switch o := h.GetOutcome().(type) {
	case nil:
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_Joined:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeHotspot_Joined{Joined: &agentreplv1.UpdatePersistentWifiModeHotspotJoined{NetworkName: o.Joined.GetNetworkName()}}
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_AlreadyJoined:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeHotspot_AlreadyJoined{AlreadyJoined: &agentreplv1.UpdatePersistentWifiModeHotspotAlreadyJoined{NetworkName: o.AlreadyJoined.GetNetworkName()}}
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_Left:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeHotspot_Left{Left: &agentreplv1.UpdatePersistentWifiModeHotspotLeft{NetworkName: o.Left.GetNetworkName()}}
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_NotOnHotspot:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeHotspot_NotOnHotspot{NotOnHotspot: &agentreplv1.UpdatePersistentWifiModeHotspotNotOnHotspot{}}
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_NetworkUnreadable:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeHotspot_NetworkUnreadable{NetworkUnreadable: &agentreplv1.UpdatePersistentWifiModeHotspotNetworkUnreadable{}}
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_NoWifiInterface:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeHotspot_NoWifiInterface{NoWifiInterface: &agentreplv1.UpdatePersistentWifiModeHotspotNoWifiInterface{}}
	case *persistentwifiv1.UpdatePersistentWifiModeHotspot_Failed:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeHotspot_Failed{Failed: &agentreplv1.UpdatePersistentWifiModeHotspotFailed{NetworkName: o.Failed.GetNetworkName(), Detail: o.Failed.GetDetail()}}
	default:
		return nil, fmt.Errorf("wifitranslate: hotspot outcome %T has no agentrepl.v1 counterpart", o)
	}
	return out, nil
}

func displayFromService(d *persistentwifiv1.UpdatePersistentWifiModeDisplay) (*agentreplv1.UpdatePersistentWifiModeDisplay, error) {
	if d == nil {
		return nil, nil
	}
	out := &agentreplv1.UpdatePersistentWifiModeDisplay{}
	switch o := d.GetOutcome().(type) {
	case nil:
	case *persistentwifiv1.UpdatePersistentWifiModeDisplay_Failed:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeDisplay_Failed{Failed: &agentreplv1.UpdatePersistentWifiModeDisplayFailed{Detail: o.Failed.GetDetail()}}
	case *persistentwifiv1.UpdatePersistentWifiModeDisplay_Unchanged:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeDisplay_Unchanged{Unchanged: &agentreplv1.UpdatePersistentWifiModeDisplayUnchanged{}}
	case *persistentwifiv1.UpdatePersistentWifiModeDisplay_Slept:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeDisplay_Slept{Slept: &agentreplv1.UpdatePersistentWifiModeDisplaySlept{}}
	case *persistentwifiv1.UpdatePersistentWifiModeDisplay_Woke:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeDisplay_Woke{Woke: &agentreplv1.UpdatePersistentWifiModeDisplayWoke{}}
	default:
		return nil, fmt.Errorf("wifitranslate: display outcome %T has no agentrepl.v1 counterpart", o)
	}
	return out, nil
}

func energyFromService(e *persistentwifiv1.UpdatePersistentWifiModeEnergyMode) (*agentreplv1.UpdatePersistentWifiModeEnergyMode, error) {
	if e == nil {
		return nil, nil
	}
	out := &agentreplv1.UpdatePersistentWifiModeEnergyMode{}
	switch o := e.GetOutcome().(type) {
	case nil:
	case *persistentwifiv1.UpdatePersistentWifiModeEnergyMode_LowPower:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeEnergyMode_LowPower{LowPower: &agentreplv1.UpdatePersistentWifiModeEnergyModeLowPower{}}
	case *persistentwifiv1.UpdatePersistentWifiModeEnergyMode_Failed:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeEnergyMode_Failed{Failed: &agentreplv1.UpdatePersistentWifiModeEnergyModeFailed{Detail: o.Failed.GetDetail()}}
	case *persistentwifiv1.UpdatePersistentWifiModeEnergyMode_Restored:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeEnergyMode_Restored{Restored: &agentreplv1.UpdatePersistentWifiModeEnergyModeRestored{PowerMode: o.Restored.GetPowerMode()}}
	case *persistentwifiv1.UpdatePersistentWifiModeEnergyMode_Unchanged:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeEnergyMode_Unchanged{Unchanged: &agentreplv1.UpdatePersistentWifiModeEnergyModeUnchanged{}}
	case *persistentwifiv1.UpdatePersistentWifiModeEnergyMode_HighPowerHeld:
		out.Outcome = &agentreplv1.UpdatePersistentWifiModeEnergyMode_HighPowerHeld{HighPowerHeld: &agentreplv1.UpdatePersistentWifiModeEnergyModeHighPowerHeld{}}
	default:
		return nil, fmt.Errorf("wifitranslate: energy mode outcome %T has no agentrepl.v1 counterpart", o)
	}
	return out, nil
}

// StateFromService translates the service's standing into the topbar's.
func StateFromService(s *persistentwifiv1.PersistentWifiState) (*agentreplv1.PersistentWifiState, error) {
	if s == nil {
		return nil, nil
	}
	out := &agentreplv1.PersistentWifiState{}
	switch w := s.GetWifi().(type) {
	case nil:
	case *persistentwifiv1.PersistentWifiState_Joined:
		out.Wifi = &agentreplv1.PersistentWifiState_Joined{Joined: &agentreplv1.PersistentWifiJoined{NetworkName: w.Joined.NetworkName}}
	case *persistentwifiv1.PersistentWifiState_NotJoined:
		out.Wifi = &agentreplv1.PersistentWifiState_NotJoined{NotJoined: &agentreplv1.PersistentWifiNotJoined{}}
	default:
		return nil, fmt.Errorf("wifitranslate: standing wifi %T has no agentrepl.v1 counterpart", w)
	}
	switch m := s.GetMode().(type) {
	case nil:
	case *persistentwifiv1.PersistentWifiState_On:
		out.Mode = &agentreplv1.PersistentWifiState_On{On: &agentreplv1.PersistentWifiModeOn{}}
	case *persistentwifiv1.PersistentWifiState_Off:
		out.Mode = &agentreplv1.PersistentWifiState_Off{Off: &agentreplv1.PersistentWifiModeOff{}}
	default:
		return nil, fmt.Errorf("wifitranslate: standing mode %T has no agentrepl.v1 counterpart", m)
	}
	switch l := s.GetLid().(type) {
	case nil:
	case *persistentwifiv1.PersistentWifiState_LidOpen:
		out.Lid = &agentreplv1.PersistentWifiState_LidOpen{LidOpen: &agentreplv1.PersistentWifiLidOpen{}}
	case *persistentwifiv1.PersistentWifiState_LidClosed:
		out.Lid = &agentreplv1.PersistentWifiState_LidClosed{LidClosed: &agentreplv1.PersistentWifiLidClosed{}}
	case *persistentwifiv1.PersistentWifiState_NoLid:
		out.Lid = &agentreplv1.PersistentWifiState_NoLid{NoLid: &agentreplv1.PersistentWifiNoLid{}}
	case *persistentwifiv1.PersistentWifiState_LidUnwatched:
		out.Lid = &agentreplv1.PersistentWifiState_LidUnwatched{LidUnwatched: &agentreplv1.PersistentWifiLidUnwatched{Detail: l.LidUnwatched.GetDetail()}}
	default:
		return nil, fmt.Errorf("wifitranslate: standing lid %T has no agentrepl.v1 counterpart", l)
	}
	if s.Quiet != nil {
		quiet, err := quietFromService(s.Quiet)
		if err != nil {
			return nil, err
		}
		out.Quiet = quiet
	}
	if s.ServiceUnreachable != nil {
		out.ServiceUnreachable = &agentreplv1.PersistentWifiServiceUnreachable{Detail: s.ServiceUnreachable.GetDetail()}
	}
	if s.AcHold != nil {
		out.AcHold = &agentreplv1.PersistentWifiAcHold{StoredOn: s.AcHold.GetStoredOn()}
	}
	return out, nil
}

func quietFromService(q *persistentwifiv1.PersistentWifiQuiet) (*agentreplv1.PersistentWifiQuiet, error) {
	out := &agentreplv1.PersistentWifiQuiet{}
	for _, app := range q.GetFrozenApps() {
		out.FrozenApps = append(out.FrozenApps, &agentreplv1.PersistentWifiFrozenApp{Name: app.GetName(), Processes: app.GetProcesses()})
	}
	switch d := q.GetDisplay().(type) {
	case nil:
	case *persistentwifiv1.PersistentWifiQuiet_DisplayAsleep:
		out.Display = &agentreplv1.PersistentWifiQuiet_DisplayAsleep{DisplayAsleep: &agentreplv1.PersistentWifiQuietDisplayAsleep{}}
	case *persistentwifiv1.PersistentWifiQuiet_DisplayAwake:
		out.Display = &agentreplv1.PersistentWifiQuiet_DisplayAwake{DisplayAwake: &agentreplv1.PersistentWifiQuietDisplayAwake{Detail: d.DisplayAwake.GetDetail()}}
	default:
		return nil, fmt.Errorf("wifitranslate: quiet display %T has no agentrepl.v1 counterpart", d)
	}
	return out, nil
}
