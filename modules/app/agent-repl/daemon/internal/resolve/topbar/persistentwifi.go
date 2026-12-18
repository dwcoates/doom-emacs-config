package topbar

import (
	"strings"

	"agentrepl/logging/logsite"
	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
)

// SetPersistentWifi states the machine's persistent-wifi standing on every
// strip, present and future. It is a daemon-scoped fact like a daemon warning:
// the resolver holds the one standing and every workspace's view projects it.
func (r *resolver) SetPersistentWifi(state *agentreplv1.PersistentWifiState) {
	chip := persistentWifiChip(state)
	r.eachStrip("daemon.topbar.persistent_wifi", logsite.Msg("the topbar took the persistent-wifi standing on every strip"),
		dlog.Context{"tooltip": chip.GetTooltip().GetText()},
		func() { r.persistentWifi = state },
		func(*wsState) {})
}

// persistentWifiTooltip is the chip's hover text (owner ruling, 2026-10-02).
const persistentWifiTooltip = "Closing laptop lid disables agents"

// persistentWifiChip projects the standing onto the chip, arm for arm. A nil
// standing is two facts nobody read, drawn as unknown.
//
// THE TOOLTIP IS THE OWNER'S ONE SENTENCE. The joined network and the mode are
// already drawn by the chip's own arms (the glyph's color and its disc), so
// the tooltip no longer restates them. A fact the daemon COULD NOT READ is the
// one thing the arms cannot say -- an unassigned arm draws as muted, which the
// contract (topbar.proto, TopbarPersistentWifi) promises the tooltip explains
// -- so only then does a second sentence name what could not be read.
func persistentWifiChip(state *agentreplv1.PersistentWifiState) *frontendv1.TopbarPersistentWifi {
	chip := &frontendv1.TopbarPersistentWifi{}
	// A SERVICE THE DAEMON CANNOT REACH HAS NO FACT TO DRAW: every arm stays
	// unassigned (the muted glyph the contract promises the tooltip explains),
	// and the tooltip says why, so the chip never shows a standing from before
	// the service went away.
	if unreachable := state.GetServiceUnreachable(); unreachable != nil {
		chip.Tooltip = &frontendv1.TopbarPersistentWifiTooltip{Text: persistentWifiTooltip + ". The persistent-wifi service is unreachable: " + unreachable.GetDetail() + "."}
		return chip
	}
	var unread []string
	switch {
	case state.GetJoined() != nil:
		chip.Wifi = &frontendv1.TopbarPersistentWifi_Joined{Joined: &frontendv1.TopbarPersistentWifiJoined{}}
	case state.GetNotJoined() != nil:
		chip.Wifi = &frontendv1.TopbarPersistentWifi_NotJoined{NotJoined: &frontendv1.TopbarPersistentWifiNotJoined{}}
	default:
		unread = append(unread, "Wi-Fi")
	}
	// AC POWER'S HOLD IS AN IMPLEMENTATION DETAIL THE CHIP HIDES (owner
	// ruling, 2026-12-18): while AC power holds the host's mode on, the chip
	// draws the user's own stored choice, which is what battery applies.
	hold := state.GetAcHold()
	switch {
	case hold != nil && hold.GetStoredOn():
		chip.Mode = &frontendv1.TopbarPersistentWifi_On{On: &frontendv1.TopbarPersistentWifiModeOn{}}
	case hold != nil:
		chip.Mode = &frontendv1.TopbarPersistentWifi_Off{Off: &frontendv1.TopbarPersistentWifiModeOff{}}
	case state.GetOn() != nil:
		chip.Mode = &frontendv1.TopbarPersistentWifi_On{On: &frontendv1.TopbarPersistentWifiModeOn{}}
	case state.GetOff() != nil:
		chip.Mode = &frontendv1.TopbarPersistentWifi_Off{Off: &frontendv1.TopbarPersistentWifiModeOff{}}
	default:
		unread = append(unread, "persistent wifi mode")
	}
	text := persistentWifiTooltip
	if len(unread) > 0 {
		subject := strings.Join(unread, " and ")
		text += ". " + strings.ToUpper(subject[:1]) + subject[1:] + " could not be read."
	}
	if lid := persistentWifiLid(chip, state); lid != "" {
		if len(unread) == 0 {
			text += "."
		}
		text += " " + lid
	}
	chip.Tooltip = &frontendv1.TopbarPersistentWifiTooltip{Text: text}
	return chip
}

// persistentWifiLid projects the lid onto the chip's lid arm and answers the
// tooltip's lid sentence; empty while the lid is not yet heard. The arm paints nothing, so the
// sentence is how the reader learns the lid.
func persistentWifiLid(chip *frontendv1.TopbarPersistentWifi, state *agentreplv1.PersistentWifiState) string {
	var sentences []string
	switch {
	case state.GetLidOpen() != nil:
		chip.Lid = &frontendv1.TopbarPersistentWifi_LidOpen{LidOpen: &frontendv1.TopbarPersistentWifiLidOpen{}}
		sentences = append(sentences, "Lid open.")
	case state.GetLidClosed() != nil:
		chip.Lid = &frontendv1.TopbarPersistentWifi_LidClosed{LidClosed: &frontendv1.TopbarPersistentWifiLidClosed{}}
		sentences = append(sentences, "Lid closed.")
	case state.GetNoLid() != nil:
		chip.Lid = &frontendv1.TopbarPersistentWifi_NoLid{NoLid: &frontendv1.TopbarPersistentWifiNoLid{}}
		sentences = append(sentences, "No lid.")
	case state.GetLidUnwatched() != nil:
		chip.Lid = &frontendv1.TopbarPersistentWifi_LidUnwatched{LidUnwatched: &frontendv1.TopbarPersistentWifiLidUnwatched{}}
		sentences = append(sentences, "The lid is not being watched, so a closed lid does not quiet the machine: "+state.GetLidUnwatched().GetDetail()+".")
	}
	return strings.Join(sentences, " ")
}
