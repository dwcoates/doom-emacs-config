package main

import (
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/hotspotpace"
	"zettel/daemon/internal/viewquiet"
)

// persistentWifiTopbar is what takes the persistent-wifi standing for the
// topbar's chip (topbar.Resolver).
type persistentWifiTopbar interface {
	SetPersistentWifi(state *zettelv1.PersistentWifiState)
}

// wifiStandingReceiver is what the daemon does with each standing its
// persistent-wifi client follows: the view gate follows the quiet state the
// standing carries, the hotspot pace whether the Mac is on the hotspot, and
// the chip takes the standing. A standing the service did not serve
// (service_unreachable) carries neither, so the gate lifts and the pace is
// normal: with the service gone, nothing holds the machine quiet or slow.
func wifiStandingReceiver(gate *viewquiet.Gate, pace *hotspotpace.Pace, topbar persistentWifiTopbar) func(*zettelv1.PersistentWifiState) {
	return func(standing *zettelv1.PersistentWifiState) {
		gate.Set(standing.GetQuiet() != nil)
		pace.Set(standing.GetOnHotspot() != nil)
		topbar.SetPersistentWifi(standing)
	}
}
