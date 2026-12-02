package persistentwifi

import (
	"errors"
	"fmt"
	"strings"
)

// hotspotAnswer is the Wi-Fi helper's hotspot verb's answer
// (wifi-helper/main.swift's Answer, its hotspot field hotspot.swift's
// HotspotAnswer). It names the network only: the hotspot's password never
// leaves the helper.
type hotspotAnswer struct {
	// Authorization is the helper's Location Services standing, as a scan's
	// (wifiScan.Authorization).
	Authorization string `json:"authorization"`
	// Error is why the helper could not try the join at all.
	Error   string             `json:"error"`
	Hotspot *helperHotspotJoin `json:"hotspot"`
	// Join is the join verb's join of a known network, in the hotspot's
	// shape.
	Join *helperHotspotJoin `json:"join"`
}

// helperHotspotJoin is where the helper's join ended (hotspot.swift's
// HotspotStage), the network it joined or tried, the failure's detail, the
// phones sharingd heard when none was the hotspot's, and each step's time.
type helperHotspotJoin struct {
	Stage       string   `json:"stage"`
	Network     string   `json:"network"`
	Error       string   `json:"error"`
	PhonesHeard []string `json:"phones_heard"`
	// JoinedBy is "macos" when macOS's own auto-join took the network before
	// the helper's join.
	JoinedBy string `json:"joined_by"`
	// Current is the network the interface was on when the helper refused
	// the join (stage on_other_network).
	Current  string `json:"current"`
	BrowseMs *int64 `json:"browse_ms"`
	EnableMs *int64 `json:"enable_ms"`
	ScanMs   *int64 `json:"scan_ms"`
	JoinMs   *int64 `json:"join_ms"`
}

// hotspotJoined is the stage of a join that took.
const hotspotJoined = "joined"

// helperJoinStopped is the stage of a join the helper refused because the
// interface was on a network other than the one the daemon named
// (wifi-helper/hotspot.swift's joinGuard).
const helperJoinStopped = "on_other_network"

// hotspotJoinFailed is why the helper's join J (WHAT: "the hotspot join" or
// "the join of <network>") of HOTSPOT did not take, in words naming the stage
// it stopped at: the record and the step's failed outcome both carry it. A
// join the helper refused for another network wraps errOnOtherNetwork.
func hotspotJoinFailed(what, hotspot string, answer hotspotAnswer, j *helperHotspotJoin) error {
	var why string
	switch j.Stage {
	case helperJoinStopped:
		return fmt.Errorf("%w: %s stopped at %s: the interface was on %s", errOnOtherNetwork, what, j.Stage, j.Current)
	case "browse_failed":
		why = "sharingd could not be asked which phones it hears: " + j.Error
	case "no_phone":
		heard := "none"
		if len(j.PhonesHeard) > 0 {
			heard = strings.Join(j.PhonesHeard, ", ")
		}
		why = fmt.Sprintf("sharingd heard no phone named %s over Bluetooth (heard: %s)", hotspot, heard)
	case "enable_failed":
		why = j.Error
	case "not_visible":
		why = fmt.Sprintf("%s was not in range: %s", j.Network, j.Error)
		if j == answer.Hotspot {
			// The hotspot verb scans only once the phone started its hotspot.
			why = "the phone started its hotspot, but " + why
		}
	case "join_failed":
		why = fmt.Sprintf("%s could not be joined: %s", j.Network, j.Error)
	default:
		why = fmt.Sprintf("the Wi-Fi helper named a stage this daemon does not know (%q): %s", j.Stage, j.Error)
	}
	err := fmt.Sprintf("%s stopped at %s: %s", what, j.Stage, why)
	if answer.Authorization != "authorized" {
		err += fmt.Sprintf("; the Wi-Fi helper is not allowed Location Services (%s), so it names no network", answer.Authorization)
	}
	return errors.New(err)
}
