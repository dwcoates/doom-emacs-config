package persistentwifi

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
	"time"

	"agentrepl/logging/logsite"
	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"

	"agent-repld/internal/atomicfile"
	"agent-repld/internal/dlog"
)

const opWarp = "daemon.persistentwifi.warp"

// THE WARP PAUSE (opt-in, EnvPauseWarp): while the Mac is joined to the
// configured phone hotspot, Cloudflare WARP is disconnected, so the hotspot
// carries no tunnel keep-alives and no traffic routed the long way round; it
// is connected again the moment the Mac is on any other network or none.
//
// The decision reads STATES, never transitions (warpPauseWanted), and runs
// after every read of the standing (readLocked), so a restart, a handover or
// a repeated network report reaches the same answer. Only a WARP this service
// disconnected is ever connected again: the pause is recorded durably
// (WarpPauseStore) BEFORE the disconnect, and a WARP found not connected on
// the hotspot is left alone and nothing is recorded.
//
// NO PAUSE OUTLIVES THE SERVICE, structurally: the record is what every exit
// path settles. The service's own stop connects WARP again (ResumeWarp, run
// by the service's main once serving ends), and any other death (a crash, a
// kill) is the thaw guard's to settle, which connects WARP again from the
// record whenever no successor owns it (GuardResumeWarp). A successor that
// boots on the hotspot pauses WARP again through its own first read.

// EnvPauseWarp turns the WARP pause on: "on" pauses WARP while the Mac is on
// the hotspot, "off" or unset never touches WARP (the default, since an
// employer can require the VPN). Any other value is refused.
const EnvPauseWarp = "AGENT_REPL_PERSISTENT_WIFI_PAUSE_WARP"

// warpCliName is the base name of Cloudflare's WARP command-line client.
const warpCliName = "warp-cli"

// warpCliPath is where Cloudflare installs warp-cli on goos: the app's link
// on macOS, the package's on Linux.
func warpCliPath(goos string) string {
	if goos == "linux" {
		return "/usr/bin/" + warpCliName
	}
	return "/usr/local/bin/" + warpCliName
}

// pauseWarpFromEnv reads EnvPauseWarp.
func pauseWarpFromEnv(getenv func(string) string) (bool, error) {
	switch v := getenv(EnvPauseWarp); v {
	case "", "off":
		return false, nil
	case "on":
		return true, nil
	default:
		return false, fmt.Errorf("persistentwifi: %s=%q is neither on nor off", EnvPauseWarp, v)
	}
}

// Expected time and bound of one warp-cli call (status, disconnect, connect):
// each is one request to the WARP daemon (warp-svc), which answers once it
// has taken the desired state; the tunnel itself comes up or down after the
// call returns. Measured 2026-12-02 on the owner's laptop at load average 7,
// `warp-cli --accept-tos status` 30 times, process start included: median
// 13ms, worst 16ms. disconnect and connect were not measured on that host,
// since measuring them changes the machine's WARP state; each call's record
// carries its took_ms, so the first live pauses confirm the bound.
const (
	warpCallExpected = 16 * time.Millisecond
	warpCallBound    = 40 * time.Millisecond
)

// WarpPause is the record of a pause this service made: WARP was connected
// on the hotspot and this service disconnected it.
type WarpPause struct {
	// Network is the hotspot WARP was paused on, for the records.
	Network string `json:"network"`
}

// WarpPauseStore keeps the WarpPause durably, so whichever process outlives
// the pausing one (a successor, the thaw guard) connects WARP again.
// WarpPauseFileStore is the production one.
type WarpPauseStore interface {
	// Load answers the kept record, and false when none is kept.
	Load() (WarpPause, bool, error)
	// Save keeps p, replacing any kept record.
	Save(p WarpPause) error
	// Clear forgets the kept record; clearing none is no error.
	Clear() error
}

// WarpPauseFile is the record's file under the state root's persistent-wifi
// directory, beside the energy mode's record (EnergyRecordFile).
const WarpPauseFile = "warp-paused.json"

// WarpPauseFileStore keeps the record as one JSON file, replaced atomically
// and synced, read by the thaw guard after the service is gone, exactly as
// the energy mode's record is (EnergyFileStore).
type WarpPauseFileStore struct{ Path string }

// Load implements WarpPauseStore.
func (s WarpPauseFileStore) Load() (WarpPause, bool, error) {
	body, err := os.ReadFile(s.Path)
	if errors.Is(err, fs.ErrNotExist) {
		return WarpPause{}, false, nil
	}
	if err != nil {
		return WarpPause{}, false, fmt.Errorf("read the WARP pause record %s: %w", s.Path, err)
	}
	var p WarpPause
	if err := json.Unmarshal(body, &p); err != nil {
		return WarpPause{}, false, fmt.Errorf("the WARP pause record %s is not a record: %w", s.Path, err)
	}
	return p, true, nil
}

// Save implements WarpPauseStore.
func (s WarpPauseFileStore) Save(p WarpPause) error {
	body, err := json.Marshal(p)
	if err != nil {
		// A WarpPause is one string; one that does not marshal is a bug.
		panic(fmt.Sprintf("persistentwifi: a WARP pause record did not marshal: %v", err))
	}
	if err := os.MkdirAll(filepath.Dir(s.Path), 0o700); err != nil {
		return fmt.Errorf("make the WARP pause record's directory: %w", err)
	}
	if err := atomicfile.Replace(s.Path, body, atomicfile.Options{Sync: true}); err != nil {
		return fmt.Errorf("keep the WARP pause record %s: %w", s.Path, err)
	}
	return nil
}

// Clear implements WarpPauseStore.
func (s WarpPauseFileStore) Clear() error {
	if err := os.Remove(s.Path); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return fmt.Errorf("clear the WARP pause record %s: %w", s.Path, err)
	}
	return nil
}

// Warp drives warp-cli through the runner, each call bounded by
// warpCallBound.
type Warp struct {
	runner Runner
	path   string
	bound  time.Duration
}

// NewWarp is the Warp running warp-cli at path.
func NewWarp(runner Runner, path string) Warp {
	return Warp{runner: runner, path: path, bound: warpCallBound}
}

// call runs one warp-cli verb, bounded, answering its output and how long it
// took.
func (w Warp) call(ctx context.Context, verb string) (string, time.Duration, error) {
	bounded, cancel := context.WithTimeout(ctx, w.bound)
	defer cancel()
	start := time.Now()
	out, err := run(bounded, w.runner, w.path, "--accept-tos", verb)
	took := time.Since(start)
	if bounded.Err() != nil && ctx.Err() == nil {
		return out, took, fmt.Errorf("warp-cli %s did not answer within %s (measured %s): %w", verb, w.bound, warpCallExpected, bounded.Err())
	}
	return out, took, err
}

// Connected reads whether WARP is connected, or connecting: either is a WARP
// the user wants up.
func (w Warp) Connected(ctx context.Context) (bool, time.Duration, error) {
	out, took, err := w.call(ctx, "status")
	if err != nil {
		return false, took, err
	}
	connected, ok := parseWarpStatus(out)
	if !ok {
		return false, took, fmt.Errorf("warp-cli status named no status: %q", strings.TrimSpace(out))
	}
	return connected, took, nil
}

// Disconnect pauses WARP.
func (w Warp) Disconnect(ctx context.Context) (time.Duration, error) {
	_, took, err := w.call(ctx, "disconnect")
	return took, err
}

// Connect resumes WARP.
func (w Warp) Connect(ctx context.Context) (time.Duration, error) {
	_, took, err := w.call(ctx, "connect")
	return took, err
}

// parseWarpStatus reads `warp-cli status`: its `Status update: <state>`
// line. ok is false when there is none.
func parseWarpStatus(out string) (connected, ok bool) {
	for _, line := range strings.Split(out, "\n") {
		state, found := strings.CutPrefix(strings.TrimSpace(line), "Status update:")
		if !found {
			continue
		}
		switch strings.TrimSpace(state) {
		case "Connected", "Connecting":
			return true, true
		default:
			return false, true
		}
	}
	return false, false
}

// hotspotKind is whether the standing's network is the configured hotspot.
type hotspotKind int

const (
	// hotspotOff: no network is joined, or one that is not the hotspot.
	hotspotOff hotspotKind = iota
	// hotspotOn: the joined network is the configured hotspot.
	hotspotOn
	// hotspotUnknown: a network is joined whose name macOS withheld, or the
	// link could not be read, so whether it is the hotspot is not known.
	hotspotUnknown
)

// OnHotspot answers whether STATE's joined network is the configured
// HOTSPOT (sameNetwork), and whether that is known at all. It is THE ONE
// reading of "the Mac is on the hotspot", for the WARP pause and for every
// reader of the standing.
func OnHotspot(state *persistentwifiv1.PersistentWifiState, hotspot string) (on, known bool) {
	switch k := hotspotOf(state, hotspot); k {
	case hotspotUnknown:
		return false, false
	default:
		return k == hotspotOn, true
	}
}

func hotspotOf(state *persistentwifiv1.PersistentWifiState, hotspot string) hotspotKind {
	switch {
	case state.GetNotJoined() != nil:
		return hotspotOff
	case state.GetJoined() == nil, state.GetJoined().NetworkName == nil:
		return hotspotUnknown
	case sameNetwork(state.GetJoined().GetNetworkName(), hotspot):
		return hotspotOn
	}
	return hotspotOff
}

// warpPauseWanted is THE ONE DECISION of whether WARP stands paused: the
// setting is on and the Mac is on the hotspot. A hotspot that is not known
// keeps whatever stands, since a withheld name says nothing about which
// network it is.
func warpPauseWanted(setting bool, where hotspotKind, paused bool) bool {
	if where == hotspotUnknown {
		return paused && setting
	}
	return setting && where == hotspotOn
}

// holdWarpLocked holds WARP to warpPauseWanted for STATE: pausing a
// connected WARP on the hotspot, connecting a paused one off it. Each pause
// and resume is recorded at INFO, each failure at ERROR once per distinct
// cause, and a failure is tried again on the next read. trigger names what
// asked. Caller holds mu.
func (c *Controller) holdWarpLocked(ctx context.Context, state *persistentwifiv1.PersistentWifiState, trigger string) {
	pause, paused, err := c.warpStore.Load()
	if err != nil {
		c.warpFailedLocked(ctx, logsite.Msg("the WARP pause record could not be read; WARP is left as it is"), trigger, err, dlog.Context{})
		return
	}
	where := hotspotOf(state, c.cfg.Hotspot)
	want := warpPauseWanted(c.cfg.PauseWarp, where, paused)
	switch {
	case want && paused:
	case want:
		c.pauseWarpLocked(ctx, state.GetJoined().GetNetworkName(), trigger)
		return
	case paused:
		c.resumeWarpLocked(ctx, pause, trigger, "the Mac left the hotspot")
		return
	default:
		c.warpLeftAlone = ""
	}
	c.warpCause = ""
}

// pauseWarpLocked pauses a connected WARP on NETWORK, recording the pause
// before the disconnect. A WARP found not connected is left alone, read once
// per stint on the hotspot. Caller holds mu.
func (c *Controller) pauseWarpLocked(ctx context.Context, network, trigger string) {
	if c.warpLeftAlone == network {
		return
	}
	fields := dlog.Context{"trigger": trigger, "network": network}
	connected, took, err := c.warp.Connected(ctx)
	fields["status_ms"] = took.Milliseconds()
	if err != nil {
		c.warpFailedLocked(ctx, logsite.Msg("WARP's status could not be read on the hotspot; it is not paused"), trigger, err, fields)
		return
	}
	if !connected {
		c.warpLeftAlone, c.warpCause = network, ""
		c.log.Info(opWarp, "WARP was not connected on the hotspot; nothing was paused", fields)
		return
	}
	if err := c.warpStore.Save(WarpPause{Network: network}); err != nil {
		c.warpFailedLocked(ctx, logsite.Msg("the WARP pause could not be recorded; WARP is not paused"), trigger, err, fields)
		return
	}
	took, err = c.warp.Disconnect(ctx)
	fields["disconnect_ms"] = took.Milliseconds()
	if err != nil {
		if clearErr := c.warpStore.Clear(); clearErr != nil {
			fields["clear_cause"] = clearErr.Error()
		}
		c.warpFailedLocked(ctx, logsite.Msg("WARP could not be disconnected on the hotspot; it is not paused"), trigger, err, fields)
		return
	}
	c.warpCause = ""
	c.log.Info(opWarp, "WARP was paused while the Mac is on the hotspot", fields)
}

// resumeWarpLocked connects the WARP this service paused, clearing the
// record once it is connected. A failed connect keeps the record, so the
// next read, the service's stop or the thaw guard tries again. Caller holds
// mu.
func (c *Controller) resumeWarpLocked(ctx context.Context, pause WarpPause, trigger, why string) {
	fields := dlog.Context{"trigger": trigger, "paused_on": pause.Network, "why": why}
	took, err := c.warp.Connect(ctx)
	fields["connect_ms"] = took.Milliseconds()
	if err != nil {
		c.warpFailedLocked(ctx, logsite.Msg("WARP could not be connected again; the pause is kept and tried again"), trigger, err, fields)
		return
	}
	if err := c.warpStore.Clear(); err != nil {
		c.warpFailedLocked(ctx, logsite.Msg("WARP was connected again but its pause record could not be cleared"), trigger, err, fields)
		return
	}
	c.warpCause, c.warpLeftAlone = "", ""
	c.log.Info(opWarp, "WARP was connected again", fields)
}

// warpFailedLocked records a WARP step's failure at ERROR, once per distinct
// cause, unless its caller abandoned it, which says nothing about WARP.
// Caller holds mu.
func (c *Controller) warpFailedLocked(ctx context.Context, msg logsite.Message, trigger string, err error, fields dlog.Context) {
	fields["trigger"] = trigger
	if ctxErr := ctx.Err(); ctxErr != nil {
		fields["cause"] = ctxErr.Error()
		c.log.Info(opWarp, "a WARP step was abandoned by its caller; nothing is recorded", fields)
		return
	}
	cause := err.Error()
	if cause == c.warpCause {
		return
	}
	c.warpCause = cause
	fields["cause"] = cause
	c.log.Log(dlog.LevelError, opWarp, msg, fields)
}

// ResumeWarp connects a WARP this service paused, whatever the network: the
// service's own stop runs it once serving has ended, so no pause outlives
// the service. ctx bounds it; the caller hands a live one, since the
// service's own has ended by then.
func (c *Controller) ResumeWarp(ctx context.Context) {
	c.mu.Lock()
	defer c.mu.Unlock()
	pause, paused, err := c.warpStore.Load()
	if err != nil {
		c.warpFailedLocked(ctx, logsite.Msg("the WARP pause record could not be read as the service stops; the thaw guard settles it"), "service_stop", err, dlog.Context{})
		return
	}
	if paused {
		c.resumeWarpLocked(ctx, pause, "service_stop", "the persistent-wifi service is stopping")
	}
}

// GuardResumeWarp is the thaw guard's settling of the WARP pause no service
// is left to settle: a kept pause is connected again and its record cleared.
// A failure is recorded at ERROR and keeps the record for the next service.
func GuardResumeWarp(ctx context.Context, warp Warp, store WarpPauseStore, log dlog.Logger) error {
	const trigger = "thaw_guard"
	pause, paused, err := store.Load()
	if err != nil {
		log.Error(opWarp, "the thaw guard could not read the WARP pause record; WARP is left as it is", dlog.Context{"trigger": trigger, "cause": err.Error()})
		return err
	}
	if !paused {
		return nil
	}
	fields := dlog.Context{"trigger": trigger, "paused_on": pause.Network}
	took, err := warp.Connect(ctx)
	fields["connect_ms"] = took.Milliseconds()
	if err != nil {
		fields["cause"] = err.Error()
		log.Error(opWarp, "the thaw guard could not connect WARP again; the pause is kept for the next service", fields)
		return err
	}
	if err := store.Clear(); err != nil {
		fields["cause"] = err.Error()
		log.Error(opWarp, "the thaw guard connected WARP again but could not clear its pause record", fields)
		return err
	}
	log.Info(opWarp, "the persistent-wifi service is gone; the thaw guard connected WARP again", fields)
	return nil
}
