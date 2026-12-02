package persistentwifi

import (
	"context"
	"errors"
	"fmt"
	"os"
	"sync"
	"time"

	"agentrepl/logging/logsite"
	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"

	"google.golang.org/protobuf/proto"

	"agent-repld/internal/clock"
	"agent-repld/internal/dlog"
	"agent-repld/internal/kernelevent"
	"agent-repld/internal/protoarm"
	"agent-repld/internal/publish"
)

// Operations every record of this package carries.
const (
	opProbe  = "daemon.persistentwifi.probe"
	opUpdate = "daemon.persistentwifi.update"
)

// Deps are the controller's collaborators.
type Deps struct {
	// Config names the tools and the hotspot.
	Config Config
	// Runner runs every host tool. REQUIRED.
	Runner Runner
	// Clock stamps the reads and paces the Wi-Fi failover's retries.
	// REQUIRED.
	Clock clock.Clock
	// NetworkChanged answers a channel closed at the host's next network
	// change (netwatch.Watcher.Changed): the Wi-Fi link is re-read on it.
	// REQUIRED.
	NetworkChanged func() <-chan struct{}
	// PowerChanges signals the power settings changing (Config.PowerChanges):
	// the mode is re-read on it. REQUIRED.
	PowerChanges kernelevent.Source
	// Exists answers whether an optional tool is installed; nil is a stat of
	// a regular file.
	Exists func(path string) bool
	// OnChange is handed every standing that differs from the last one, after
	// it is published. The topbar takes the standing through it. Optional.
	OnChange func(*persistentwifiv1.PersistentWifiState)
	// Log is the package's canonical logger. REQUIRED.
	Log dlog.Logger
	// Lid hears the built-in display's lid (WatchLid). REQUIRED.
	Lid LidWatcher
	// PowerSource hears whether the machine draws AC or battery power
	// (WatchPowerSource): the quiet state's Low Power Mode follows it.
	// REQUIRED.
	PowerSource PowerSourceWatcher
	// LegacyLidDims is a lid dim an earlier build kept, undone once at boot.
	// REQUIRED.
	LegacyLidDims LegacyLidDims
	// Freezer freezes the configured applications for the quiet state.
	// REQUIRED.
	Freezer AppFreezer
	// Telemetry is the quiet state's gauge; nil records nothing.
	Telemetry QuietTelemetry
	// EnergyRecord keeps the energy mode the quiet state recorded on
	// entering it, for its restore (energy.go). REQUIRED.
	EnergyRecord EnergyStore
	// StoredMode keeps the user's own mode choice, which AC power forces the
	// host's mode over without overwriting (effectiveMode). REQUIRED.
	StoredMode StoredModeStore
	// WarpPause keeps the record of a WARP pause this service made
	// (warp.go). REQUIRED, whatever the setting, so a pause an earlier life
	// made is connected again after the setting is turned off.
	WarpPause WarpPauseStore
	// ScanDir is where the Wi-Fi helper writes each scan's answer
	// (scanWifi); the system temporary directory when empty.
	ScanDir string
}

// Controller reads, publishes and changes the persistent-wifi standing. One
// lock serializes every read and every change, so a toggle reads the mode it
// turns over under the same lock as the turn.
type Controller struct {
	cfg         Config
	host        Host
	clock       clock.Clock
	network     func() <-chan struct{}
	power       kernelevent.Source
	onChange    func(*persistentwifiv1.PersistentWifiState)
	log         dlog.Logger
	lidWatch    LidWatcher
	sourceWatch PowerSourceWatcher
	legacy      LegacyLidDims
	freezer     AppFreezer
	telemetry   QuietTelemetry
	energyStore EnergyStore
	modeStore   StoredModeStore
	warp        Warp
	warpStore   WarpPauseStore
	topic       publish.Topic[*persistentwifiv1.PersistentWifiState]

	mu sync.Mutex
	// last is the standing last published; nil before the first read.
	last *persistentwifiv1.PersistentWifiState
	// wifiCause and modeCause are the last read failure recorded for each
	// fact, so a failure that persists is recorded once rather than on every
	// re-read.
	wifiCause, modeCause string
	// failoverCause is why the failover's hotspot step last could not take; empty
	// while it has nothing standing against it (failoverDueLocked).
	failoverCause string
	// energyCause is why the energy step last failed; empty while nothing
	// stands against it (energyFailedLocked).
	energyCause string
	// energyKept is the energy mode the quiet state recorded, as this daemon
	// holds it; empty when it holds none (energy.go). The store's record is
	// the durable copy.
	energyKept string
	// failover is the Wi-Fi failover's retry schedule since Wi-Fi was lost;
	// the zero value while the failover stands down (failoverDueLocked).
	failover failoverSchedule
	// scanBound bounds each scan (scanBound, the constant; a test shortens it).
	scanBound time.Duration
	// bluetoothBound bounds each Bluetooth read (bluetoothBound, the
	// constant; a test shortens it).
	bluetoothBound time.Duration
	// hotspotJoinBound bounds each hotspot join (hotspotJoinBound, the
	// constant; a test shortens it).
	hotspotJoinBound time.Duration
	// knownJoinBound bounds each known join (knownJoinBound, the constant; a
	// test shortens it).
	knownJoinBound time.Duration
	// addressBound bounds the wait for a joined network's address
	// (addressBound, the constant; a test shortens it).
	addressBound time.Duration
	// savedNetworksBound and dhcpLogBound bound a join's diagnostic reads
	// (the constants; a test shortens them).
	savedNetworksBound, dhcpLogBound time.Duration
	// scanCause is why the last Wi-Fi scan named no networks; empty while
	// scans name them (recordStandingCause).
	scanCause string
	// authorizeAsked records that macOS was asked for the helper's Location
	// Services permission since a scan last heard it allowed
	// (askAuthorization).
	authorizeAsked bool
	// failoverCancel cancels the failover attempt or hotspot watch scan in
	// flight; nil while none runs (attemptFailover, watchStep).
	failoverCancel context.CancelFunc
	// known is what the scans saw of the known networks while the quiet state
	// stands, and which are barred (supersede.go).
	known knownSightings
	// watch is the hotspot watch's schedule (supersede.go).
	watch hotspotWatch
	// lid is the lid as last heard (WatchLid), or why it is not heard.
	lid lidFact
	// powerSource is the power source as last heard (WatchPowerSource), or
	// why it is not heard.
	powerSource powerSourceFact
	// storedOn is the user's own mode choice (effectiveMode); storedKnown is
	// whether one is held at all, which only a boot that could neither load it
	// nor read the host's mode lacks.
	storedOn, storedKnown bool
	// quiet is whether the lid-closed quiet state stands (quiet.go);
	// displayAsleep whether its display sleep took, and displayCause why the
	// last sleep failed. What is frozen is the freezer's (Frozen).
	quiet         bool
	displayAsleep bool
	displayCause  string
	// warpCause is why the WARP step last failed; empty while nothing stands
	// against it (warpFailedLocked). warpLeftAlone is the hotspot WARP was
	// found not connected on, so it is read once per stint there.
	warpCause, warpLeftAlone string
}

// New builds the controller.
func New(d Deps) (*Controller, error) {
	switch {
	case d.Runner == nil:
		return nil, fmt.Errorf("persistentwifi: a runner is required")
	case d.Clock == nil:
		return nil, fmt.Errorf("persistentwifi: a clock is required")
	case d.Log == nil:
		return nil, fmt.Errorf("persistentwifi: a logger is required")
	case d.Lid == nil:
		return nil, fmt.Errorf("persistentwifi: a lid watcher is required")
	case d.PowerSource == nil:
		return nil, fmt.Errorf("persistentwifi: a power source watcher is required")
	case d.LegacyLidDims == nil:
		return nil, fmt.Errorf("persistentwifi: the store of an earlier build's lid dim is required")
	case d.Freezer == nil:
		return nil, fmt.Errorf("persistentwifi: an application freezer is required")
	case d.EnergyRecord == nil:
		return nil, fmt.Errorf("persistentwifi: the store of the recorded energy mode is required")
	case d.StoredMode == nil:
		return nil, fmt.Errorf("persistentwifi: the store of the user's mode choice is required")
	case d.WarpPause == nil:
		return nil, fmt.Errorf("persistentwifi: the store of the WARP pause record is required")
	case d.NetworkChanged == nil:
		return nil, fmt.Errorf("persistentwifi: the network's change signal is required")
	case d.PowerChanges == nil:
		return nil, fmt.Errorf("persistentwifi: the power settings' change signal is required")
	}
	host, err := NewHost(d.Config, d.Runner, d.Exists, d.ScanDir)
	if err != nil {
		return nil, err
	}
	c := &Controller{
		cfg: d.Config, host: host, clock: d.Clock,
		network: d.NetworkChanged, power: d.PowerChanges,
		onChange: d.OnChange, log: d.Log,
		lidWatch: d.Lid, sourceWatch: d.PowerSource, legacy: d.LegacyLidDims, freezer: d.Freezer,
		telemetry: d.Telemetry, energyStore: d.EnergyRecord, modeStore: d.StoredMode,
		warp: NewWarp(d.Runner, d.Config.WarpCli), warpStore: d.WarpPause,
		scanBound: scanBound, bluetoothBound: bluetoothBound, hotspotJoinBound: hotspotJoinBound,
		knownJoinBound: knownJoinBound, addressBound: addressBound, savedNetworksBound: savedNetworksBound, dhcpLogBound: dhcpLogBound,
	}
	d.Freezer.OnChange(c.frozenChanged)
	return c, nil
}

// regularFile is the production Exists.
func regularFile(path string) bool {
	info, err := os.Stat(path)
	return err == nil && info.Mode().IsRegular()
}

// Topic is the standing's publication: WatchDaemon's `persistent_wifi` push.
func (c *Controller) Topic() *publish.Topic[*persistentwifiv1.PersistentWifiState] { return &c.topic }

// Refresh reads the standing once and publishes it. The composition root calls
// it before anything is served, so no stream or topbar is ever drawn from a
// standing nobody read. It only reads: the Wi-Fi failover is Run's, so the
// boot never waits on a Wi-Fi join. It also undoes a lid dim an earlier build
// left in force (restoreLegacyDimLocked).
func (c *Controller) Refresh(ctx context.Context) {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.restoreLegacyDimLocked(ctx)
	rd := c.readLocked(ctx)
	c.loadStoredModeLocked(rd)
	c.republishLocked()
}

const opMode = "daemon.persistentwifi.mode"

// loadStoredModeLocked holds the user's stored choice: the kept one, else (a
// first boot) the host's mode as the first read found it, kept at once. A
// kept choice that cannot be read is recorded at ERROR and replaced the same
// way. Caller holds mu.
func (c *Controller) loadStoredModeLocked(rd reading) {
	m, ok, err := c.modeStore.Load()
	if err != nil {
		c.log.Error(opMode, "the stored persistent wifi mode choice could not be read; the host's mode stands in for it",
			dlog.Context{"cause": err.Error(), "host_mode": modeArm(rd.state)})
	}
	if ok {
		c.storedOn, c.storedKnown = m.On, true
		return
	}
	observed := modeOf(rd.state)
	if observed == modeUnknown {
		return
	}
	c.storedOn, c.storedKnown = observed == modeIsOn, true
	if err := c.modeStore.Save(StoredMode{On: c.storedOn}); err != nil {
		c.log.Error(opMode, "the persistent wifi mode choice could not be kept", dlog.Context{"on": c.storedOn, "cause": err.Error()})
	}
}

// holdModeLocked holds the host's mode to the effective one (effectiveMode)
// when it differs: AC power forces it on over any stored choice, and the
// stored choice is applied again once the machine leaves AC power. Each such
// write is recorded at INFO; one that fails is recorded at ERROR, unless its
// caller abandoned it, which is recorded at INFO as abandoned. A source that is not heard is left alone, and so
// is a mode that could not be read. Answers the reading after the write.
// Caller holds mu.
func (c *Controller) holdModeLocked(ctx context.Context, rd reading, trigger string) reading {
	observed := modeOf(rd.state)
	if observed == modeUnknown || !c.storedKnown {
		return rd
	}
	if c.powerSource.kind != powerSourceAC && c.powerSource.kind != powerSourceBattery {
		return rd
	}
	want := effectiveMode(c.powerSource.kind, c.storedOn)
	if (observed == modeIsOn) == want {
		return rd
	}
	fields := dlog.Context{"trigger": trigger, "power_source": c.powerSource.name(), "stored_on": c.storedOn, "effective_on": want, "lid": c.lid.name()}
	if err := c.host.SetSleepDisabled(ctx, want); err != nil {
		if ctxErr := ctx.Err(); ctxErr != nil {
			// A write its caller abandoned (the daemon standing down
			// mid-write) says nothing about whether the mode can be held:
			// nothing is recorded (readLocked).
			fields["cause"] = ctxErr.Error()
			c.log.Info(opMode, "the persistent wifi mode write was abandoned by its caller; nothing is recorded", fields)
			return rd
		}
		fields["cause"] = err.Error()
		c.log.Error(opMode, "the persistent wifi mode could not be held to its effective state; it is tried again on the next change", fields)
		return rd
	}
	if want {
		c.log.Info(opMode, "AC power forced persistent wifi mode on over the stored choice", fields)
	} else {
		c.log.Info(opMode, "the machine left AC power; the stored persistent wifi mode choice applies again", fields)
	}
	return c.readLocked(ctx)
}

// stampAcHold sets the standing's AC hold from what the controller holds: set
// exactly while AC power is heard. Caller holds mu.
func (c *Controller) stampAcHold(state *persistentwifiv1.PersistentWifiState) {
	state.AcHold = nil
	if c.powerSource.kind == powerSourceAC {
		state.AcHold = &persistentwifiv1.PersistentWifiAcHold{StoredOn: c.storedOn}
	}
}

// Run re-reads the standing on every change the host reports until ctx ends,
// and on each read holds the Wi-Fi failover and the hotspot watch to what it
// read (tick): with the lid closed, the mode on and no network joined, a
// known network in sight is left to macOS and then joined, else the hotspot
// is joined; on the hotspot, a known network in sight for over 30s is joined
// (supersede.go).
//
// THE WATCHES ARE TAKEN FIRST, then the standing read once, so a change
// between Refresh and the watches is never missed. Between changes nothing
// runs, save the Wi-Fi failover's own retry and the hotspot watch's next scan
// when one is due: those schedules (failoverBackoff, hotspotWatchEvery) are
// their design, and the one timer is armed only while one of them waits
// (nextStepIn).
//
// A power-settings watch that fails is recorded at ERROR and the mode is then
// re-read only on network changes and Update; the network keeps being heard.
func (c *Controller) Run(ctx context.Context) error {
	power, stop := c.power(ctx)
	defer stop()
	network := c.network()
	c.tick(ctx)
	for {
		var retry <-chan time.Time
		if wait, ok := c.nextStepIn(); ok {
			retry = c.clock.After(wait)
		}
		select {
		case <-ctx.Done():
			return nil
		case <-network:
			network = c.network()
			c.networkChanged()
			c.tick(ctx)
		case err := <-power:
			if err != nil {
				c.log.Error(opProbe, "the power settings could not be followed; a mode changed outside agent-repl is heard only on the next network change",
					dlog.Context{"source": c.cfg.PowerChangesSource(), "cause": err.Error()})
				power = nil
				continue
			}
			c.tick(ctx)
		case <-retry:
			c.tick(ctx)
		}
	}
}

// readLocked reads, records a CHANGE in either fact's readability, and
// publishes. Caller holds mu.
func (c *Controller) readLocked(ctx context.Context) reading {
	start := c.clock.Now()
	rd := c.host.Read(ctx)
	// THE READ IS TIMED: it runs three host tools in sequence, and the boot
	// reads it before serving, so its cost is the boot's (an e2e boot under
	// load spent 1.74s between its reconciliation and serving with nothing said).
	took := c.clock.Now().Sub(start)
	if err := ctx.Err(); err != nil {
		// A read its caller abandoned (the daemon standing down mid-probe)
		// says nothing about either fact: neither its causes nor its standing
		// are recorded or published.
		c.log.Info(opProbe, "the persistent-wifi read was abandoned by its caller; nothing is recorded",
			dlog.Context{"cause": err.Error()})
		return rd
	}
	c.wifiCause = c.recordCause("wifi", c.wifiCause, rd.wifiErr)
	c.modeCause = c.recordCause("mode", c.modeCause, rd.modeErr)
	c.publishLocked(rd.state, dlog.Context{"device": rd.device, "took_ms": took.Milliseconds()})
	// WARP FOLLOWS EVERY READ: the pause is held to the network as read, so
	// whatever re-read the standing (a network change, a lid, an update, the
	// boot) settles it (warp.go).
	c.holdWarpLocked(ctx, rd.state, "read")
	return rd
}

// publishLocked stamps the lid facts the controller holds onto a standing
// and publishes it when it differs from the last. Caller holds mu.
func (c *Controller) publishLocked(state *persistentwifiv1.PersistentWifiState, fields dlog.Context) {
	c.lid.stamp(state)
	c.stampQuiet(state)
	c.stampAcHold(state)
	c.stampOnHotspot(state)
	if c.last != nil && proto.Equal(c.last, state) {
		return
	}
	fields["wifi"] = wifiArm(state)
	fields["mode"] = modeArm(state)
	fields["lid"] = c.lid.name()
	fields["quiet"] = state.Quiet != nil
	fields["network_name"] = state.GetJoined().GetNetworkName()
	fields["on_hotspot"] = state.OnHotspot != nil
	c.log.Info(opProbe, "the persistent-wifi standing changed", fields)
	c.last = state
	c.topic.Publish(state)
	if c.onChange != nil {
		c.onChange(state)
	}
}

// republishLocked publishes the last standing again with the lid facts as
// they stand now, running no host tool. Before the first read there is
// nothing to republish: that read stamps them. Caller holds mu.
func (c *Controller) republishLocked() {
	if c.last == nil {
		return
	}
	c.publishLocked(proto.Clone(c.last).(*persistentwifiv1.PersistentWifiState), dlog.Context{})
}

// recordCause logs a fact's read failing (ERROR, once per distinct cause) or
// recovering (INFO), and answers the cause now standing.
func (c *Controller) recordCause(fact, was string, err error) string {
	now := ""
	if err != nil {
		now = err.Error()
	}
	switch {
	case now == was:
	case now != "":
		c.log.Error(opProbe, "a persistent-wifi fact could not be read; it is published as unknown",
			dlog.Context{"fact": fact, "cause": now})
	default:
		c.log.Info(opProbe, "a persistent-wifi fact is readable again", dlog.Context{"fact": fact, "was": was})
	}
	return now
}

// Update runs one UpdatePersistentWifiMode action and answers the response.
// It takes only a ValidUpdate, whose action is set by construction.
func (c *Controller) Update(ctx context.Context, valid ValidUpdate) *persistentwifiv1.UpdatePersistentWifiModeResponse {
	req := valid.req
	c.mu.Lock()
	defer c.mu.Unlock()

	before := c.readLocked(ctx)
	// on is the user's CHOICE, which is stored; effective is what the host is
	// held to (effectiveMode), so on AC power a choice of off changes only
	// what battery will apply.
	var on bool
	switch req.GetAction().(type) {
	case *persistentwifiv1.UpdatePersistentWifiModeRequest_On:
		on = true
	case *persistentwifiv1.UpdatePersistentWifiModeRequest_Off:
		on = false
	case *persistentwifiv1.UpdatePersistentWifiModeRequest_Toggle:
		if !c.storedKnown && before.modeErr != nil {
			c.log.Error(opUpdate, "a toggle could not read the mode it was to turn over; nothing was changed",
				dlog.Context{"action": "toggle", "cause": before.modeErr.Error()})
			return errorResponse(&persistentwifiv1.UpdatePersistentWifiModeError{
				Cause: &persistentwifiv1.UpdatePersistentWifiModeError_ModeUnreadable{
					ModeUnreadable: &persistentwifiv1.UpdatePersistentWifiModeModeUnreadable{Detail: before.modeErr.Error()},
				},
			})
		}
		if c.storedKnown {
			on = !c.storedOn
		} else {
			on = before.state.GetOn() == nil
		}
	default:
		panic(fmt.Sprintf("persistentwifi: Update was handed an unvalidated action %T", req.GetAction()))
	}

	effective := effectiveMode(c.powerSource.kind, on)
	wasStored, wasKnown := c.storedOn, c.storedKnown
	if err := c.modeStore.Save(StoredMode{On: on}); err != nil {
		c.log.Error(opUpdate, "the persistent wifi mode choice could not be kept; nothing was changed",
			dlog.Context{"on": on, "cause": err.Error()})
		return errorResponse(&persistentwifiv1.UpdatePersistentWifiModeError{
			Cause: &persistentwifiv1.UpdatePersistentWifiModeError_ChoiceUnkept{
				ChoiceUnkept: &persistentwifiv1.UpdatePersistentWifiModeChoiceUnkept{Detail: err.Error()},
			},
		})
	}
	c.storedOn, c.storedKnown = on, true

	// THE CHANGE TOUCHES NO NETWORK (owner ruling, 2026-12-01): turning the
	// mode on or off never joins, leaves or disconnects from a network. Only
	// the failover joins the hotspot, with the lid closed and Wi-Fi lost.
	if err := c.host.SetSleepDisabled(ctx, effective); err != nil {
		c.log.Error(opUpdate, "the power settings change was refused; the mode is as it was",
			dlog.Context{"on": effective, "stored_on": on, "cause": err.Error()})
		c.storedOn, c.storedKnown = wasStored, wasKnown
		if wasKnown {
			if err := c.modeStore.Save(StoredMode{On: wasStored}); err != nil {
				c.log.Error(opUpdate, "the earlier persistent wifi mode choice could not be kept again", dlog.Context{"on": wasStored, "cause": err.Error()})
			}
		}
		c.readLocked(ctx)
		return errorResponse(&persistentwifiv1.UpdatePersistentWifiModeError{
			Cause: &persistentwifiv1.UpdatePersistentWifiModeError_PowerSettingsRefused{
				PowerSettingsRefused: &persistentwifiv1.UpdatePersistentWifiModePowerSettingsRefused{Detail: err.Error()},
			},
		})
	}

	// THE QUIET STATE FOLLOWS THE LID, AND THE ENERGY MODE THE QUIET STATE:
	// the energy and display steps move only where this change moves the
	// quiet state (holdQuietLocked), and record their own failures.
	mode := modeIsOff
	if effective {
		mode = modeIsOn
	}
	steps := c.holdQuietLocked(ctx, mode, before.energy, "update")
	display, energy := steps.display, steps.energy
	if failed := energy.GetFailed(); failed != nil {
		c.log.Warn(opUpdate, "the energy mode step failed; the mode change stands",
			dlog.Context{"on": effective, "cause": failed.GetDetail()})
	}

	after := c.readLocked(ctx)
	c.log.Info(opUpdate, "persistent wifi mode was changed", dlog.Context{
		"on": effective, "stored_on": on, "power_source": c.powerSource.name(),
		"energy_mode_outcome": energyModeArm(energy), "display_outcome": displayArm(display),
		"wifi": wifiArm(after.state), "mode": modeArm(after.state),
	})
	return &persistentwifiv1.UpdatePersistentWifiModeResponse{
		Result: &persistentwifiv1.UpdatePersistentWifiModeResponse_Success{
			Success: &persistentwifiv1.UpdatePersistentWifiModeSuccess{
				State: after.state, Display: display, EnergyMode: energy,
			},
		},
	}
}

// errorResponse wraps an error arm.
func errorResponse(e *persistentwifiv1.UpdatePersistentWifiModeError) *persistentwifiv1.UpdatePersistentWifiModeResponse {
	return &persistentwifiv1.UpdatePersistentWifiModeResponse{
		Result: &persistentwifiv1.UpdatePersistentWifiModeResponse_Error{Error: e},
	}
}

// wifiArm, modeArm, energyModeArm and displayArm name a oneof's set arm for a
// record; "unknown" is an unassigned one.
func wifiArm(s *persistentwifiv1.PersistentWifiState) string {
	switch {
	case s.GetJoined() != nil:
		return "joined"
	case s.GetNotJoined() != nil:
		return "not_joined"
	}
	return "unknown"
}

func modeArm(s *persistentwifiv1.PersistentWifiState) string {
	switch {
	case s.GetOn() != nil:
		return "on"
	case s.GetOff() != nil:
		return "off"
	}
	return "unknown"
}

func energyModeArm(e *persistentwifiv1.UpdatePersistentWifiModeEnergyMode) string {
	return outcomeArm(e)
}

func displayArm(d *persistentwifiv1.UpdatePersistentWifiModeDisplay) string { return outcomeArm(d) }

// outcomeArm names the set arm of m's `outcome` oneof. Every step outcome the
// controller builds sets one, so an unset or absent oneof is a bug in this
// package and panics rather than being named.
func outcomeArm(m proto.Message) string {
	return string(protoarm.Must(m.ProtoReflect(), "outcome", "persistentwifi.outcome_arm"))
}

const opLid = "daemon.persistentwifi.lid"

// WatchLid hears the lid until ctx ends, moving the display on each change.
// A watch that cannot subscribe, or that ends while ctx is live, leaves the
// lid UNWATCHED: recorded at ERROR and published in the standing, with no
// polling in its place. It answers nil either way, since the rest of the
// daemon runs on without the lid.
func (c *Controller) WatchLid(ctx context.Context) error {
	err := c.lidWatch.Watch(ctx, func(l Lid) { c.lidHeard(ctx, heardLid(l)) })
	// A LID NOBODY HEARS IS NEVER CLOSED: a quiet state standing is left, so
	// nothing stays frozen, and no Low Power Mode stays set, behind a watch
	// that ended.
	c.watchEnded(ctx, err, opLid, logsite.Msg("the lid is not heard; a closed lid no longer quiets the machine until the daemon restarts"),
		"lid_unwatched", func(cause string) string {
			was := c.lid.name()
			c.lid = lidFact{kind: lidUnwatched, cause: cause}
			return was
		})
	return nil
}

// watchEnded takes a heard fact's watch that answered err: nothing when ctx
// ended (the daemon standing down), else the fact is stood UNWATCHED by
// unwatch (which answers what the fact was), recorded once at ERROR under op
// with msg, and the quiet state held to it, the standing read afresh for the
// energy mode to restore over. trigger names the hold for its records.
func (c *Controller) watchEnded(ctx context.Context, err error, op string, msg logsite.Message, trigger string, unwatch func(cause string) (was string)) {
	if ctx.Err() != nil {
		return
	}
	if err == nil {
		err = errors.New("the watch ended on its own")
	}
	c.mu.Lock()
	defer c.mu.Unlock()
	was := unwatch(err.Error())
	c.log.Log(dlog.LevelError, op, msg, dlog.Context{"was": was, "cause": err.Error()})
	rd := c.readLocked(ctx)
	c.holdQuietLocked(ctx, modeOf(c.last), rd.energy, trigger)
	c.republishLocked()
}

// lidHeard takes one lid state: the one read at subscription or a change
// (factHeard), moving the quiet state to it.
func (c *Controller) lidHeard(ctx context.Context, lid lidFact) {
	c.factHeard(ctx, opLid, logsite.Msg("the lid changed"), "lid_"+lid.name(), func() (bool, dlog.Context) {
		was := c.lid
		c.lid = lid
		return was != lid, dlog.Context{"was": was.name(), "lid": lid.name()}
	}, false)
}

// factHeard takes one state of a heard fact (the lid, the power source): the
// one read at subscription or a change. take stands the state and answers
// whether it changed, with the change's record fields; a change is recorded
// under op with msg. It then reads the standing afresh (so the decision reads
// the mode as it is now, not as the last beat left it) and holds the quiet
// state to it, trigger naming the hold. A state already held is taken again
// idempotently: the decision depends on states, never on transitions.
func (c *Controller) factHeard(ctx context.Context, op string, msg logsite.Message, trigger string, take func() (changed bool, fields dlog.Context), holdMode bool) {
	// THE WAIT FOR THE LOCK IS RECORDED: a fact held behind the lock keeps
	// the quiet state, and every page view it gates, as it was after the
	// fact changed (2026-11-13: six minutes behind a failover attempt).
	asked := c.clock.Now()
	c.mu.Lock()
	defer c.mu.Unlock()
	if changed, fields := take(); changed {
		fields["lock_wait_ms"] = c.clock.Now().Sub(asked).Milliseconds()
		c.log.Log(dlog.LevelInfo, op, msg, fields)
	}
	rd := c.readLocked(ctx)
	if ctx.Err() != nil {
		return
	}
	if holdMode {
		rd = c.holdModeLocked(ctx, rd, trigger)
	}
	c.holdQuietLocked(ctx, modeOf(rd.state), rd.energy, trigger)
	c.republishLocked()
}

const opPowerSource = "daemon.persistentwifi.power_source"

// WatchPowerSource hears the power source until ctx ends, holding the quiet
// state's Low Power Mode to each change (holdEnergyLocked). A watch that
// cannot subscribe, or that ends while ctx is live, leaves the power source
// UNWATCHED: recorded at ERROR, with no polling in its place. It answers nil
// either way, since the rest of the daemon runs on without it.
func (c *Controller) WatchPowerSource(ctx context.Context) error {
	err := c.sourceWatch.Watch(ctx, func(p PowerSource) { c.powerSourceHeard(ctx, heardPowerSource(p)) })
	// A POWER SOURCE NOBODY HEARS IS NEVER A BATTERY: Low Power Mode is
	// never held behind a watch that ended (energyWanted).
	c.watchEnded(ctx, err, opPowerSource, logsite.Msg("the power source is not heard; a closed lid no longer sets Low Power Mode on battery until the daemon restarts"),
		"power_source_unwatched", func(cause string) string {
			was := c.powerSource.name()
			c.powerSource = powerSourceFact{kind: powerSourceUnwatched, cause: cause}
			return was
		})
	return nil
}

// powerSourceHeard takes one power source: the one read at subscription or
// a change (factHeard), holding the quiet state's energy step to it.
func (c *Controller) powerSourceHeard(ctx context.Context, source powerSourceFact) {
	c.factHeard(ctx, opPowerSource, logsite.Msg("the power source changed"), "power_source_"+source.name(), func() (bool, dlog.Context) {
		was := c.powerSource
		c.powerSource = source
		return was != source, dlog.Context{"was": was.name(), "power_source": source.name(), "lid": c.lid.name(), "quiet": c.quiet}
	}, true)
}
