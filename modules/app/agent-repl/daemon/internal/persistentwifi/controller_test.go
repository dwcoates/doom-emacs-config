package persistentwifi

import (
	"context"
	"errors"
	"slices"
	"strings"
	"testing"
	"time"

	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"

	"agent-repld/internal/dlog"
)

// harness is one controller over a fake runner.
type harness struct {
	c       *Controller
	r       *fakeRunner
	log     *dlog.TestLogger
	clock   *fakeClock
	changes []*persistentwifiv1.PersistentWifiState
	// published is told of every standing OnChange is handed, so a test
	// driving Run knows a read finished.
	published chan *persistentwifiv1.PersistentWifiState
	network   *fakeNetwork
	power     *fakePower
	exists    map[string]bool
	dims      *fakeLidDims
	lid       *fakeLidWatcher
	source    *fakePowerSourceWatcher
	freezer   *fakeFreezer
	telemetry *fakeQuietTelemetry
	energy    *fakeEnergyStore
	stored    *fakeStoredMode
	warp      *fakeWarpStore
}

// withPowerSource stands the power source as heard, without a read.
func (h *harness) withPowerSource(kind powerSourceKind) *harness {
	h.c.powerSource = powerSourceFact{kind: kind}
	return h
}

// withLid stands the lid as heard, without a read: the state an Update then
// finds.
func (h *harness) withLid(kind lidKind) *harness {
	h.c.lid = lidFact{kind: kind}
	return h
}

func newHarness(t *testing.T) *harness {
	t.Helper()
	return newHarnessFor(t, hotspot)
}

// newHarnessFor is newHarness configured to join the named hotspot. The
// interface's saved networks list the fake hotspot unless a test says
// otherwise.
func newHarnessFor(t *testing.T, configured string) *harness {
	t.Helper()
	r := newFakeRunner(t)
	h := &harness{
		r: r, log: dlog.NewTestLogger(), clock: newFakeClock(), energy: &fakeEnergyStore{r: r}, stored: &fakeStoredMode{}, warp: &fakeWarpStore{r: r},
		exists: map[string]bool{tools.Brightness: true},
		dims:   &fakeLidDims{}, lid: newFakeLidWatcher(), source: newFakePowerSourceWatcher(),
		freezer: &fakeFreezer{}, telemetry: &fakeQuietTelemetry{},
		published: make(chan *persistentwifiv1.PersistentWifiState, 256),
		network:   newFakeNetwork(), power: newFakePower(),
	}
	c, err := New(Deps{
		Config: Config{Platform: "darwin", Tools: tools, Hotspot: configured, WarpCli: "/t/warp-cli"},
		Runner: h.r, Clock: h.clock, Log: h.log, Lid: h.lid, PowerSource: h.source, LegacyLidDims: h.dims,
		Freezer: h.freezer, Telemetry: h.telemetry, EnergyRecord: h.energy, StoredMode: h.stored, WarpPause: h.warp,
		NetworkChanged: h.network.changed, PowerChanges: h.power.source,
		Exists:  func(p string) bool { return h.exists[p] },
		ScanDir: t.TempDir(),
		OnChange: func(s *persistentwifiv1.PersistentWifiState) {
			h.changes = append(h.changes, s)
			h.published <- s
		},
	})
	if err != nil {
		t.Fatalf("New() error = %v", err)
	}
	h.c = c
	// THE MACHINE IS ON BATTERY POWER unless a test says otherwise
	// (withPowerSource, hearSource): a closed lid then sets Low Power Mode.
	h.c.powerSource = powerSourceFact{kind: powerSourceBattery}
	// The hotspot is a saved network, and macOS's DHCP log reads empty,
	// unless a test says otherwise.
	h.r.on(argSaved, answer{out: savedList("Home", hotspot)})
	h.r.onPrefix(argDHCPLog, func([]string) answer { return answer{} })
	// No abandoned Wi-Fi helper is left to stop unless a test says otherwise.
	h.r.onPrefix(argStopHelper, func([]string) answer { return answer{code: 1} })
	// An active link holds an address unless a test says otherwise.
	h.r.on(argAddress, answer{out: heldAddress + "\n"})
	// A loss's record reads the radio's power; it is powered unless a test
	// says otherwise.
	h.r.on(argRadioPower, answer{out: radioPowered})
	// A failover attempt's survey reads Bluetooth powered unless a test says
	// otherwise.
	h.r.on(argBluetooth, answer{out: bluetoothOn})
	// The hotspot is out of reach, and every scan sees nothing with the
	// machine on no hotspot, unless a test says otherwise.
	h.r.on(argJoin, hotspotUnjoined)
	h.sight(inSight(""))
	return h
}

// standing scripts one read: the mode and the link.
func (h *harness) standing(pmset, link string) *harness {
	h.r.on(argPmsetRead, answer{out: pmset})
	h.r.on(argPorts, answer{out: ports})
	h.r.on(argSummary, answer{out: link})
	return h
}

// records answers the captured records at level for operation.
func (h *harness) records(level, operation string) []dlog.Record {
	return dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Level: level, Operation: operation})
}

// update is the validated mode change for ACTION ("on", "off", else toggle).
func update(action string) ValidUpdate {
	valid, err := ValidateUpdate(updateRequest(action))
	if err != nil {
		panic(err)
	}
	return valid
}

func updateRequest(action string) *persistentwifiv1.UpdatePersistentWifiModeRequest {
	switch action {
	case "on":
		return &persistentwifiv1.UpdatePersistentWifiModeRequest{Action: &persistentwifiv1.UpdatePersistentWifiModeRequest_On{On: &persistentwifiv1.UpdatePersistentWifiModeOn{}}}
	case "off":
		return &persistentwifiv1.UpdatePersistentWifiModeRequest{Action: &persistentwifiv1.UpdatePersistentWifiModeRequest_Off{Off: &persistentwifiv1.UpdatePersistentWifiModeOff{}}}
	default:
		return &persistentwifiv1.UpdatePersistentWifiModeRequest{Action: &persistentwifiv1.UpdatePersistentWifiModeRequest_Toggle{Toggle: &persistentwifiv1.UpdatePersistentWifiModeToggle{}}}
	}
}

func TestNewRefusesAnIncompleteDeps(t *testing.T) {
	full := func() Deps {
		return Deps{Config: Config{Platform: "darwin", Tools: tools, Hotspot: hotspot}, Runner: newFakeRunner(t), Clock: newFakeClock(), Log: dlog.NewTestLogger(),
			Lid: newFakeLidWatcher(), PowerSource: newFakePowerSourceWatcher(), LegacyLidDims: &fakeLidDims{},
			Freezer: &fakeFreezer{}, EnergyRecord: &fakeEnergyStore{}, StoredMode: &fakeStoredMode{}, WarpPause: &fakeWarpStore{},
			NetworkChanged: newFakeNetwork().changed, PowerChanges: newFakePower().source}
	}
	cases := []struct {
		name   string
		break_ func(*Deps)
	}{
		{name: "no runner", break_: func(d *Deps) { d.Runner = nil }},
		{name: "no clock", break_: func(d *Deps) { d.Clock = nil }},
		{name: "no logger", break_: func(d *Deps) { d.Log = nil }},
		{name: "no lid watcher", break_: func(d *Deps) { d.Lid = nil }},
		{name: "no power source watcher", break_: func(d *Deps) { d.PowerSource = nil }},
		{name: "no store for an earlier build's lid dim", break_: func(d *Deps) { d.LegacyLidDims = nil }},
		{name: "no application freezer", break_: func(d *Deps) { d.Freezer = nil }},
		{name: "no network change signal", break_: func(d *Deps) { d.NetworkChanged = nil }},
		{name: "no power change signal", break_: func(d *Deps) { d.PowerChanges = nil }},
		{name: "no store of the recorded energy mode", break_: func(d *Deps) { d.EnergyRecord = nil }},
		{name: "no store of the stored mode choice", break_: func(d *Deps) { d.StoredMode = nil }},
		{name: "no store of the WARP pause record", break_: func(d *Deps) { d.WarpPause = nil }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			d := full()
			tc.break_(&d)

			// Act.
			_, err := New(d)

			// Assert.
			if err == nil {
				t.Fatal("New() = nil error, want a refusal")
			}
		})
	}
}

func TestRefreshPublishesTheStanding(t *testing.T) {
	cases := []struct {
		name               string
		pmset, ports, link string
		wantWifi, wantMode string
		wantName           string
	}{
		{name: "joined and on", pmset: pmsetOn, ports: ports, link: summary(true, "Home"), wantWifi: "joined", wantMode: "on", wantName: "Home"},
		{name: "a withheld name is joined with none", pmset: pmsetOff, ports: ports, link: summary(true, redactedName), wantWifi: "joined", wantMode: "off"},
		{name: "an inactive link is not joined", pmset: pmsetOn, ports: ports, link: summary(false, ""), wantWifi: "not_joined", wantMode: "on"},
		{name: "no Wi-Fi interface is not joined", pmset: pmsetOff, ports: noWifi, wantWifi: "not_joined", wantMode: "off"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.r.on(argPmsetRead, answer{out: tc.pmset})
			h.r.on(argPorts, answer{out: tc.ports})
			h.r.on(argSummary, answer{out: tc.link})

			// Act.
			h.c.Refresh(context.Background())

			// Assert.
			got, ok := h.c.Topic().Latest()
			if !ok {
				t.Fatal("Topic().Latest() published nothing")
			}
			if wifiArm(got) != tc.wantWifi || modeArm(got) != tc.wantMode || got.GetJoined().GetNetworkName() != tc.wantName {
				t.Fatalf("published (%s, %s, %q), want (%s, %s, %q)", wifiArm(got), modeArm(got),
					got.GetJoined().GetNetworkName(), tc.wantWifi, tc.wantMode, tc.wantName)
			}
			if len(h.changes) != 1 {
				t.Fatalf("OnChange called %d times, want 1", len(h.changes))
			}
		})
	}
}

func TestRefreshRecordsHowLongTheReadTook(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOn, summary(true, "Home"))

	// Act.
	h.c.Refresh(context.Background())

	// Assert.
	changed := h.records("info", opProbe)
	if len(changed) != 1 {
		t.Fatalf("recorded %d probe records, want the one change", len(changed))
	}
	if _, ok := changed[0].Context["took_ms"]; !ok {
		t.Fatalf("the change record %+v carries no took_ms; the boot reads it before serving, so its cost must be said", changed[0].Context)
	}
}

func TestRefreshHandsAnUnchangedStandingToNobody(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOn, summary(true, "Home"))
	h.c.Refresh(context.Background())

	// Act.
	h.c.Refresh(context.Background())

	// Assert.
	if len(h.changes) != 1 {
		t.Fatalf("OnChange called %d times, want 1 (the second read changed nothing)", len(h.changes))
	}
}

func TestRefreshLeavesAnUnreadableModeUnassignedAndRecordsItOnce(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOn, summary(true, "Home"))
	h.r.on(argPmsetRead, answer{out: "pmset: denied", code: 1})

	// Act.
	h.c.Refresh(context.Background())
	h.c.Refresh(context.Background())

	// Assert.
	got, _ := h.c.Topic().Latest()
	if modeArm(got) != "unknown" || wifiArm(got) != "joined" {
		t.Fatalf("published (%s, %s), want (joined, unknown)", wifiArm(got), modeArm(got))
	}
	errs := h.records("error", opProbe)
	if len(errs) != 1 || errs[0].Context["fact"] != "mode" {
		t.Fatalf("probe ERROR records = %+v, want one for the mode", errs)
	}
}

func TestRefreshLeavesAnUnspawnableLinkReadUnassigned(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.r.on(argPmsetRead, answer{out: pmsetOff})
	h.r.on(argPorts, answer{err: errors.New("no such file")})

	// Act.
	h.c.Refresh(context.Background())

	// Assert.
	got, _ := h.c.Topic().Latest()
	if wifiArm(got) != "unknown" {
		t.Fatalf("wifi = %s, want unknown", wifiArm(got))
	}
	errs := h.records("error", opProbe)
	if len(errs) != 1 || errs[0].Context["fact"] != "wifi" {
		t.Fatalf("probe ERROR records = %+v, want one for wifi", errs)
	}
}

func TestRefreshRecordsARecoveredFactAtInfo(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOn, summary(true, "Home"))
	h.r.on(argPmsetRead, answer{code: 1}, answer{out: pmsetOn})
	h.c.Refresh(context.Background())

	// Act.
	h.c.Refresh(context.Background())

	// Assert.
	var recovered bool
	for _, r := range h.records("info", opProbe) {
		if r.Context["fact"] == "mode" {
			recovered = true
		}
	}
	if !recovered {
		t.Fatal("no INFO record of the mode becoming readable again")
	}
}

// runController starts Run after Refresh and waits until its watches are
// taken; the returned stop cancels Run and answers its error.
func (h *harness) runController(t *testing.T) func() error {
	t.Helper()
	h.c.Refresh(context.Background())
	drain(h.published)
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan error, 1)
	go func() { done <- h.c.Run(ctx) }()
	<-h.network.taken
	return func() error {
		cancel()
		return <-done
	}
}

// drain empties a buffered channel of what it holds now.
func drain[T any](ch chan T) {
	for {
		select {
		case <-ch:
		default:
			return
		}
	}
}

func TestRunReadsOnceAfterTakingItsWatches(t *testing.T) {
	// Arrange: the mode turned on between Refresh and Run.
	h := newHarness(t).standing(pmsetOff, summary(true, "Home"))
	h.r.on(argPmsetRead, answer{out: pmsetOff}, answer{out: pmsetOn})

	// Act.
	stop := h.runController(t)
	got := <-h.published

	// Assert.
	if modeArm(got) != "on" {
		t.Fatalf("mode after Run's opening read = %s, want on", modeArm(got))
	}
	if err := stop(); err != nil {
		t.Fatalf("Run() = %v, want nil on cancellation", err)
	}
}

func TestRunRereadsOnANetworkChange(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOff, summary(true, "Home"))
	h.r.on(argSummary, answer{out: summary(true, "Home")}, answer{out: summary(true, "Home")}, answer{out: summary(true, "Office")})
	stop := h.runController(t)
	defer stop()

	// Act.
	h.network.fire()
	got := <-h.published

	// Assert.
	if got.GetJoined().GetNetworkName() != "Office" {
		t.Fatalf("network after the change = %q, want Office", got.GetJoined().GetNetworkName())
	}
}

func TestRunRereadsOnAPowerChange(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOff, summary(true, "Home"))
	h.r.on(argPmsetRead, answer{out: pmsetOff}, answer{out: pmsetOff}, answer{out: pmsetOn})
	stop := h.runController(t)
	defer stop()

	// Act.
	h.power.changes <- nil
	got := <-h.published

	// Assert.
	if modeArm(got) != "on" {
		t.Fatalf("mode after the power change = %s, want on", modeArm(got))
	}
}

func TestRunRecordsAFailedPowerWatchAtErrorAndKeepsHearingTheNetwork(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOff, summary(true, "Home"))
	h.r.on(argSummary, answer{out: summary(true, "Home")}, answer{out: summary(true, "Home")}, answer{out: summary(true, "Office")})
	stop := h.runController(t)
	defer stop()

	// Act: the watch fails, then the network still changes.
	h.power.changes <- errors.New("the preference directory was removed")
	h.network.fire()
	<-h.published

	// Assert.
	errs := h.records("error", opProbe)
	if len(errs) != 1 || errs[0].Context["cause"] != "the preference directory was removed" {
		t.Fatalf("ERROR records = %+v, want the failed power watch with its cause", errs)
	}
}

func TestUpdateOnWithTheLidClosedDisablesSleepThenSetsTheEnergyModeThenSleepsTheDisplay(t *testing.T) {
	// Arrange.
	h := newHarness(t).withLid(lidClosed)
	h.r.on(argDisplaySleep, answer{})
	h.r.on(argPmsetRead, answer{out: pmsetIn(false, energyModeHighPower)}, answer{out: pmsetIn(true, energyModeLowPower)})
	h.r.on(argPorts, answer{out: ports})
	h.r.on(argSummary, answer{out: summary(true, "Home")})
	scriptPower(h.r, "1")

	// Act.
	resp := h.c.Update(context.Background(), update("on"))

	// Assert.
	s := resp.GetSuccess()
	if s == nil {
		t.Fatalf("Update() = %v, want success", resp)
	}
	if s.GetDisplay().GetSlept() == nil {
		t.Fatalf("display = %v, want slept", s.GetDisplay())
	}
	if modeArm(s.GetState()) != "on" || s.GetState().GetJoined().GetNetworkName() != "Home" {
		t.Fatalf("state = %v, want on and still joined to Home", s.GetState())
	}
	calls := h.r.ran()
	power, energy, dim := slices.Index(calls, argPower("disablesleep", "1")), slices.Index(calls, argLowPower), slices.Index(calls, argDisplaySleep)
	if !(power >= 0 && power < energy && energy < dim) {
		t.Fatalf("step order = %v, want power, energy mode, display", calls)
	}
}

// TestUpdateTouchesNoNetwork pins the owner's ruling of 2026-12-01: turning
// the mode on or off, with the lid open or closed, on the hotspot or off it,
// never joins, leaves or disconnects from a network, and never powers the
// radio.
func TestUpdateTouchesNoNetwork(t *testing.T) {
	cases := []struct {
		name   string
		action string
		pmset  string
		lid    lidKind
		link   string
	}{
		{name: "on with the lid open, on a home network", action: "on", pmset: pmsetOff, lid: lidOpen, link: summary(true, "Home")},
		{name: "on with the lid closed, joined to nothing", action: "on", pmset: pmsetOff, lid: lidClosed, link: summary(false, "")},
		{name: "off with the lid open, on the hotspot", action: "off", pmset: pmsetOn, lid: lidOpen, link: summary(true, hotspot)},
		{name: "off with the lid closed, on the hotspot", action: "off", pmset: pmsetOn, lid: lidClosed, link: summary(true, hotspot)},
		{name: "a toggle off, on a network whose name is withheld", action: "toggle", pmset: pmsetOn, lid: lidOpen, link: summary(true, redactedName)},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t).standing(tc.pmset, tc.link).withLid(tc.lid)
			h.r.on(argDisplaySleep, answer{})
			h.r.on(argDisplayWake, answer{})
			scriptPower(h.r, "1")
			scriptPower(h.r, "0")
			h.r.on(argPowerMode(energyModeHighPower), answer{})

			// Act.
			resp := h.c.Update(context.Background(), update(tc.action))

			// Assert.
			if resp.GetSuccess() == nil {
				t.Fatalf("Update() = %v, want success", resp)
			}
			for _, call := range h.r.ran() {
				if strings.Contains(call, "--args hotspot") || strings.Contains(call, "-setairportpower") || strings.Contains(call, "disconnect") {
					t.Fatalf("calls = %v, want no network step: %q ran", h.r.ran(), call)
				}
			}
		})
	}
}

func TestUpdateMovesTheEnergyModeOnlyWithTheQuietState(t *testing.T) {
	cases := []struct {
		name     string
		action   string
		pmset    string
		lid      lidKind
		quiet    bool // the quiet state stands, High Power Mode recorded
		arm      string
		wantArgv string // the one powermode write, empty for none
		wantKept string
	}{
		{name: "on with the lid open leaves the user's mode", action: "on", pmset: pmsetIn(false, energyModeHighPower),
			lid: lidOpen, arm: "unchanged"},
		{name: "on with the lid closed records and lowers", action: "on", pmset: pmsetIn(false, energyModeHighPower),
			lid: lidClosed, arm: "low_power", wantArgv: argLowPower, wantKept: energyModeHighPower},
		{name: "off with the quiet state standing restores", action: "off", pmset: pmsetIn(true, energyModeLowPower),
			lid: lidClosed, quiet: true, arm: "restored", wantArgv: argPowerMode(energyModeHighPower)},
		{name: "off with no quiet state leaves the user's mode", action: "off", pmset: pmsetIn(true, energyModeHighPower),
			lid: lidOpen, arm: "unchanged"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t).standing(tc.pmset, summary(true, "Home")).withLid(tc.lid)
			h.r.on(argJoin, hotspotJoins)
			h.r.on(argDisplaySleep, answer{})
			h.r.on(argDisplayWake, answer{})
			h.r.on(argPowerMode(energyModeHighPower), answer{})
			value := "0"
			if tc.action == "on" {
				value = "1"
			}
			scriptPower(h.r, value)
			if tc.quiet {
				h.c.quiet = true
				h.energy.rec = &EnergyRecord{Mode: energyModeHighPower}
			}

			// Act.
			resp := h.c.Update(context.Background(), update(tc.action))

			// Assert.
			if got := energyModeArm(resp.GetSuccess().GetEnergyMode()); got != tc.arm {
				t.Fatalf("energy mode = %s, want %s", got, tc.arm)
			}
			if r := resp.GetSuccess().GetEnergyMode().GetRestored(); tc.arm == "restored" && r.GetPowerMode() != energyModeHighPower {
				t.Fatalf("restored = %v, want High Power Mode", r)
			}
			writes := powerModeWrites(h)
			if tc.wantArgv == "" && writes != 0 || tc.wantArgv != "" && (writes != 1 || h.r.count(tc.wantArgv) != 1) {
				t.Fatalf("calls = %v, want the one powermode write %q", h.r.ran(), tc.wantArgv)
			}
			if h.energy.kept() != tc.wantKept {
				t.Fatalf("record = %q, want %q", h.energy.kept(), tc.wantKept)
			}
			infos := h.records("info", opUpdate)
			if len(infos) != 1 || infos[0].Context["energy_mode_outcome"] != tc.arm {
				t.Fatalf("update INFO records = %+v, want one naming energy mode %s", infos, tc.arm)
			}
			if warns := h.records("warn", opUpdate); len(warns) != 0 {
				t.Fatalf("update WARN records = %+v, want none", warns)
			}
		})
	}
}

func TestUpdateReportsAFailedEnergyModeWithoutFailingTheRequest(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOff, summary(true, hotspot)).withLid(lidClosed)
	h.r.on(argPmsetRead, answer{out: pmsetIn(false, energyModeHighPower)}, answer{out: pmsetIn(true, energyModeHighPower)})
	h.r.on(argDisplaySleep, answer{})
	scriptPower(h.r, "1")
	h.r.on(argLowPower, answer{out: "sudo: a password is required", code: 1})

	// Act.
	resp := h.c.Update(context.Background(), update("on"))

	// Assert.
	s := resp.GetSuccess()
	if s == nil {
		t.Fatalf("Update() = %v, want success", resp)
	}
	failed := s.GetEnergyMode().GetFailed()
	if failed == nil || !strings.HasPrefix(failed.GetDetail(), "pmset -a powermode 1: ") {
		t.Fatalf("energy mode = %v, want failed naming the invocation", s.GetEnergyMode())
	}
	if s.GetDisplay().GetSlept() == nil || modeArm(s.GetState()) != "on" {
		t.Fatalf("display = %v, mode = %s, want the display step still run (slept) and on", s.GetDisplay(), modeArm(s.GetState()))
	}
	warns := h.records("warn", opUpdate)
	if len(warns) != 1 || warns[0].Context["cause"] != failed.GetDetail() || warns[0].Context["on"] != true {
		t.Fatalf("update WARN records = %+v, want one carrying the energy mode cause", warns)
	}
	errs := h.records(dlog.LevelError, opEnergy)
	if len(errs) != 1 || errs[0].Context["trigger"] != "update" {
		t.Fatalf("energy ERROR records = %+v, want the refusal once", errs)
	}
}

func TestUpdateAnswersARefusedPowerStepAsAnErrorAndSkipsTheDisplay(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOff, summary(true, "Home"))
	h.r.on(argJoin, hotspotJoins)
	h.r.on(argPower("disablesleep", "1"), answer{out: "sudo: a password is required", code: 1})

	// Act.
	resp := h.c.Update(context.Background(), update("on"))

	// Assert.
	refused := resp.GetError().GetPowerSettingsRefused()
	if refused == nil {
		t.Fatalf("Update() = %v, want power_settings_refused", resp)
	}
	if h.r.count(argDisplaySleep)+h.r.count(argLowPower)+h.r.count(argPower("networkoversleep", "1")) != 0 {
		t.Fatalf("a step ran after the refusal: %v", h.r.ran())
	}
	errs := h.records("error", opUpdate)
	if len(errs) != 1 || errs[0].Context["cause"] == nil {
		t.Fatalf("update ERROR records = %+v, want one carrying the cause", errs)
	}
}

func TestUpdateToggleTurnsTheReadModeOver(t *testing.T) {
	cases := []struct {
		name      string
		pmset     string
		wantValue string
	}{
		{name: "on turns off", pmset: pmsetOn, wantValue: "0"},
		{name: "off turns on", pmset: pmsetOff, wantValue: "1"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t).standing(tc.pmset, summary(true, "Home"))
			h.r.on(argJoin, hotspotJoins)
			scriptPower(h.r, tc.wantValue)

			// Act.
			resp := h.c.Update(context.Background(), update("toggle"))

			// Assert.
			if resp.GetSuccess() == nil || h.r.count(argPower("disablesleep", tc.wantValue)) != 1 {
				t.Fatalf("Update() = %v with calls %v, want disablesleep %s", resp, h.r.ran(), tc.wantValue)
			}
		})
	}
}

func TestUpdateToggleRefusesAnUnreadableModeAndChangesNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOn, summary(true, "Home"))
	h.r.on(argPmsetRead, answer{out: "garbage"})

	// Act.
	resp := h.c.Update(context.Background(), update("toggle"))

	// Assert.
	if resp.GetError().GetModeUnreadable() == nil {
		t.Fatalf("Update() = %v, want mode_unreadable", resp)
	}
	for _, c := range h.r.ran() {
		if c != argPmsetRead && c != argPorts && c != argSummary && c != argAddress {
			t.Fatalf("a change step ran: %q", c)
		}
	}
	errs := h.records("error", opUpdate)
	if len(errs) != 1 || errs[0].Context["action"] != "toggle" {
		t.Fatalf("update ERROR records = %+v, want one for the toggle", errs)
	}
}

func TestRefreshAbandonedByItsCallerRecordsNoCause(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.r.on(argPmsetRead, answer{err: context.Canceled})
	h.r.on(argPorts, answer{err: context.Canceled})
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	h.c.Refresh(ctx)

	// Assert.
	if errs := h.records("error", opProbe); len(errs) != 0 {
		t.Fatalf("probe ERROR records = %+v, want none for an abandoned read", errs)
	}
}

func TestRefreshAbandonedByItsCallerPublishesNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.r.on(argPmsetRead, answer{err: context.Canceled})
	h.r.on(argPorts, answer{err: context.Canceled})
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	h.c.Refresh(ctx)

	// Assert.
	if _, ok := h.c.Topic().Latest(); ok {
		t.Fatalf("an abandoned read published a standing")
	}
}

func TestRefreshAbandonedByItsCallerIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.r.on(argPmsetRead, answer{err: context.Canceled})
	h.r.on(argPorts, answer{err: context.Canceled})
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	h.c.Refresh(ctx)

	// Assert.
	if infos := h.records("info", opProbe); len(infos) != 1 || infos[0].Context["cause"] != context.Canceled.Error() {
		t.Fatalf("probe INFO records = %+v, want one naming the cancellation", infos)
	}
}

// ---- the hotspot's name is resolved against the saved networks ----

// Two spellings of one hotspot: the ASCII apostrophe a person types, and the
// right single quotation mark an iPhone names itself with.
const (
	straightHotspot = "Someone's iPhone"
	curlyHotspot    = "Someone\u2019s iPhone"
)

func TestJoinHotspotHandsTheHelperTheConfiguredSpellingAndKeepsTheNetworkItJoined(t *testing.T) {
	// Arrange: configured straight; the helper joins the phone's curly network,
	// which gives an address.
	h := newHarnessFor(t, straightHotspot).standing(pmsetOn, summary(true, curlyHotspot))
	h.r.on("/t/open -W -n -g -a /t/AgentReplWifi.app --args hotspot --name "+straightHotspot+" --out OUT",
		hotspotSays("joined", curlyHotspot, ""))

	// Act.
	step := h.c.joinHotspot(context.Background(), reading{device: "en0"}, "")

	// Assert: the helper matches the spelling; the outcome names what it joined.
	if step.outcome.arm != hotspotJoinedArm || step.outcome.network != curlyHotspot {
		t.Fatalf("outcome = %+v, want joined to the phone's %q", step.outcome, curlyHotspot)
	}
}

func TestAJoinedHotspotThatGivesAnAddressIsJoined(t *testing.T) {
	cases := []struct {
		name string
		// addresses answer each address read in turn.
		addresses []answer
	}{
		{name: "an address already held at the first read", addresses: []answer{{out: heldAddress + "\n"}}},
		{name: "an address that comes at a network change", addresses: []answer{{code: 1}, {out: heldAddress + "\n"}}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: each address read with none reports a network change, as
			// the DHCP lease landing would.
			h := newHarness(t).standing(pmsetOn, summary(true, redactedName))
			h.r.on(argJoin, hotspotJoins)
			h.r.on(argAddress, tc.addresses...)
			h.r.whileRunning(argAddress, func(context.Context) { h.network.fire() })

			// Act.
			step := h.c.joinHotspot(context.Background(), reading{device: "en0"}, "")

			// Assert.
			if step.outcome.arm != hotspotJoinedArm || step.steps["address_came"] != true || step.steps["address"] != heldAddress {
				t.Fatalf("joinHotspot = %+v, want joined with the address that came", step)
			}
			if n := h.r.count(argAddress); n != len(tc.addresses) {
				t.Fatalf("address reads = %d, want one per network change until it came (%d)", n, len(tc.addresses))
			}
		})
	}
}

func TestAJoinedHotspotThatGivesNoAddressIsAFailedJoinNamingTheBound(t *testing.T) {
	// Arrange: the helper joins the hotspot, which gives only a self-assigned address.
	h := newHarness(t).standing(pmsetOn, summary(true, redactedName))
	h.c.addressBound = 10 * time.Millisecond
	h.r.on(argJoin, hotspotJoins)
	h.r.on(argAddress, answer{out: "169.254.65.28\n"})

	// Act.
	step := h.c.joinHotspot(context.Background(), reading{device: "en0"}, "")

	// Assert.
	want := "the Mac joined " + hotspot + ", but it gave the Mac no address within 10ms (measured 2.3s)"
	if step.outcome.arm != hotspotFailedArm || step.outcome.detail != want || step.steps["address_came"] != false ||
		step.steps["address"] != "169.254.65.28" {
		t.Fatalf("joinHotspot = %+v, want failed with %q and the self-assigned address recorded", step, want)
	}
}

func TestAJoinedHotspotWhoseLinkCannotBeReadIsAFailedJoin(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOn, summary(true, redactedName))
	h.r.on(argJoin, hotspotJoins)
	h.r.on(argAddress, answer{code: 2})

	// Act.
	step := h.c.joinHotspot(context.Background(), reading{device: "en0"}, "")

	// Assert.
	want := "the Mac joined " + hotspot + ", but the link could not be read: /t/ipconfig getifaddr en0 exited 2: "
	if step.outcome.arm != hotspotFailedArm || step.outcome.detail != want {
		t.Fatalf("joinHotspot = %+v, want failed with %q", step, want)
	}
}

func TestAJoinsRecordNamesWhetherTheHotspotWasSavedBeforeAndAfter(t *testing.T) {
	cases := []struct {
		name      string
		saved     []answer
		wantSteps map[string]any
	}{
		{name: "saved before and after", saved: []answer{{out: savedList("Home", hotspot)}},
			wantSteps: map[string]any{"hotspot_saved_before": true, "hotspot_saved_after": true}},
		{name: "saved only after the join", saved: []answer{{out: savedList("Home")}, {out: savedList("Home", hotspot)}},
			wantSteps: map[string]any{"hotspot_saved_before": false, "hotspot_saved_after": true}},
		{name: "an unreadable list names why", saved: []answer{{out: "denied", code: 4}},
			wantSteps: map[string]any{"hotspot_saved_before": "unreadable", "hotspot_saved_before_cause": "/t/networksetup exited 4: denied",
				"hotspot_saved_after": "unreadable", "hotspot_saved_after_cause": "/t/networksetup exited 4: denied"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t).standing(pmsetOn, summary(true, redactedName))
			h.r.on(argJoin, hotspotJoins)
			h.r.on(argSaved, tc.saved...)

			// Act.
			step := h.c.joinHotspot(context.Background(), reading{device: "en0"}, "")

			// Assert.
			for k, want := range tc.wantSteps {
				if step.steps[k] != want {
					t.Fatalf("steps[%q] = %v, want %v (steps %+v)", k, step.steps[k], want, step.steps)
				}
			}
		})
	}
}

func TestAJoinWithNoAddressCarriesMacOSsDHCPStandingAndLines(t *testing.T) {
	// Arrange: the helper joins; the hotspot answers no DHCP.
	h := newHarness(t).standing(pmsetOn, dhcpSummary("INIT", "no server"))
	h.c.addressBound = 10 * time.Millisecond
	h.r.on(argJoin, hotspotJoins)
	h.r.on(argAddress, answer{code: 1})
	var logArgv []string
	h.r.onPrefix(argDHCPLog, func(argv []string) answer {
		logArgv = argv
		return answer{out: "Timestamp\nDHCP en0: INIT waiting\n\nDHCP en0: status = 'no server'\n"}
	})

	// Act.
	step := h.c.joinHotspot(context.Background(), reading{device: "en0"}, "")

	// Assert.
	if step.steps["dhcp_state"] != "INIT" || step.steps["dhcp_last_failure"] != "no server" {
		t.Fatalf("steps = %+v, want the DHCP client's state and last failure", step.steps)
	}
	if step.steps["dhcp_log"] != "Timestamp\nDHCP en0: INIT waiting\nDHCP en0: status = 'no server'" {
		t.Fatalf("dhcp_log = %q, want macOS's DHCP lines", step.steps["dhcp_log"])
	}
	wantArgv := []string{"/t/log", "show", "--start", time.Unix(0, 0).Local().Format(dhcpLogTime), "--style", "compact",
		"--predicate", `subsystem == "com.apple.IPConfiguration"`}
	if !slices.Equal(logArgv, wantArgv) {
		t.Fatalf("log argv = %q, want the join's window from its start %q", logArgv, wantArgv)
	}
}

func TestAJoinWhoseDHCPLogCannotBeReadNamesWhy(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOn, summary(true, redactedName))
	h.c.addressBound = 10 * time.Millisecond
	h.r.on(argJoin, hotspotJoins)
	h.r.on(argAddress, answer{code: 1})
	h.r.onPrefix(argDHCPLog, func([]string) answer { return answer{out: "log: denied", code: 64} })

	// Act.
	step := h.c.joinHotspot(context.Background(), reading{device: "en0"}, "")

	// Assert.
	if step.steps["dhcp_log_cause"] != "/t/log exited 64: log: denied" || step.steps["dhcp_log"] != nil {
		t.Fatalf("steps = %+v, want the unread log's cause", step.steps)
	}
}

func TestAJoinThatGotAnAddressReadsNoDHCPLog(t *testing.T) {
	// Arrange.
	h := newHarness(t).standing(pmsetOn, summary(true, redactedName))
	h.r.on(argJoin, hotspotJoins)

	// Act.
	step := h.c.joinHotspot(context.Background(), reading{device: "en0"}, "")

	// Assert.
	for _, call := range h.r.ran() {
		if strings.HasPrefix(call, argDHCPLog) {
			t.Fatalf("calls = %v, want no DHCP log read for a join that got an address", h.r.ran())
		}
	}
	if _, ok := step.steps["dhcp_log"]; ok {
		t.Fatalf("steps = %+v, want no DHCP log", step.steps)
	}
}

func TestJoinHotspotSeesTheOtherSpellingAsAlreadyJoined(t *testing.T) {
	// Arrange: configured straight, joined to the curly one.
	h := newHarnessFor(t, straightHotspot)

	// Act.
	step := h.c.joinHotspot(context.Background(), reading{device: "en0", link: link{joined: true, name: curlyHotspot}}, "")

	// Assert.
	if step.outcome.arm != hotspotAlreadyJoinedArm || h.r.count(argJoin) != 0 {
		t.Fatalf("outcome = %+v with %d joins, want already_joined and no join", step.outcome, h.r.count(argJoin))
	}
}

func TestJoinHotspotWithNoWifiInterfaceJoinsNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	step := h.c.joinHotspot(context.Background(), reading{}, "")

	// Assert.
	if step.outcome.arm != hotspotNoWifiInterfaceArm || h.r.count(argJoin) != 0 {
		t.Fatalf("outcome = %+v with %d joins, want no_wifi_interface and no join", step.outcome, h.r.count(argJoin))
	}
}

func TestJoinHotspotNamesAnUnreadableInterfaceAsFailed(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	step := h.c.joinHotspot(context.Background(), reading{wifiErr: errors.New("ipconfig exited 2")}, "")

	// Assert.
	if step.outcome.arm != hotspotFailedArm || step.outcome.detail != "the Wi-Fi interface could not be read: ipconfig exited 2" {
		t.Fatalf("outcome = %+v, want failed naming the unreadable interface", step.outcome)
	}
}

// TestEveryHeardFactSharesFactHeardsShape pins that the lid and the power
// source take their states through factHeard alike: a change is recorded
// once with its lock wait, and a repeated state is taken again with nothing
// recorded.
func TestEveryHeardFactSharesFactHeardsShape(t *testing.T) {
	cases := []struct {
		name string
		op   string
		hear func(h *harness)
	}{
		{name: "the lid", op: opLid, hear: func(h *harness) { h.hear(LidOpen) }},
		{name: "the power source", op: opPowerSource, hear: func(h *harness) { h.hearSource(PowerAC) }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t).standing(pmsetOff, summary(true, "Home")).withPowerSource(powerSourceUnheard)

			// Act
			tc.hear(h)
			tc.hear(h)

			// Assert
			changes := h.records(dlog.LevelInfo, tc.op)
			if len(changes) != 1 {
				t.Fatalf("%s INFO records = %+v, want one change for two hearings of one state", tc.op, changes)
			}
			if _, ok := changes[0].Context["lock_wait_ms"]; !ok || changes[0].Context["was"] != "unheard" {
				t.Fatalf("change record %+v, want it naming its lock wait and the unheard state it left", changes[0])
			}
			if n := h.r.count(argPmsetRead); n != 2 {
				t.Fatalf("pmset reads = %d, want the standing read afresh on each hearing", n)
			}
		})
	}
}
