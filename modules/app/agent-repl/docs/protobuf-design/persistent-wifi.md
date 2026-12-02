# Persistent wifi mode (lid-closed operation)

The owner's `laptop_keep_alive` script (in `~/bin`) toggles lid-closed operation:
it joins a phone hotspot, disables system sleep with `pmset`, and dims the
display, or undoes all three. The owner asked for it to move into agent-repl:
the daemon owns the reading and the change, Emacs triggers it over its one
daemon-level connection (`agent-repl-persistent-wifi-mode-toggle`, `SPC j w`),
and both Emacs and the webapp's topbar show the standing. The owner directed
that every protobuf decision be made without their input (2026-10-01).

## Core design principles

- **The standing is a fact about the machine, never a workspace.** It rides the
  daemon-level stream and a daemon-scoped rpc; the topbar repeats it on every
  workspace's strip as that component's own resolved copy.
  - Consequence: no `WorkspaceRef` anywhere in the new messages.
  - Does not claim: that the webapp may change the mode. The chip is a status.

## Landed changes

### 1. `agentrepl.v1.PersistentWifiState` (shared, `persistent_wifi.proto`)

- WHAT: two independent oneofs, `wifi {joined, not_joined}` and
  `mode {on, off}`. Each left unassigned means the daemon could not read that
  fact. `PersistentWifiJoined.network_name` is optional.
- WHY: the owner's chip has four drawn states which are exactly the product of
  "on a network?" and "would closing the lid keep it?"; neither fact implies the
  other, so one combined oneof would have had to enumerate the product.
- Consequences:
  - "Mode on" is read as `SleepDisabled 1` in `pmset -g`, the same test the
    script's `status` verb uses; `networkoversleep` and `womp` are written by the
    change but not read back.
  - "Joined" is read as `LinkStatusActive : TRUE` on the Wi-Fi interface in
    `ipconfig getsummary` AND an IPv4 address from `ipconfig getifaddr
    <device>` outside 169.254.0.0/16, NOT from the network name. The address
    joined the test on 2026-12-01: the phone's hotspot took every association
    from 12:15 to 12:34 and answered no DHCP (`status = 'no server'`), and the
    failover, reading the active link as joined, stood down while the Mac was
    offline. An active link with no routable address is not joined, so the
    failover keeps acting on it, and the loss record names the address. Verified on this host
    (macOS 26.2): `ipconfig getsummary`, `system_profiler SPAirPortDataType` and
    `wifi-util ssid` all withhold the name (`<redacted>` / empty), and
    `networksetup -getairportnetwork en0` wrongly answers "not associated" while
    en0 holds a DHCP lease. So the name is optional and usually absent.

### 2. `UpdatePersistentWifiMode` rpc (HOST MACHINE section)

- WHAT: request oneof `on | off | toggle`; success carries the re-read state
  plus the hotspot step's and the display step's outcomes; error oneof
  `power_settings_refused | mode_unreadable`.
- WHY: the script's `on|off|toggle` verbs, with the toggle resolved inside the
  daemon under the controller's lock so two quick toggles cannot both act on
  one stale reading (structurally impossible, not merely unlikely).
- Consequences:
  - The step order (hotspot, power, display) and the "only the power step can
    fail the request" rule are the script's, kept as the contract. The energy
    mode step (5) slots in before the display under the same rule.
  - Because network names are withheld on this host, turning OFF cannot tell
    whether the joined network is the hotspot: it answers
    `network_unreadable` and leaves nothing. Turning ON with an unreadable name
    attempts the join anyway, exactly as the script does. This is an accepted
    cost of porting the script faithfully; the script has the same blind spot.

### 3. `WatchDaemonResponse.persistent_wifi = 8`

- WHAT: the standing pushed as state on Emacs streams only, replayed to late
  subscribers, like `faults_standing`.
- WHY: Emacs has no topbar; the webview draws the same standing from its
  topbar view.
- Consequences:
  - The daemon reads the standing in its Prime step, before anything is
    served, so an Emacs `WatchDaemon` stream now ALWAYS opens with a
    `persistent_wifi` frame. The integration tests that asserted a fresh
    daemon's stream carries no frame now assert that of a webview stream, and
    the late-subscriber invariant test compares the first frame of the driven
    topic only, since an Emacs stream merges several standing topics.
  - Every harness that boots a real daemon (daemon integration, e2e Emacs
    layer) points `AGENT_REPL_PERSISTENT_WIFI_TOOLS_DIR` at stateful fake
    `sudo`/`pmset`/`networksetup`/`ipconfig`, so no test touches the real
    machine.

### 4. `frontend.v1.TopbarView.persistent_wifi = 13` (`TopbarPersistentWifi`)

- WHAT: a chip between the context chip and the warning chip, with its own
  `wifi` and `mode` oneofs (frontend vocabulary, resolved from the state above by
  the topbar resolver) and a daemon-composed tooltip.
- WHY: figma-to-idl; the frontend package cannot import `agentrepl.v1`, and the
  chip's arms are what it paints: wifi joined is a green glyph, not joined red,
  unread muted; mode on puts the glyph on a blue disc it is just inscribed in.
- Consequence: the chip's red and green are its own paints, not the
  render-colors status vocabulary (whose red means "agent working"); the chip
  is not a workspace status.

### 5. `UpdatePersistentWifiModeSuccess.energy_mode = 4` (2026-10-17)

Superseded in part by section 10: the energy mode now follows the lid-closed
quiet state, not the switch.

- WHAT: a fourth step between the power settings and the display. Turning the
  mode on runs `pmset -a powermode 1` (Low Power Mode). Turning it off runs
  `pmset -a powermode 2` (High Power Mode). The outcome oneof is
  `low_power | high_power | failed`.
- WHY: the owner asked that lid-closed operation also save battery, and that
  leaving it restore full speed.
- Consequences:
  - The energy step runs only after the power step took, so a refused power
    step still leaves everything as it was.
  - A failed energy step never fails the request: the machine stays awake
    whichever energy mode it runs in. It is reported inside the success and
    recorded at WARN, exactly like a failed display step.
  - The write goes through the same `sudo -n pmset -a` helper as the power
    settings, so the sudoers grant needs `powermode 1` and `powermode 2` lines
    (see the Setup section of `docs/USER-GUIDE.md`).
  - The energy mode is written, never read back, so the standing does not
    carry it.

### 6. The hotspot failover (2026-10-19, no wire change)

- WHAT: while the mode is on, every re-read that finds the Wi-Fi interface
  joined to nothing joins the configured hotspot
  (`daemon/internal/persistentwifi/failover.go`). A join that does not take is
  tried again on the next re-read, so the hotspot is rejoined within one
  cadence of it coming back in reach.
- WHY: the owner asked that persistent wifi mode guarantee the hotspot is
  joined once Wi-Fi connectivity is lost.
- Consequences:
  - The failover runs on the controller's re-read beat, under the same lock as
    `UpdatePersistentWifiMode`, so a beat never joins on a reading a mode change
    overturned.
  - The boot's Prime read (`Refresh`) never joins, so serving never waits on a
    Wi-Fi join; the first beat after boot does.
  - Only "joined to nothing" triggers it. Another joined network, including one
    whose name macOS withholds, is left alone.
  - Each distinct cause of a failover that cannot take is recorded once (WARN,
    or ERROR for an unconfigured hotspot), repeats at DEBUG, and the end of the
    failover at INFO.
  - The standing it publishes is the existing `PersistentWifiState`, so Emacs
    echoes the rejoin and the topbar chip turns green with no new message.

### 7. The hotspot failover backs off (2026-11-06, no wire change)

- WHAT: a failed failover join is retried on a schedule measured from the
  beat that first found Wi-Fi lost (`failoverBackoff` in
  `daemon/internal/persistentwifi/failover.go`): five seconds after the failure
  for the first five minutes, then a minute, then an hour from thirty minutes,
  and no join is started once three hours have passed.
- WHY: the owner asked that the hotspot be tried continually right after the
  loss, then less often, and not at all after three hours.
- Consequences:
  - The retry runs on the re-read beat, which waits five seconds after the
    previous beat returns, so the first tier's retry is exactly five seconds
    after the failure, and a later tier's within one beat of its due time.
  - The schedule restarts from nothing once a network is joined or the mode is
    off, so a give-up lasts until then.
  - Each back-off is recorded once at INFO, and the give-up once at WARN.

### 8. The failover rejoins a known network first (2026-11-13, no wire change; SUPERSEDED by section 11)

- WHAT: each failover attempt first cycles the Wi-Fi radio's power
  (`networksetup -setairportpower <device> off`, then `on`), reads the
  standing, and when no network is joined waits `knownNetworkSettle` (20s)
  for macOS's own auto-join before joining the hotspot
  (`rejoinKnownLocked` and `joinHotspotLocked` in
  `daemon/internal/persistentwifi/failover.go`). A radio that cannot be
  cycled, or a machine with no Wi-Fi interface, goes straight to the hotspot.
  The first read that finds Wi-Fi lost also records the radio's power
  (`networksetup -getairportpower`), the link summary, the lid, the quiet
  state, the display and the energy mode, once per loss.
- WHY: on 2026-11-12 Wi-Fi dropped with the lid closed, the failover tried
  only the hotspot, which an idle iPhone does not advertise, and the machine
  stayed offline for about 2.5 hours until the lid opened; the home network
  then rejoined by itself 9s later. macOS withholds the joined network's name
  (section 1), so no known network can be named to join; the radio cycle is
  the one request that makes macOS run its auto-join over every preferred
  network, and it is already how turning the mode off leaves the hotspot.
- Consequences:
  - The settle is two to three times the measured 9s rejoin. A network change
    that finds a network joined during the settle ends the failover, recorded
    at INFO with `awaiting_known_network`.
  - Each step's distinct cause is recorded once: a refused radio cycle at WARN
    (`knownCause`), a hotspot that cannot be joined at WARN, an unconfigured
    hotspot at ERROR. Without a hotspot the radio cycle still runs on the
    retry schedule.
  - The failover's outcomes stay records, never wire: the standing it
    publishes is the existing `PersistentWifiState`, so no proto arm was added.

### 9. The failover never gives up (2026-11-13, no wire change)

- WHAT: `failoverBackoff` keeps its five-second tier for the first five
  minutes, then retries every minute for as long as Wi-Fi stays lost with the
  mode on. The hourly tier and the three-hour give-up of section 7 are gone.
- WHY: on 2026-11-12 the machine stayed offline for about 2.5 hours with the
  lid closed, past the point the hourly tier retried at all usefully; an
  attempt a minute costs one radio cycle and one join, which is cheap against
  hours of lost agent work.
- Consequences:
  - Supersedes section 7's hourly tier and give-up; its back-off record is
    kept (INFO, once, at the step to a minute), and a hotspot cause is still
    warned once per distinct cause.

### 10. The energy mode follows the lid-closed quiet state (2026-11-13)

- WHAT: the energy mode is written only on the quiet state's two edges
  (`daemon/internal/persistentwifi/energy.go`). Entering it records the mode
  in use (the user's) in `persistent-wifi/energy-mode.json` under the state
  root, atomically and before the write, then sets Low Power Mode
  (`powermode 1`). Leaving it (the lid opened, the mode turned off, the lid
  unwatched) restores the recorded mode, then removes the record. The
  `UpdatePersistentWifiModeEnergyMode` arm `high_power = 2` is retired
  (`reserved`), and `restored = 4` (the `power_mode` restored, verbatim) and
  `unchanged = 5` are added.
- WHY: the owner ruling of 2026-11-13: "persistent wifi mode should only
  update the low vs high when the lid closes (switching to low when closing,
  restoring to whatever it was when opening)". Before it, every beat held the
  energy mode to section 5's rule (Low Power Mode with the mode on, High
  Power Mode under a closed lid on AC), so the owner's own switch to High
  Power Mode with the lid open was undone by the next beat.
- Consequences:
  - Supersedes section 5's directions: turning the mode on with the lid
    open, turning it off with no quiet state, any beat with the lid open, and
    the power source never write the energy mode. The AC rule is gone:
    closing always means Low Power Mode. Section 5's "written, never read
    back" no longer holds: the mode in use is read with the standing.
  - The record survives a restart, a handover or a crash while the lid is
    closed, exactly as the frozen set does: a daemon that enters the quiet
    state finding a record adopts it instead of recording the Low Power Mode
    it finds. With no record on leaving (a quiet state entered by an earlier
    build, or a record that could not be kept), nothing is restored, at INFO.
    A record that cannot be read writes nothing and is recorded at ERROR.
  - Every step decides by state and is retried on the next beat: while the
    quiet state stands and Low Power Mode does not, it is set again; while it
    does not stand and a record is kept, the restore is tried again, and the
    record kept until it takes. A restore whose mode is no longer the Low
    Power Mode the quiet state set (the user chose another since) forgets the
    record, so the user's choice stands. Each distinct failure is recorded
    once at ERROR (`daemon.persistentwifi.energy`).
  - The thaw guard restores the record too (`GuardRestoreEnergy`), once no
    daemon owns the quiet state, by the same decision: it exists to undo
    what the quiet state leaves on the host when no daemon is left to undo
    it, and an opened lid with no daemon would otherwise stay in Low Power
    Mode. It runs after the guard releases the frozen set's exclusive hold,
    so a booting daemon's bounded wait covers the thaw alone; a daemon
    booting meanwhile reaches the same answer by state.
  - The sudoers grant gains `powermode 0`, since the mode restored may be
    Automatic (`docs/USER-GUIDE.md`).

### 10a. Low Power Mode under a closed lid follows the power source (2026-11-14, comments only)

- WHAT: the power source is a heard fact, like the lid
  (`daemon/internal/persistentwifi/power.go`): IOKit's limited-power
  notification (`IOPSCreateLimitedPowerNotification`, read by
  `IOPSGetProvidingPowerSourceType`) in `notify_darwin.go`, a fake socket or
  fixed state through `AGENT_REPL_PERSISTENT_WIFI_POWER_SOURCE` beside the
  fake lid. `energyWanted` (`energy.go`) is the one decision: the quiet state
  on battery lowers (recording the mode in use first, as section 10); on AC
  power, or with the quiet state left, a recorded mode is restored; with the
  lid, or under a closed lid the power source, not yet heard, nothing is
  written. An unwatched power source is never a battery.
- WHY: the owner ruling of 2026-11-14: with the lid closed on AC power Low
  Power Mode must not be engaged; losing AC power under the closed lid
  engages it; regaining AC power with the lid still closed disengages it.
- Consequences:
  - Supersedes section 10's "the power source never writes the energy mode"
    and "closing always means Low Power Mode". Every change of power source
    is an edge (`WatchPowerSource`), held by state like the lid's, so a
    failed write is retried on the next beat.
  - Durable across a restart by the same record: a successor booting under
    a closed lid writes nothing until both facts are heard, then adopts the
    record on battery or restores it on AC. Before this, a beat that ran
    before the lid was heard restored the record and the lid then lowered
    again.
  - Every engage and disengage is recorded at INFO under
    `daemon.persistentwifi.energy` with the trigger (`lid_closed`,
    `power_source_battery`, `power_source_ac`, `lid_open`, ...) and the
    decision's reason (`because`); every change of power source at INFO
    under `daemon.persistentwifi.power_source`, and a watch that failed at
    ERROR.
  - No wire change: the standing carries no power source.

### 11. The failover rejoins saved networks by name, lid closed only (2026-11-13, no wire change; SUPERSEDED by section 12)

- WHAT: the failover acts only while the lid-closed quiet state stands, and
  only once Wi-Fi has stayed lost for `failoverLossGrace` (20s). Each attempt
  joins the owner's saved networks by name, in the preference order
  `networksetup -listpreferredwirelessnetworks` lists them, with `networksetup
  -setairportnetwork` (macOS supplies each password from the keychain), and
  then the configured hotspot, which is never tried twice
  (`rejoinSavedLocked` and `joinHotspotLocked` in
  `daemon/internal/persistentwifi/failover.go`). It never power-cycles the
  radio. Section 8's radio cycle and settle are removed.
- WHY: at 13:25 on 2026-11-13, with the lid open, the radio cycle ran 71ms into
  an ordinary network switch and cut the owner's connection twice. The cycle
  rested on an unverified assumption, that macOS will not rejoin a known
  network while the lid is closed, and section 8's premise was wrong: the
  saved networks' names ARE readable without location permission; only the
  joined network's name is withheld.
- Consequences:
  - With the lid open the failover does nothing: macOS roams on its own and
    the owner is present. A loss that ends within the grace is recorded at
    DEBUG and acted on not at all.
  - Saved network names are the owner's: the failover's records name how
    many there are and which index was tried, never a name.
  - The loss record (radio power, link summary, lid, quiet state, display,
    energy mode) stays, now written for a lid-closed loss, so the next one
    shows whether macOS powered the radio down or only disassociated.
  - Turning the mode off still leaves the hotspot with `wifi-util disconnect`
    and a radio restart when that does not take; that is the owner's own
    request, not the failover.

### 12. Only known networks in sight, at once; the hotspot left after a minute (2026-11-14, no wire change; its known-network step SUPERSEDED by section 13)

- WHAT: with the lid closed and the mode on, a Wi-Fi interface joined to
  nothing is answered AT ONCE, with no grace: a saved network that a scan sees
  now, in the owner's preference order, then the hotspot. No saved network out
  of sight is tried, and no unknown network ever is
  (`joinVisibleKnown` in `daemon/internal/persistentwifi/failover.go`). The
  hotspot is never left with the lid closed (owner ruling, 2026-11-18, which
  retired the one-minute dwell that left it for a saved network in sight;
  SUPERSEDED by section 18: macOS never leaves a working network for a known
  one, so it did not take a saved network once the lid opened either).
- WHY: on 2026-11-14 an attempt joined every saved network in turn, each
  unbounded and recorded only at DEBUG; it ran three minutes with the lid
  closed, never reached the hotspot, and the owner lost the connection. The
  owner ruled: join only what macOS knows and can see, then the hotspot;
  connect at once with no connection, and leave the hotspot for a known
  network only once it has been in sight for a minute. On 2026-11-18 the dwell's join of a known network failed and dropped the
  hotspot, and a later switch took a network that dropped seven minutes on;
  each time the hotspot could not be rejoined unattended ("Could not find
  network", -3900 tmpErr), likely because an idle iPhone hotspot stops
  broadcasting until Instant Hotspot wakes it. The owner retired the dwell.
- HOW THE NAMES ARE READ: macOS names Wi-Fi networks only to an app allowed
  Location Services, so the scan is agent-repl's Wi-Fi helper app
  (`wifi-helper/`, CoreWLAN), launched with `open` so the permission is the
  helper's own, answering in a file (`scan.go`). The installer builds it
  (`app_build`, rebuilt only when its sources change, so macOS keeps the
  permission) and asks for the permission once (`location_permission`).
- Consequences:
  - locationd serves one instance of the helper's bundle at a time, so an
    instance becomes its client only from the client seat, an flock
    (`wifi-helper/seats.swift`): an ask holds every seat while it waits on
    the owner, and a scan launched meanwhile answers `awaiting_owner` at
    once; a scan waits out at most one scan ahead of it, bounded at 9s. On
    2026-11-16 an ask left waiting held the bundle and every scan timed out
    unheard. A deploy that installs a rebuilt helper stops the replaced
    build's waiting asks (`persistentwifi.StopAsks`), and the next scan asks
    again from the installed helper.
  - A scan is bounded at 20s (one measured 3.9s, two back to back 7.8s). Each join is recorded at INFO
    with its duration, bounded at 30s until those records measure it
    (`org/todo.md`).
  - Without the permission a scan names nothing: it is recorded once at
    ERROR, and only the hotspot is joined.
  - While on the hotspot with the lid closed, the helper scans every 15s; it
    scans once when the quiet state begins joined, to learn whether that is
    the hotspot, and not at all otherwise.
  - Supersedes section 11's saved-network walk and the 20s grace.

### 13. The failover joins only the hotspot; saved networks are macOS's (2026-11-26, no wire change; a known network in sight for over 30s SUPERSEDED by section 18)

- WHAT: with the lid closed and the mode on, a Wi-Fi interface joined to
  nothing is answered by joining the configured hotspot, and nothing else.
  The failover's known-network step (`joinVisibleKnown`) and the
  `AGENT_REPL_PERSISTENT_WIFI_JOIN_KNOWN` setting that turned it off are
  removed (owner ruling, 2026-11-26).
- WHY: macOS's own auto-join rejoined saved networks with the lid closed
  (2026-11-26 13:06:52 and 13:08:12, `airportd` `Joining network` on
  `trigger=assoc_failure`), while the daemon's rejoin of them raced it. The
  owner had run with the step turned off since 2026-11-20.
- Consequences:
  - The attempt's survey (section 12's scan and the hotspot's sighting,
    Bluetooth, the lid, the display and the power) is unchanged.
  - Every hotspot join keeps its one record (`hotspotJoinRecord`).
  - THE JOIN NEVER UNDOES A NETWORK MACOS REJOINED: the standing is read
    again right before the hotspot join (`stillLost`), and a network joined
    meanwhile stands the failover down. On 2026-11-26 13:08:04 an attempt
    whose survey began while the link was down joined the hotspot six
    seconds after the Mac was back on a network, and the join dropped it.

### 14. The hotspot is joined through Instant Hotspot (2026-11-26, no wire change)

- WHAT: every hotspot join, the mode turning on and the failover alike, is
  the Wi-Fi helper's `hotspot` verb (`Host.JoinHotspot`;
  `wifi-helper/hotspot.swift`, `wifi-helper/sharing.swift`): sharingd's
  Instant Hotspot (`SFRemoteHotspotSession`, a private API) asks the phone
  over Bluetooth to start its hotspot and answers its network name and
  current password, and CoreWLAN joins that network with that password. The
  password never leaves the helper. Linux keeps `nmcli` against its saved
  connections.
- WHY (2026-11-26 diagnosis): in 14 days, 198 of 199 lid-closed failover
  surveys found the hotspot `not_visible`, and every one of 198 joins by name
  failed. An idle iPhone stops broadcasting its hotspot; macOS's own
  auto-hotspot was refused with the lid closed (`Hotspot is not allowed ...
  error=(45 'Screen is locked or Device sleeping')`); and the one join that
  saw the hotspot failed `-3900 tmpErr`, the saved password dating from
  2023. A probe drove sharingd with the lid closed and the screen off: five
  asks succeeded in 1.1-1.6s with no user activity declared, and a join with
  the password sharingd gave took the hotspot and was online.
- Consequences:
  - THE PRIVATE API IS CHECKED, NEVER WORKED AROUND (owner ruling,
    2026-11-26): every class and selector is checked before use, and a
    missing one is a join stopped at `browse_failed`, recorded with the
    failover's join record and its de-duplicated cause.
  - Each join's record names the stage it stopped at (`browse_failed`,
    `no_phone`, `enable_failed`, `not_visible`, `join_failed`, `joined`)
    and each step's milliseconds (`browse_ms`, `enable_ms`, `scan_ms`,
    `join_ms`).
  - A join is bounded at 42s, three times the 14s measured end to end; the
    helper bounds each step inside it (browse 6s, ask 4s, scan 9s, join 20s).
  - MACOS'S OWN AUTO-JOIN MAY TAKE THE HOTSPOT FIRST: the hotspot is a saved
    network, and on 2026-11-26 macOS joined it 2.1s after the phone started
    it, before the helper's scan ended. The helper checks before its scan and
    before its join, and a hotspot already joined is answered `joined` with
    `joined_by: macos`, never joined a second time.


### 15. Persistent wifi is its own service (2026-11-26, a new `persistentwifi.v1` contract; the topbar's wire is unchanged)

- What changed:
  - The controller (`daemon/internal/persistentwifi`), the application
    freezer (`daemon/internal/appfreeze`) and the thaw guard moved out of
    the daemon into their own launchd and systemd service,
    `com.agentrepl.persistent-wifi` (`daemon/cmd/agent-repl-wifi`). The lid
    and power-source watchers, the `pmset` settings, the display sleep, the
    freeze and the Wi-Fi failover (sections 13 and 14, unchanged) run there.
  - The daemon keeps `UpdatePersistentWifiMode` and the standing the topbar
    watches (`agentrepl.v1.WatchDaemonResponse.persistent_wifi`), and
    passes both through to the service (`daemon/internal/wifirpc`).
  - New contract `persistentwifi.v1.PersistentWifi`
    (`proto/src/persistentwifi/v1/`): `UpdateMode` carries the service's own
    `UpdatePersistentWifiModeRequest` and `UpdatePersistentWifiModeResponse`
    (`update_mode_messages.proto`), and `WatchStanding` streams its own
    `PersistentWifiState` (`standing.proto`; the current standing first, then
    every change). The package imports no core proto package: the messages
    are the topbar's respelled one to one with the same field numbers, and the
    daemon translates between them (`daemon/internal/wifitranslate`), so a
    change to a core proto never rebuilds or redeploys the service. No message
    of the topbar's wire changed; one
    `DEPLOY_COMPONENT_PERSISTENT_WIFI` value and one footer
    `persistent_wifi` arm were added so the deploy's progress line names the
    service.
- Why: a daemon restart or deploy stopped the failover, so a deploy that
  landed with the lid closed and Wi-Fi down left nothing rejoining until the
  new daemon was up, and a fault in the Wi-Fi code took the daemon down.
- Consequences:
  - THE SERVICE'S SOCKET IS A SOCKET HOLDER'S
    (`com.agentrepl.sockethold.persistent-wifi`), so the daemon's connect
    queues until the service accepts. The daemon follows the standing per
    CONNECTION: a stream that ends after serving a standing is reopened at
    once and is told the current standing again; a connection that never
    served one and was not answered by the service ends the follow with an
    error instead of spinning (`wifirpc.Client.Run`). No fallback stands in
    for the service: while it is unreachable the standing says so.
  - THE LID-CLOSED QUIET STATE REACHES THE DAEMON AS THE STANDING'S `quiet`
    ARM. The daemon moves its own view gate (`viewquiet`) from it, so its
    views stop and its page views freeze exactly as before; the gate's
    metrics (`agentrepl_view_renders_skipped_total`) stay on the daemon. The
    controller no longer holds the gate. The gauge (`agentrepl_lid_quiet`)
    and the freeze counters (`agentrepl_app_freezes_total`,
    `agentrepl_app_thaws_total`) are the service's, on its own
    `persistent-wifi` metrics registry (`wifimetrics`).
  - THE STATE ROOT'S FROZEN SET AND ENERGY RECORD KEEP THEIR PLACE
    (`persistent-wifi/` under the state root), so a frozen set a daemon left
    is adopted by the service and thawed. The thaw guard is the service's
    child now and guards the service's life: a service that dies with the lid
    closed leaves its guard to thaw the set, and its next boot adopts any
    that remains.
  - THE SERVICE'S SOURCE STAMP IS ITS OWN PACKAGE CLOSURE
    (`bin/lib-deploy-stamp.sh`, `agent-repl-wifi`), so a daemon deploy that
    changes nothing the service compiles from leaves it running.
  - THE PER-USER SETTINGS REACH THE SERVICE BY ITS DEFINITION, not by a
    shell profile: `AGENT_REPL_PERSISTENT_WIFI_HOTSPOT` and
    `AGENT_REPL_PERSISTENT_WIFI_FREEZE_APPS` are rendered into the service's
    launchd or systemd definition from the environment the installer or the
    deploy renders it in (`env_passthrough`). A changed value takes effect
    when the definition is rendered again.
  - THE INSTALLER CHECKS AND PROPOSES THE FREEZE LIST. The `freeze_apps`
    requirement (`persistent-wifi-freeze-apps`) runs `agent-repl-wifi
    freeze-config`, which reports what the value freezes through the same
    refusals the service starts under (`none` exits 3: nothing frozen). The
    install skill then runs `agent-repl-wifi freeze-survey`
    (`appfreeze.Survey`: macOS `top -l 2 -s 3 -o power`, Linux two `ps` CPU
    samples, plus `appfreeze.SurveyTraffic`: macOS `nettop -P -L 2 -s 3 -d
    -x -t wifi`, Linux two `ss -tinp` samples, bounded at 17s, 2.5 times the
    6.8s the macOS samples took together on 2026-12-02), which prints the
    applications ranked by network traffic then energy, minus those
    configured, `neverFrozen`, agent-repl's own, `claude` or a VPN (a VPN's
    bytes are other applications' and are noted, never attributed), and
    writes the user's chosen list as the variable.
  - THE INSTALLER CHECKS THE HOTSPOT'S LOW-DATA SETTING. The
    `hotspot_low_data` requirement (`persistent-wifi-hotspot-low-data`) runs
    `agent-repl-wifi hotspot-data check|set|confirm`
    (`hotspotdata.Check`, `Set`, `Confirm`). Linux reads and sets
    NetworkManager's `connection.metered` on the hotspot's connection. macOS's
    per-network Low Data Mode is in a root-only plist and has no command, so
    the owner switches it in System Settings and `confirm` records it.
  - THE ONE-TIME UNDO OF AN EARLIER BUILD'S LID DIM STAYS (owner ruling,
    2026-11-26): at startup the service reads the `persistent_wifi_lid_dim`
    row from the daemon's state database (`cmd/agent-repl-wifi/lidim.go`,
    which never creates the file or the table), sets the display back to the
    kept level and clears the row, with `restoreLegacyDimLocked`'s error
    records and tests unchanged.
  - A SERVICE THE DAEMON CANNOT REACH IS A STANDING, NEVER A STALE ONE. New
    arm `PersistentWifiState.service_unreachable` (in both packages) (field 11, a
    `detail` string), set only then, with every other field unset. The
    client publishes it from daemon start until the first connection serves
    and the moment a serving connection ends, before reopening; it carries no
    quiet state, so the daemon's views lift (`wifiStandingReceiver`). The
    chip draws it as every fact unread (the muted glyph the contract
    promises the tooltip explains) with a tooltip sentence naming the arm and
    its detail; a distinct paint is a look-and-feel call left to the owner.
    Emacs decodes the arm as `:service-unreachable` (`(:detail TEXT)`) and
    echoes it as the one line "persistent-wifi service unreachable: DETAIL".
    The daemon's boot no longer waits on the service
    (`wifirpc.Client.Start`, in place of a boot read). A connection the
    service accepts but never answers is recorded at ERROR once, at the
    first-standing bound, and kept, waiting on the held socket. A service
    that is shutting down refuses a new watch with Unavailable (with response
    headers, so it is told apart from a failed dial), and the client reopens
    on a fresh dial that queues on the held socket for its replacement.
  - THE QUIET STATE'S ORDER IS A CONTRACT: `leaveQuietLocked` and
    `enterQuietLocked` publish the standing carrying the quiet change as a
    step of its own, where `views.Set` once stood (before the freeze and the
    display sleep on entry, before the display wake on leave), and the
    controller tests pin the order against the fake runner's and freezer's
    calls.
  - ONE VALIDATOR: `persistentwifi.ValidateUpdate` is the only constructor of
    `ValidUpdate`, which `Controller.Update` takes, and both the daemon's
    topbar handler and `wifirpc.Server.UpdateMode` validate through it.
  - THE SERVICE PROTECTS EVERY CONNECTED DAEMON'S PROCESS TREE from its
    freeze: it reads each connection's peer pid from the kernel
    (`LOCAL_PEERPID`, `SO_PEERCRED`; a pid it cannot read refuses the
    connection and is recorded) and `appfreeze.Protection.Selves` names those
    pids with its own while their connections live.
  - EVERY TIMEOUT IS FIVE TIMES ITS MEASURED EXPECTED TIME (owner ruling,
    2026-11-26). The first-standing bound (2.1s) is five times the live
    daemon's worst standing read, 412ms over 205 reads, which a connection
    made while the service starts waits on. The service's drain, loop stop and
    probe dial and the server's header read were sized first at five times an
    idle-host measurement (drain 0.33ms, loop stop 0.25ms, dial 24us, header
    1.31ms) and fired in a merge gate at 90% host load (a loop stop past 2ms),
    so each is 100ms until the loaded stops are measured: the service records
    each stop's own times (`drain_us`, `loops_us`), and the bounds are
    re-sized from them.
  - The daemon's deploy still stops the Wi-Fi helper's waiting asks
    (`persistentwifi.StopAsks`) with the tools it resolves itself
    (`persistentwifi.ToolsFromEnv`); the helper app is still launched per job
    with `open`, now by the service.

### 16. Joined needs an address; the mode change touches no network (2026-12-01)

- WHAT: `PersistentWifiJoined` (both `persistentwifi.v1` and `agentrepl.v1`)
  now means an active link that holds an IPv4 address a network gave it; an
  active link with no address, or only a self-assigned 169.254.0.0/16 one, is
  `not_joined` (comments only). `UpdatePersistentWifiModeSuccess.hotspot = 2`
  is removed and reserved in both packages, and every
  `UpdatePersistentWifiModeHotspot*` message is deleted: turning the mode on
  or off never joins, leaves or disconnects from any network. The contract's
  step order is now power, energy mode, display.
- WHY (owner rulings, 2026-12-01): the hotspot was diagnosed broken since at
  least 2026-11-26. The phone took every association and answered no DHCP,
  and the failover read the active link as joined and stood down while the
  Mac was offline. The owner then ruled that toggling the mode must only arm
  the failover and change the power settings: "toggling the mode should just
  enable autoconnect to hotspot if wifi is lost", and turning it off must not
  touch Wi-Fi either. With no network step left, the hotspot outcome had no
  producer on the wire.
- Consequences:
  - The failover still joins the hotspot, and its join outcome (joined,
    already joined, no Wi-Fi interface, failed) is now a Go-internal
    `persistentwifi.hotspotOutcome` rather than a proto message: it was only
    ever recorded in the failover's log records, never sent.
  - `wifitranslate`'s hotspot mapping, the elisp wire decoder's hotspot arms
    and `agent-repl-persistent-wifi--hotspot-text` are deleted with the
    field; the toggle's echo names the power, energy and display steps only.
  - `leaveHotspot`, `restartRadio`, `stillOnHotspot` and the `Host`'s
    `Disconnect`, `CanDisconnect` and `SetRadio` lose their only caller and
    are removed, with wifi-util's tool path where nothing else reads it.
  - A topbar Wi-Fi chip now reads not joined while a link has no address,
    which is a visible change the owner was told of.

### 17. A join is a join with an address; the helper joins explicitly (2026-12-01, reworked 2026-12-02, no wire change)

- WHAT: the Wi-Fi helper's hotspot verb asks the phone through sharingd to
  start its hotspot, scans for it and joins it with CoreWLAN's
  `associate(to:password:)` and the password sharingd gives, as before
  2026-12-01 (stages `joined`, `not_visible`, `join_failed`; `joined_by:
  macos` when macOS's own auto-join took it first). The daemon then waits for
  the hotspot's address, bounded at 6s (2.6 times the 2.3s DHCP bind measured
  2026-12-01), and only an address makes the join's outcome `joined`.
  Abandoning a helper launch (the lid opening, a bound) kills that launch's
  helper. The join's bound is 42s, 3 times the 14s the ask, scan and
  associate took together (2026-11-26 13:07:49-13:08:03).
- WHY: for one day (2026-12-01) the helper waited for macOS's own join
  instead, because its associate was suspected of rewriting the saved
  `Dodge’s iPhone` profile behind the hotspot's DHCP silence. That was
  wrong: the silence was a VPN, Private Relay or profile on the phone. And
  macOS does not join the hotspot by itself after sharingd starts it: 22
  attempts with the regular Wi-Fi forgotten (2026-12-02 15:40-15:49) each
  saw the hotspot at -38 dBm, started it, and ended at `not_joined` after the
  5s wait, with the saved profile present. Every real success (2026-11-30
  10:53:37, 2026-12-01 12:15:22) came from the helper's associate. The
  `joined` records of 2026-12-01 21:42 came from a link still associated.
- Consequences:
  - The join's record names, besides each step's time (`browse_ms`,
    `enable_ms`, `scan_ms`, `join_ms`), whether the address came, the
    address and its time, the DHCP client's `State` and `LastFailureStatus`
    from `ipconfig getsummary`, whether the hotspot was in
    `networksetup -listpreferredwirelessnetworks` before and after the join,
    and, when no address came, configd's own IPConfiguration log lines for
    the join's window (`log show`, the last 60).
  - A hotspot that connects and gives no address is a failed join, retried on
    the failover's schedule.

### 18. Known Wi-Fi supersedes the hotspot (2026-12-02, no wire change)

- WHAT (owner ruling, 2026-12-02): with the lid closed and the mode on, a
  known network (one in `networksetup -listpreferredwirelessnetworks`, other
  than the hotspot) wins over the phone hotspot
  (`daemon/internal/persistentwifi/supersede.go`).
  - An attempt of the failover never joins the hotspot while a known network
    is in sight (`chooseOnLoss`): it leaves the network to macOS's auto-join,
    and joins it itself once it has been in sight for more than 30s.
  - While the Mac is on the hotspot, the hotspot watch scans every 10s and
    joins a known network once it has been in sight for more than 30s
    without a break (`watchStep`). A scan that does not see it, or one that
    could not be read, restarts its wait. The watch scans once when the Mac
    is joined, to learn whether the network is the hotspot, and not again
    until the network changes while it is not.
  - Every join names the network the daemon read the interface on when it
    chose the join (`--from`), and the helper associates only while the
    interface is still on it or on none (`wifi-helper/hotspot.swift`'s
    `joinGuard`): the hotspot join checks right after the phone's wake and
    right before its associate, the known join right before its join. A refusal is the stage `on_other_network`, never a
    failure.
  - The known join is the helper's `join` verb, run as `networksetup
    -setairportnetwork <device> <ssid>` with no password, which scans for the
    network and joins it with the credentials macOS holds. CoreWLAN's
    `associate(to:password: nil)` was tried first and failed with `tmpErr`
    after 843ms on SpectrumSetup-9D, having dropped the hotspot (2026-12-02
    17:46:14); macOS's own auto-join then took the network. Whether
    `networksetup` joins a secured saved network unattended is unverified (no
    network may be switched while developing): a failure is a `join_failed`
    that bars the network, and the failover takes the Mac back to the hotspot.
    A failed join may leave the Mac on no network, and that is left to the
    failover, which already handles every loss of Wi-Fi, instead of a second
    recovery path in the join. Its bound is 42s, three times the 14.1s of its
    two steps measured apart: a scan for one network 4.2s (2026-11-26) and
    airportd's join of a saved network 0.57s to 9.9s over five auto-joins
    (2026-12-02); the helper's own bound is 35s. The wait for the address is
    the hotspot's, 6s (`addressBound`; known networks bound in 0.99s to 2.15s
    over ten joins, 2026-12-02).
- WHY: on 2026-12-02 the Mac stayed on the hotspot with 282 Burger Guest
  saved, set to auto-join and in range: macOS never leaves a working network
  for a known one, lid open or closed, so section 12's "the hotspot stays"
  left the Mac on the phone indefinitely. Its reason, an idle hotspot that
  stops broadcasting and cannot be rejoined unattended, no longer holds,
  because the failover wakes the phone through sharingd (section 14). And a
  known network macOS joined during the hotspot join's 2-8s of wake and scan
  was dropped by the hotspot's associate, whose only check was whether the
  hotspot itself was already joined.
- WHICH GUARANTEE IS STRUCTURAL:
  - IMPOSSIBLE: the hotspot is joined while the attempt's own scan saw a
    known network in sight; the hotspot's associate drops a network macOS
    joined before the helper's last check.
  - Only UNLIKELY: macOS finishing a join in the microseconds between the
    helper's last check and CoreWLAN's associate, or a known network coming
    into sight after the survey. Both land the Mac on the hotspot, and the
    watch leaves it for the known network 30s later, so every interleaving
    ends on the known network.
  - On Linux the guard is a read before `nmcli device wifi connect`
    (`linuxHost.onlyFrom`): only UNLIKELY across the whole call.
  - The guard reads the interface's network through CoreWLAN, which names it
    only to a helper allowed Location Services; without the permission the
    scans fail too, which is recorded at ERROR once.
- NO PING-PONG: a known join that does not take (the helper fails, or no
  address comes within 6s) bars that network. A barred network is never
  chosen, by the watch or as a reason to keep off the hotspot, until a scan
  finds it out of sight (recorded) or the quiet state ends. The failover's
  loss handling then takes the Mac to the hotspot even with the barred
  network in sight, and the Mac stays there.
- Consequences:
  - Every decision is recorded through the controller's logger: each
    attempt's choice (`join_hotspot`, `wait_for_known`, `join_known`) with
    every known network in sight, its time in sight and signal, the barred
    ones and why; each watch decision (INFO on a change, DEBUG while it
    repeats); each known join's one record (`joinStepRecord`, as the
    hotspot's, with `scan_ms` and `join_ms`); a bar, and its lift.
  - With the lid open, or the mode off, neither the failover nor the watch
    runs, and every sighting and bar is forgotten.
  - The Run loop keeps its one timer: the sooner of the failover's retry and
    the watch's next scan (`nextStepIn`).

### 19. On the hotspot: slower background network work, and an opt-in WARP pause (2026-12-02)

The owner approved, on 2026-12-02, cutting how much traffic the Mac sends
while it is on the phone hotspot, from the runtime side.

**The wire.** `persistentwifi.v1.PersistentWifiState.on_hotspot = 13` and
`agentrepl.v1.PersistentWifiState.on_hotspot = 13` (`PersistentWifiOnHotspot`,
empty), translated one to one. The service sets it exactly while the joined
network is the configured hotspot (`AGENT_REPL_PERSISTENT_WIFI_HOTSPOT`), by
`persistentwifi.OnHotspot`, the one reading of it (either apostrophe
spelling). A withheld network name, no network and no configured hotspot
leave it unset, and so does a standing the daemon publishes for a service it
cannot reach.

**The pace.** `daemon/internal/hotspotpace` holds whether the standing says
the Mac is on the hotspot, and paces a job between its normal cadence and a
slower hotspot one. A wait starts again the moment the pace changes, so
leaving the hotspot never waits out a slow interval. The daemon's standing
receiver moves the daemon's pace. The Watcher service links no core proto
(`services/AGENTS.md`), so it follows the daemon's reading rather than the
service's standing: `watcher.v1.WatcherHost.WatchHotspot`, a stream scoped to
its connection that sends the current reading first and then every change.
The Watcher reopens it after a daemon restart, and while none is open its
polls keep their normal pace. A watch that never served is recorded at ERROR,
and one that ended after serving at INFO; neither stops a follow.

**The inventory.** Every periodic job agent-repl runs that reaches the
network rather than loopback, as of 2026-12-02, and what happens on the
hotspot:

| Program | Job | Normal cadence | On the hotspot | Why |
| --- | --- | --- | --- | --- |
| daemon | `repodivergence`: `git fetch` of each registered repository's branch | 1m | **15m** | The daemon's most frequent remote call. It feeds the sidebar's ahead/behind and the main checkout's sync; no running turn waits on it. |
| Watcher | `prwatch` owned tier: `gh` reads of owned pull requests | 5s | **1m** | Only notices wait on it. A minute keeps a queued pull request's notices within one. |
| Watcher | `prwatch` other tier: followed and linked pull requests, merge queues, workflow runs | 30s | **5m** | Only notices wait on it. |
| Watcher | `slackwatch` thread poll (threads no echo pipe carries) | 15s | **2m** | A message in such a thread is read later; no turn waits on it. |
| Watcher | `slackwatch` reaction poll | 20s | **2m** | A reaction trigger is noticed later; no turn waits on it. |
| Watcher | `slackwatch` echo-pipe streams (30s window) | held stream | unchanged | A held stream carries only what arrives; its window is the rotation that notices a hung stream, not a poll. |
| Watcher | `prwatch` reach back-off probe | 5s doubling to 1m | unchanged | Runs only while GitHub is unreachable. |
| daemon | `gnsauth` probe (`gns whoami`) | 3m | unchanged | Keeps the GNS credential agents' own `gns` calls use mid-turn. |
| daemon | `cachelapse` prompt-cache keep-alive (a billed vendor call per workspace) | 52m | unchanged | The beat is timed inside the vendor cache's one-hour life, so any slowing lets the cache lapse: the choice is keeping or dropping it, which changes the bill, and is the owner's. |
| daemon | `netstate` reachability probe | 5s | unchanged | Runs only during an outage, and held session starts wait on its answer. |
| news digest | daily fetch and condense | 24h | unchanged | Once a day. |
| shim | network-resume probe, vendor-error retry | 5s, 30s | unchanged | A running turn's own recovery path. |

Emacs's timers, the webapp's intervals, the store, the sidecar, the metrics
scrape and the persistent-wifi failover's own retries reach no remote host.
The vendor CLI's own background traffic (its remote-control bridge, OAuth
refresh and MCP servers) and the gns-sockets plugin's poll are not
agent-repl's to pace.

**The WARP pause.** `AGENT_REPL_PERSISTENT_WIFI_PAUSE_WARP=on` (default
off, since an employer can require the VPN; the install asks) disconnects a
connected Cloudflare WARP while the Mac is on the hotspot (`warp-cli
disconnect`), and connects it again (`warp-cli connect`) when the Mac is on
any other network or none, when the setting is turned off, and when the
service stops (`daemon/internal/persistentwifi/warp.go`).

- The decision reads states after every read of the standing
  (`warpPauseWanted`), so a restart or a repeated report reaches the same
  answer. A withheld network name keeps whatever stands.
- Only a WARP the service disconnected is connected again: the pause is
  recorded in `persistent-wifi/warp-paused.json` before the disconnect, and a
  WARP already disconnected on the hotspot is left alone, read once per stint
  there.
- No pause outlives the service. Its own stop connects WARP again
  (`Controller.ResumeWarp`, deferred in the service's `run`), and any other
  death is the thaw guard's, which connects WARP again from the record when no
  successor owns it (`GuardResumeWarp`). A successor that boots on the hotspot
  pauses WARP again through its first read.
- Each pause and resume is recorded at INFO under
  `daemon.persistentwifi.warp`, and each failure at ERROR once per distinct
  cause, then tried again on the next read.
- Each `warp-cli` call is bounded at 40ms. `warp-cli --accept-tos status`
  was measured 2026-12-02 at load average 7, 30 runs: median 13ms, worst
  16ms. `disconnect` and `connect` are the same one request to the WARP
  daemon, but were not measured, since that changes the machine's WARP state;
  every call's record carries its time (`status_ms`, `disconnect_ms`,
  `connect_ms`), so the first live pauses confirm the bound.
