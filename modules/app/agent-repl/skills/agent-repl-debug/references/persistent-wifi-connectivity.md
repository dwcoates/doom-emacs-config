# Persistent wifi connectivity

Question: why does the Mac have no internet on Wi-Fi or the phone hotspot
under persistent wifi? Select it for no internet, a hotspot join that gets no
address, or hotspot failover that does not recover. Everything here is
read-only: diagnosis never joins or leaves a network; the owner makes network
changes.

## 1. Evidence first

- Join records of the persistent-wifi service, read from the shared logs with
  `bin/logs.sh` (`references/structured-logs.md`). Each hotspot join records
  `address_came`, `address_ms`, `dhcp_state`, `dhcp_last_failure`, and, when no
  address came, `dhcp_log` (configd's DHCP lines). Source:
  `daemon/internal/persistentwifi/change.go`.
  The helper joins the hotspot itself (CoreWLAN `associate(to:password:)`)
  after the phone starts it, because macOS does not join it on its own; the
  record's `stage` says where a join ended (`joined`, `not_visible`,
  `join_failed`, `enable_failed`, `no_phone`, `browse_failed`), with
  `enable_ms`, `scan_ms` and `join_ms`. A `joined_by: macos` says macOS's
  auto-join took it first.
- `ipconfig getifaddr en0`: an address means really online; a link with no
  address is not joined. `ipconfig getsummary en0` gives the detail.
- configd's own record:
  `log show --last 1h --predicate 'process == "configd"' | grep -i dhcp`.
  `DHCP en0: no server`, `INIT-REBOOT` and `ARP router: No leases` mean the
  access point never answered DHCP.
- Optional capture: `sudo tcpdump -i en0 -n 'port 67 or port 68'`. The Mac
  broadcasts Discover/Request; zero replies means the access point is silent.

## 2. Mac side or phone side

If the hotspot accepts the join but gives no address, join a second device
(an iPad) to it. If that fails too (its Wi-Fi details show a `169.254.x.x`
address, not `172.20.10.x`), the fault is on the phone, not the Mac or
agent-repl. Ordinary Wi-Fi binding in 1-2 seconds also points away from the Mac.

## 3. Phone-side checklist, in order

1. FIRST SUSPECT: a VPN app, iCloud Private Relay, or a configuration profile
   (Settings > General > VPN & Device Management; Settings > [name] > iCloud >
   Private Relay). Case 2026-12-02: the hotspot accepted joins but answered no
   DHCP from about Nov 26 to Dec 2; this was the cause, and Reset Network
   Settings plus restarts did NOT clear it.
2. Low Data Mode (Settings > Cellular > Cellular Data Options).
3. Restart the phone; turn on Maximize Compatibility (Settings > Personal
   Hotspot).
4. USB tethering splits Wi-Fi hotspot faults from carrier/cellular faults.
5. Reset Network Settings (Settings > General > Transfer or Reset iPhone >
   Reset). The hotspot name is the phone's name (Settings > General > About >
   Name) and must match the configured hotspot name exactly, curly apostrophe
   included. A reset can rename the phone to "iPhone", so check the name after.
6. Carrier last: plan or usage limits throttle hotspot speed or grey out the
   toggle; they don't stop devices getting an address. Check usage and plan in
   the carrier's app, and whether the phone's own cellular data works.

Log shape and routing: `../../logging-contract.md`. Companions:
`references/structured-logs.md`, `references/health-and-readiness.md`.
