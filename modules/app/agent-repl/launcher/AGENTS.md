# launcher/ — Zettel.app, agent-repl's face to macOS

Zettel.app is the launcher: the app that connects agent-repl to macOS. Opened by
hand (Finder, Spotlight, the Dock) it opens Emacs, and Emacs's own startup
brings up the backend exactly as opening Emacs does. Resident under launchd
(`--resident`) it posts every desktop banner through `UNUserNotificationCenter`,
reports each banner click, and closes each Slack and Zettel notification after its time on
screen (below). It is a background app (`LSUIElement`: no window,
no Dock icon), bundle ID `app.zettel`, run by launchd as `app.zettel.launcher`
(the `service-launcher` entry of `launcher/requirements.json`, rendered by
`bin/requirements.sh`; `services/AGENTS.md`) and installed at
`~/Applications/Zettel.app`, where Spotlight and Finder find it. Linux has no
launcher: there the daemon's banner program (`notify-send`) posts.

None of its names carries `agentrepl`: agent-repl is being renamed zettel
(`docs/protobuf-design/zettel-launcher.md`).

## What it does, and what it never does

THE DAEMON OWNS EVERY BANNER (`daemon/AGENTS.md`, desktop banners). The launcher
decides nothing about one: not whether it is wanted, not its text, not what its
click selects. It is the SERVER of the posts and the reporter of the clicks.

- It accepts on `~/.cache/agent-repl/sock/launcher.sock`, a unix socket a socket
  holder (`app.zettel.sockethold.launcher`, control socket
  `~/.cache/agent-repl/sock/launcher-holder.sock`) owns for good: the same
  sockethold program and pattern as the daemon's and the store's holders
  (`docs/investigations/2026-11-18-stable-sockets-design.md`). The launcher takes
  the listening fd from the holder at boot (`takeHeldSocket`, SCM_RIGHTS). A
  dial made while the launcher restarts queues in the held socket's backlog.
- Each connection is one exchange on the `launcher.v1` wire (`proto/src/launcher/v1/launcher.proto`),
  protobuf length-delimited (a varint length, then the message): the daemon
  writes a `PostBannerRequest` (an `agentrepl.v1.DesktopBanner` and the posting
  daemon's pid), the launcher posts it through `UNUserNotificationCenter`, using
  the banner's group as the notification's identifier (a newer banner of a
  workspace replaces its older one), with no sound (the daemon rings the one
  chime), and answers a `PostBannerResponse` once macOS's notification center
  took or refused it: an `agentrepl.v1.DesktopBannerPostOutcome` (posted,
  not_allowed or failed) or a `PostBannerRefused`. `posted` means Zettel's
  settings draw the banner on screen: before each post it reads them
  (`offScreenSetting`), and a banner they keep off (denied, alerts off, style
  None, provisional) is never handed to macOS and answers `not_allowed`
  naming that setting, because macOS's own `add` takes such a banner without
  an error. `--check-notifications` asks the same function. A banner macOS
  took while a Focus silences Zettel answers `silenced` (the Focus's name, a
  WARN), read from the Do Not Disturb store's private files
  (`Focus.swift`), whose unrecognized layout is an ERROR, never a guess: either
  way the daemon rings no chime for it.
- THE EMACS IT BRINGS FORWARD IS THE PINNED APP, never one found by bundle ID.
  That app is the one canonical `/Applications/Zettel Emacs.app`: the installer
  (`bin/requirements.sh`, `install_emacs_source`) replaces it in place, names it
  "Zettel Emacs" with the bundle ID `app.zettel.emacs`, and signs it with the
  local identity (`bin/lib-signing.sh`), so macOS permission grants (Screen
  Recording, Accessibility) name one stable identity across rebuilds. It removes
  only the dated `Emacs-<YYYYMMDD>-<HHMMSS>.app` backups an earlier installer
  left, and never any other Emacs. Stock Emacs builds are `org.gnu.Emacs`, and LaunchServices once answered a build
  without xwidgets among eleven installed, so each click launched an Emacs that
  loaded agent-repl and could not host its gui (2026-12-15). `bin/build-launcher.sh`
  writes the `emacs` requirement's `install.source.darwin.app` into the bundle's
  Info.plist (`ZettelEmacsApplication`), and the launcher opens exactly that app
  (`Sources/ZettelLauncher/Emacs.swift`), which activates it when it runs. A
  missing app is an ERROR that brings nothing forward.
- On a click it brings Emacs forward (the click is the one moment macOS lets it
  activate another app) and reports `ReportDesktopBannerClicked` with the
  banner's click token, to whichever daemon `<state>/daemon.addr` advertises at
  that moment, following one redirect (`ClickReporter`).
- Opened by hand it opens Emacs. When no resident launcher runs, the copy opened
  by hand opens Emacs, runs `launchctl kickstart gui/<uid>/app.zettel.launcher`
  and exits; while the resident one runs, macOS reopens that instance
  (`applicationShouldHandleReopen`), which opens Emacs.
- One launcher runs at a time: a `flock` on `~/.cache/agent-repl/run/launcher.lock`
  (the kernel releases it when the process dies).
- It writes a build report, `~/.cache/agent-repl/run/launcher.build.json`
  (`{"pid","build"}`, the shared `agentrepl/logging/buildreport` shape,
  `buildreport.ServiceLauncher`), so the deploy judges it with the same
  `serviceStaleness` every service uses.

Because every daemon dials the socket per banner, a daemon standing down (a
drain) or both daemons of a handover post exactly like a serving one. A banner
is never lost to a stop or a handover.

## Slack's and Zettel's notifications close after a set time

macOS shows a temporary notification for about five seconds and offers no
setting for longer. So the user sets Slack's and Zettel's alert styles to
Persistent, and the resident launcher closes each notification of either app
(`closedApps`) once it has been on screen for `NotificationSeconds` (defaults
domain `app.zettel`, default 15; set with
`defaults write app.zettel NotificationSeconds -int <seconds>`, read anew for
every notification, so no restart is needed). Each app still decides which
events notify, so Slack's per-channel settings hold.

- `NotificationCloser` (`NotificationCloser.swift`) decides: a closed app's
  notification seen for the first time gets its deadline, one gone from the
  screen is forgotten, and one whose time is up is closed with its `Close`
  action, or with `Clear All` when it is a stack of one app's notifications
  offering no `Close` (`dismissAction`). Unit-tested against a fake screen
  and a fake clock.
- `AccessibilityScreen` (`AccessibilityScreen.swift`) reads Notification
  Center's windows through the Accessibility API and acts on them. It watches
  the Notification Center process (`AXObserver`, window creation and layout
  changes, coalesced to one scan per run-loop turn), and attaches again when
  macOS grants Zettel Accessibility or Notification Center restarts. The tree
  reading itself (`scanWindows`) is pure and unit-tested against the layout
  measured on macOS 26.2. A window on screen holds `widgets-overlay-view`;
  several alerts of one app stacked on screen sit under
  `AXNotificationListItems` there. The panel holds that list too, beside the
  widgets' grid (`AXOpaqueProviderGrid`) and the overlay when the full panel
  shows its widgets, or without the overlay; only the panel's history is
  skipped.
- Apple does not document that layout, so EVERY WAY IT CAN STOP MATCHING IS
  RECORDED at WARN or ERROR (`launcher.notification_closer`): a window holding
  no notification the launcher recognizes (with its layout; a window on
  screen holding no notification, the overlay beside nothing but bare
  containers, is DEBUG, as macOS leaves a banner's window so for a moment
  and at times opens one so; an empty window of any other layout is DEBUG
  only when the same window held a notification, and one that closed before
  it was read is DEBUG too), a window whose role Accessibility could not read (its layout
  carries the error the read answered, `?[AXError -25204]`; DEBUG when the
  window held a notification, as a banner's window torn down reads so), a
  notification naming no app, one
  offering neither `Close` nor `Clear All`, a failed scan or close, Accessibility not allowed, an
  invalid `NotificationSeconds`. A macOS update that breaks the closer
  shows in the log the first time, never as notifications that silently
  stay up.
- The Accessibility permission (which the Space switch's event tap needs too) is the installer's
  `launcher-accessibility-permission` entry (`--check-accessibility`,
  `--request-accessibility`). macOS keys it to the app's signature, which is
  why Zettel is signed with the local identity (`bin/lib-signing.sh`) rather
  than ad hoc: an ad hoc signature changes with every build, and every deploy
  would lose the permission.

## Space switches are instant

macOS slides between Spaces (each native fullscreen app is a Space) for about a
second. The resident launcher takes over macOS's own Space shortcuts,
Control-Left and Control-Right, through a session event tap
(`SpaceSwitchTap`, `SpaceSwitchSystem.swift`) and performs the switch itself
(`SpaceSwitcher`, `SpaceSwitch.swift`): it posts the Dock swipe gesture a
trackpad swipe between Spaces makes (CGEvent type 30, HID type 23, horizontal
motion, phases began, changed and ended, progress `0.000016`, velocity
`2000`), a progress too small to show and a velocity high enough to commit, so
macOS completes the change at once. No yabai and no change to System Integrity
Protection are involved. The fields are the ones the open-source
InstantSpaceSwitcher reads from real swipes; the code is the launcher's own.

- Measured on macOS 26.2, arm64: the new Space is the active one 14 to 20 ms
  after the key press (`CGSGetActiveSpace`, polled), where a native
  Control-Left takes about 1000 ms.
- The switcher reads the Spaces' order through CGS (`CGSCopyManagedDisplaySpaces`,
  the display under the pointer) and does nothing at the first or last Space:
  the key is swallowed, so macOS's own bounce never plays. A switch's target
  stands in for the layout for `predictionTTL` (3 times the measured 20 ms), so
  a held key never reads the Space it just left.
- THE SWITCH IS POSTED AFTER THE TAP'S CALLBACK RETURNS (`schedule`), never
  from inside it.
- It needs the Accessibility permission (the `launcher-accessibility-permission`
  entry): without it `CGEvent.tapCreate` answers no tap and posting is silently
  dropped, so both are ERRORs (`launcher.space_switch`), as is macOS disabling
  the tap (timeout or user input; the tap is enabled again), a Space layout that
  cannot be read and a refused post. A failed switch swallows its key and logs;
  macOS's slide never stands in for it. macOS 27 needs the Dock's events
  rewritten, which the launcher does not do, so on 27 and later the tap is not
  installed and the launcher logs an ERROR.
- ACTIVATING AN APP ON ANOTHER SPACE (Cmd-Tab, a Dock click) STAYS MACOS'S
  SLIDE. macOS decides the target Space inside the app switcher and the Dock at
  the moment of activation, and announces it (`NSWorkspace` activation) only
  after the slide has begun. The launcher cannot learn the target before that
  without reimplementing the switcher, and switching to a Space by ID with no
  animation (`CGSManagedDisplaySetCurrentSpace`) works only from a Dock-injected
  connection, which needs SIP disabled (yabai's route). A swipe posted after
  the activation would stack on the running slide.

## Layout

| Path | What |
|---|---|
| `Package.swift`, `Package.resolved` | the SwiftPM package; `swift-protobuf` pinned exactly |
| `Sources/ZettelLauncher/` | everything the launcher does, unit-tested: `BannerServer` (the exchange and the accept loop), `Delimited` (the framing, `SocketChannel`), `HolderSocket` (`takeHeldSocket`), `Resident` (the instance lock, the build report), `Clicks` (`ClickReporter`, `ConnectDaemon`), `Connect` (the unary Connect client over HTTP/1.1, binary protobuf), `DaemonAddress`, `Focus` (the Do Not Disturb store's reader), `NotificationCenter`, `NotificationCloser`, `AccessibilityScreen`, `SpaceSwitch` and `SpaceSwitchSystem` (the instant Space switch: the logic behind injectable boundaries, and the CGS reader, CGEvent poster and event tap), `Options` (`--resident`, `--log`, `--holder`, `--run-dir`, `--state-dir`, `--check-notifications`, `--request-notifications`, `--check-accessibility`, `--request-accessibility`), `Log` |
| `Sources/Zettel/main.swift` | the AppKit shell: the app delegate, the notification delegate, the permission modes |
| `Sources/ZettelIcon/` | renders the icon at one size (`bin/build-launcher.sh` packs every size) |
| `Sources/ZettelProto` | a link to `proto/gen/swift`, the generated bindings |
| `Bundle/Info.plist` | the bundle's identity; **`CFBundleIdentifier` (`app.zettel`) is permanent** (macOS keys the notification permission and every Focus's allowed apps to it) |
| `Tests/ZettelLauncherTests/` | XCTest cases; `test.sh` runs them (the `launcher` suite) |

## The icon

A New York serif `Z` in the canonical purple (`AGENTS.md`, "The canonical
purple": its fixed dark value `#7d4bcf`) on a rounded square of the macOS
app-icon grid filled with the composer's background (the webapp's
`--sidebar-ground` in the dark theme, `#171717`). It is rendered from `Sources/ZettelIcon` at build time and
never committed as an image.

## Building and installing

`bin/build-launcher.sh` builds the release products, assembles the bundle,
signs it with the local identity (`bin/lib-signing.sh`; the build in the cache bin stands at `~/.cache/agent-repl/bin/Zettel.app.staged`, never named `*.app`, because macOS registers any `.app` it finds and System Settings then listed two Zettels; a leftover cache `Zettel.app` is removed and named at the next build or deploy. A deploy's staging copy is `cache-bin/Zettel.app` in the transient staging directory: the path the running daemon, built from the previous revision, reads, which never changes), and installs it at `~/Applications/Zettel.app` (swapped in by
rename), registers it with LaunchServices, and restarts the service. The deploy
stages it through `bin/build-frontend.sh launcher` (`--out`, no install) and
installs it itself (`daemon/AGENTS.md`, Deploy). `bin/requirements.sh` installs
the launchd agent and its socket holder and asks for the notification permission
and Accessibility (`launcher/requirements.json`: `service-launcher`,
`socket-holder-launcher`, `launcher-notification-permission`,
`launcher-accessibility-permission`).

## The Swift bindings

`make -C proto swift` generates `proto/gen/swift` for the DESKTOP BANNERS
section of `agentrepl.v1`, `launcher.v1` and their imports only (`SWIFT_PROTOS`
in `proto/Makefile`), with the `protoc-gen-swift` built from this package's own
pinned `swift-protobuf`, so the generator and the runtime library are one
version by construction. A file the launcher comes to import is added to
`SWIFT_PROTOS`.

## Logging

Every record goes through `FileLogger`, the launcher's one logging path, into
`~/.cache/agent-repl/log/launcher.log` (runtime `launcher`), in the shared
JSONL shape and timestamp (`logging-contract.md`; `LogTests` holds the
timestamp to `proto/vocab/log-timestamp.json`).

Every log call follows "Log sites" in `logging-contract.md`: `log.<level>(operation,
"literal template with {named} placeholders", ["named": value])`. The template
is a `StaticString`, so the compiler refuses anything but a literal; its
placeholders are filled from the named values, which stay `context` fields,
and every record carries `site` (`logSiteKey` over the runtime, the calling
file and function, and the template) and `template`. Never interpolate a
value into the template (`\(x)`) and never write one template twice in one
function. `LogSiteTests` pins the rendering, the key (the contract's
`074892b7d933` vector) and scans every call in `Sources/` for both rules.

## Testing

`launcher/test.sh` (`swift build --build-tests`, then `swift test`) under
background priority; the roster's `launcher` suite runs it. The server is
tested against fakes of the daemon and the notification center; a test awaits
the event its act raises (`Signals`), never a sleep or a poll.
