// Zettel.app, the launcher. A background app (no window, no Dock icon) that
// opens Emacs, and with it the backend, when it is opened by hand, and posts
// every desktop banner a daemon hands it under its own name and icon.
// Everything it does lives in ZettelLauncher; this file is the AppKit shell.
import AppKit
import ApplicationServices
import UserNotifications
import ZettelLauncher

/// Zettel's own bundle ID: the bundle is unusable without one, so its absence
/// stops the launcher at start.
let zettelBundleID: String = {
    guard let id = Bundle.main.bundleIdentifier else { fatalError("Zettel runs outside its bundle: no bundle identifier") }
    return id
}()

/// The launcher's launchd agent, which an open by hand starts when it is
/// not running.
let launcherLabel: String = {
    do { return try launchAgent(info: Bundle.main.infoDictionary) } catch { fatalError("Zettel: \(error)") }
}()

/// The name the launcher's socket holder holds its socket under
/// (launcher/requirements.json, socket-holder-launcher).
let heldSocketName = "launcher"

enum Op {
    static let app = "launcher.app"
}

final class AppDelegate: NSObject, NSApplicationDelegate, UNUserNotificationCenterDelegate {
    let options: Options
    let log: FileLogger
    /// Brings forward the Emacs app Zettel's installer pins, which a click
    /// or an open by hand activates, never one found by bundle ID (Emacs.swift).
    let emacs: EmacsForwarder
    var clicks: ClickReporter!
    var watcher: AdvertisementWatcher!
    var server: BannerServer!
    var screen: AccessibilityScreen!
    var closer: NotificationCloser!
    var spaceTap: SpaceSwitchTap!
    /// The one-instance lock, held for the life of the process.
    var lock: Int32 = -1

    init(options: Options, log: FileLogger, emacs: URL) {
        self.options = options
        self.log = log
        self.emacs = EmacsForwarder(
            app: emacs, exists: { FileManager.default.fileExists(atPath: $0.path) },
            open: { url, done in
                let configuration = NSWorkspace.OpenConfiguration()
                configuration.activates = true
                NSWorkspace.shared.openApplication(at: url, configuration: configuration) { _, error in done(error) }
            },
            log: log)
    }

    // The delegate is set BEFORE launching finishes, so a click that launched
    // the app is delivered to it.
    func applicationWillFinishLaunching(_ notification: Notification) {
        UNUserNotificationCenter.current().delegate = self
    }

    func applicationDidFinishLaunching(_ notification: Notification) {
        log.info(Op.app, "Zettel started", ["resident": options.resident, "state_dir": options.stateDir.path])
        // OPENED BY HAND, AND NO LAUNCHER RUNS: opening the bundle while the
        // resident launcher runs reopens that one instead
        // (applicationShouldHandleReopen), so this copy opens Emacs, starts
        // the resident service, and exits. Only launchd's copy ever serves.
        guard options.resident else {
            bringEmacsForward(because: "Zettel was opened by hand")
            startResidentLauncher()
            NSApp.terminate(nil)
            return
        }
        do {
            lock = try takeInstanceLock(at: options.runDir.appendingPathComponent("launcher.lock"))
        } catch {
            log.error(Op.app, "another launcher already serves; this one exits", ["cause": "\(error)"])
            NSApp.terminate(nil)
            return
        }
        UNUserNotificationCenter.current().requestAuthorization(options: [.alert]) { [log] granted, error in
            if let error {
                log.error(Op.app, "asking for permission to notify failed", ["cause": "\(error)"])
            } else if !granted {
                log.error(Op.app, "Zettel is not allowed to notify; banners stay unposted until System Settings → Notifications → Zettel allows it", [:])
            } else {
                log.info(Op.app, "Zettel is allowed to notify", [:])
            }
        }
        let listener: Int32
        do {
            listener = try takeHeldSocket(control: options.holder, name: heldSocketName)
        } catch {
            log.error(Op.app, "could not take the launcher's socket from its holder; Zettel exits", ["holder": options.holder, "cause": "\(error)"])
            NSApp.terminate(nil)
            return
        }
        server = BannerServer(listener: listener, exchange: BannerExchange(center: NotificationCenterPoster(bundle: zettelBundleID, focusStore: focusStoreDirectory(home: FileManager.default.homeDirectoryForCurrentUser)), log: log), log: log)
        server.start()
        do {
            let build = try executableBuild(at: Bundle.main.executableURL!)
            try writeBuildReport(dir: options.runDir, pid: getpid(), build: build)
        } catch {
            log.error(Op.app, "could not report this launcher's build; a deploy restarts it as stale", ["run_dir": options.runDir.path, "cause": "\(error)"])
        }
        clicks = ClickReporter(dial: { ConnectDaemon(address: $0) }, log: log)
        watcher = AdvertisementWatcher(stateDir: options.stateDir) { [clicks] advertisement in
            Task { await clicks!.advertised(advertisement) }
        }
        do {
            try watcher.start()
        } catch {
            log.error(Op.app, "could not watch the state root for the daemon's advertisement; Zettel exits", ["cause": "\(error)"])
            NSApp.terminate(nil)
            return
        }
        log.info(Op.app, "the launcher serves banners on its held socket", ["holder": options.holder])
        startClosingNotifications()
        startSwitchingSpaces()
    }

    /// Takes over Control-Left and Control-Right to switch Spaces instantly
    /// (SpaceSwitch.swift). The tap needs the Accessibility permission, and
    /// the gesture is known to work below macOS 27.
    func startSwitchingSpaces() {
        let major = ProcessInfo.processInfo.operatingSystemVersion.majorVersion
        guard spaceSwitchSupported(majorVersion: major) else {
            log.error(Op.app, "instant Space switching is not known to work on this macOS; Control-Left and Control-Right stay macOS's own", ["major_version": major])
            return
        }
        let switcher = SpaceSwitcher(layout: CGSSpaceLayoutReader(), poster: CGEventSwipePoster(),
                                     now: { ProcessInfo.processInfo.systemUptime },
                                     schedule: { DispatchQueue.main.async(execute: $0) }, log: log)
        spaceTap = SpaceSwitchTap(switcher: switcher, log: log)
        do {
            try spaceTap.start()
        } catch {
            log.error(Op.app, "instant Space switching is off: its event tap could not start", ["cause": "\(error)"])
        }
    }

    /// Closes each Slack and Zettel notification after NotificationSeconds
    /// on screen (NotificationCloser.swift).
    func startClosingNotifications() {
        screen = AccessibilityScreen(log: log)
        closer = NotificationCloser(screen: screen, scheduler: RunLoopDeadlines(),
                                    duration: { notificationDuration(UserDefaults.standard) }, log: log)
        screen.onChange = { [closer] in closer!.screenChanged() }
        screen.start()
    }

    /// Starts the resident launcher's launchd agent (`launchctl kickstart`).
    func startResidentLauncher() {
        let kickstart = Process()
        kickstart.executableURL = URL(fileURLWithPath: "/bin/launchctl")
        kickstart.arguments = ["kickstart", "gui/\(getuid())/\(launcherLabel)"]
        do {
            try kickstart.run()
            kickstart.waitUntilExit()
        } catch {
            log.error(Op.app, "could not start the resident launcher", ["label": launcherLabel, "cause": "\(error)"])
            return
        }
        if kickstart.terminationStatus != 0 {
            log.error(Op.app, "launchctl refused to start the resident launcher", ["label": launcherLabel, "status": kickstart.terminationStatus])
        } else {
            log.info(Op.app, "started the resident launcher", ["label": launcherLabel])
        }
    }

    // Opened by hand while already running.
    func applicationShouldHandleReopen(_ sender: NSApplication, hasVisibleWindows flag: Bool) -> Bool {
        bringEmacsForward(because: "Zettel was opened by hand")
        return false
    }

    func userNotificationCenter(
        _ center: UNUserNotificationCenter, didReceive response: UNNotificationResponse,
        withCompletionHandler completionHandler: @escaping () -> Void
    ) {
        defer { completionHandler() }
        guard response.actionIdentifier == UNNotificationDefaultActionIdentifier else { return }
        bringEmacsForward(because: "a banner was clicked")
        guard let token = clickToken(from: response.notification.request.content.userInfo) else {
            log.error(Op.app, "a clicked banner carried no click token; it selects nothing", ["identifier": response.notification.request.identifier])
            return
        }
        guard let clicks else {
            log.error(Op.app, "a banner was clicked while this launcher serves nothing; it selects nothing", ["resident": options.resident])
            return
        }
        Task { await clicks.clicked(token: token) }
    }

    func userNotificationCenter(
        _ center: UNUserNotificationCenter, willPresent notification: UNNotification,
        withCompletionHandler completionHandler: @escaping (UNNotificationPresentationOptions) -> Void
    ) {
        completionHandler([.banner, .list])
    }

    func bringEmacsForward(because reason: String) {
        emacs.bringForward(because: reason)
    }
}

let options: Options
do {
    options = try parseOptions(Array(CommandLine.arguments.dropFirst()), environment: ProcessInfo.processInfo.environment,
                               home: FileManager.default.homeDirectoryForCurrentUser)
} catch {
    FileHandle.standardError.write(Data("Zettel: \(error)\n".utf8))
    exit(2)
}
// THE PERMISSION MODES answer and exit before any app runs: they are the
// installer's check and request (bin/requirements.sh), run as the bundle's
// own executable so macOS answers for Zettel.app.
func exitWithAccessibility() -> Never {
    let report = accessibilityReport(trusted: AXIsProcessTrusted())
    print(report.line)
    exit(report.allowed ? 0 : 1)
}
func exitWithAuthorization() -> Never {
    let settled = DispatchSemaphore(value: 0)
    var display = DisplaySettings(authorization: .notDetermined, alert: .notSupported, style: .none)
    UNUserNotificationCenter.current().getNotificationSettings { settings in
        display = DisplaySettings(settings)
        settled.signal()
    }
    settled.wait()
    let report = displayReport(display)
    print(report.line)
    exit(report.allowed ? 0 : 1)
}
switch options.mode {
case .run:
    break
case .checkNotifications:
    exitWithAuthorization()
case .requestNotifications:
    let asked = DispatchSemaphore(value: 0)
    UNUserNotificationCenter.current().requestAuthorization(options: [.alert]) { _, error in
        if let error { FileHandle.standardError.write(Data("Zettel: asking to notify failed: \(error)\n".utf8)) }
        asked.signal()
    }
    asked.wait()
    exitWithAuthorization()
case .checkAccessibility:
    exitWithAccessibility()
case .requestAccessibility:
    // Asking adds Zettel to System Settings' Accessibility list and opens it;
    // the user's switch there is the grant, which the re-check reports.
    _ = AXIsProcessTrustedWithOptions([kAXTrustedCheckOptionPrompt.takeUnretainedValue() as String: true] as CFDictionary)
    exitWithAccessibility()
}
let log = FileLogger(path: options.logPath)
// THE PINNED EMACS APP IS AN INVARIANT OF THE BUNDLE: bin/build-launcher.sh
// writes it, so a bundle without it was not built by that script.
let emacsApp: URL
do {
    emacsApp = try emacsApplication(info: Bundle.main.infoDictionary)
} catch {
    log.error(Op.app, "Zettel's bundle names no Emacs app to bring forward; Zettel exits", ["cause": "\(error)"])
    fatalError("Zettel: \(error)")
}
let delegate = AppDelegate(options: options, log: log, emacs: emacsApp)
let app = NSApplication.shared
app.setActivationPolicy(.accessory)
app.delegate = delegate
app.run()
