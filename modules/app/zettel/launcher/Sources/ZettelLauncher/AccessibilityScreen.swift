import AppKit
import ApplicationServices

// NOTIFICATION CENTER'S WINDOWS, READ THROUGH ACCESSIBILITY. macOS draws every
// notification on screen, and the panel the user opens from the menu bar, as
// windows of its Notification Center process. Measured on macOS 26.2
// (2026-11-25), each notification is an AXGroup whose subrole begins
// `AXNotificationCenter` (`AXNotificationCenterBanner`, `...BannerStack`),
// whose identifier names it while it is shown, whose description is
// `<app>, <title>, <body>`, and whose actions include the custom `Close`
// (`Name:Close\nTarget:...`). A window on screen holds its notifications
// beside a group identified `widgets-overlay-view`: directly while one shows,
// and under a group identified `AXNotificationListItems` while several alerts
// of one app stack (measured 2026-12-03, as alerts held on the lock screen
// show at unlock). The panel holds its history under that same list group,
// and the closer never touches it: the full panel holds the widgets' grid
// (`AXOpaqueProviderGrid`) beside the list and the overlay group too
// (measured 2026-12-15), and a panel without the grid holds no overlay group.
// A window on screen holding no notification is that same window with its
// scroll area holding a bare group: left so for a moment after a notification
// closes (measured 2026-11-26), and at times opened so by macOS in place of
// the window it closed (seen 2026-12-18 10:42:39, 8 ms after the window
// before it closed while it was read).

/// The bundle identifier of the process that draws every notification.
public let notificationCenterBundleID = "com.apple.notificationcenterui"

/// The identifier of the group the Notification Center panel lists its
/// history under.
public let notificationListIdentifier = "AXNotificationListItems"

/// The identifier of the group every window showing notifications on
/// screen holds beside them, which the panel never holds.
public let onScreenOverlayIdentifier = "widgets-overlay-view"

/// The subrole of the grid of widgets (clock, calendar, weather, ...) the
/// Notification Center panel holds beside its history, which no window on
/// screen holds.
public let widgetGridSubrole = "AXOpaqueProviderGrid"

/// The subroles of the containers a window on screen holding no notification
/// is built from: the window's own, and its hosting group's.
public let idleOnScreenContainerSubroles: Set<String> = ["AXSystemDialog", "AXHostingView"]

/// The roles of the containers a window on screen holding no notification is
/// built from, outside its overlay group.
public let idleOnScreenContainerRoles: Set<String> = ["AXWindow", "AXGroup", "AXScrollArea"]

/// The subrole prefix every notification's group carries.
public let notificationSubrolePrefix = "AXNotificationCenter"

/// The role of Notification Center's own application element, which macOS
/// at times lists among the process's windows (seen on macOS 26.2,
/// 2026-11-29: an `AXApplication` holding the menu bar). It is never a
/// window and never holds a notification.
public let applicationRole = "AXApplication"

/// One element of an Accessibility tree, as the scan reads it.
public protocol AccessibilityNode {
    var role: String? { get }
    var subrole: String? { get }
    var identifier: String? { get }
    var nodeDescription: String? { get }
    /// The raw names of the actions it offers.
    var rawActionNames: [String] { get }
    var children: [Self] { get }
    /// The Accessibility error reading its role answered, or nil when its
    /// role was read. Every element has a role, so a failed read means the
    /// element could not be read at all.
    var roleError: Int32? { get }
}

extension AccessibilityNode {
    /// Whether the element no longer exists: a window that closed between
    /// the window list's read and its own (seen on macOS 26.2, 2026-12-03,
    /// as a stack of three notifications left at once: a window with no
    /// role and no children, its role read answering invalidUIElement).
    public var isGone: Bool { roleError == AXError.invalidUIElement.rawValue }
}

/// An action's name as a person reads it: a custom action's raw name
/// (`Name:Close\nTarget:0x0\nSelector:(null)`) is its `Name:` part, and a
/// standard action's (`AXPress`) is itself.
public func actionName(_ raw: String) -> String {
    guard raw.hasPrefix("Name:") else { return raw }
    let rest = raw.dropFirst("Name:".count)
    return String(rest.prefix { $0 != "\n" })
}

/// Reads Notification Center's windows, each with the key naming it: every
/// notification shown on screen, by identifier with its element, each window
/// holding one, each window on screen holding none (`isIdleOnScreen`), each
/// other window that is neither the panel nor holds a notification group, each holding a group it cannot act on, each whose
/// role could not be read and that shows no notification group, each entry
/// that is the application element itself, and each window that closed
/// before or while it was read.
///
/// Every property of a node is its own Accessibility read, so a window torn
/// down partway through the scan answers its early reads and fails its later
/// ones (seen 2026-12-15 19:40:38 and 19:54:51 UTC: a window that passed the
/// gone check read as `?[AXError -25202]` by its layout's read). A gone
/// element never comes back, so each window's gone check is its last read:
/// a window not gone then was there for every read before it, and a window
/// gone then is vanished, whatever its earlier reads answered.
public func scanWindows<Node: AccessibilityNode>(_ windows: [(key: String, node: Node)]) -> (scan: ScreenScan, elements: [String: Node]) {
    var scan = ScreenScan(notifications: [])
    var elements: [String: Node] = [:]
    for window in windows {
        let read = readWindow(window.node)
        if window.node.isGone {
            scan.vanishedWindows.insert(window.key)
            continue
        }
        switch read {
        case .application:
            scan.applicationEntries.insert(window.key)
        case .panel:
            break
        case .unreadable(let layout):
            scan.unreadableWindows[window.key] = layout
        case .idle(let layout):
            scan.idleWindows[window.key] = layout
        case .empty(let layout):
            scan.emptyWindows[window.key] = layout
        case .groups(let found, let unrecognizedLayout):
            if let layout = unrecognizedLayout {
                scan.unrecognizedWindows[window.key] = layout
            }
            for (notification, node) in found {
                scan.notificationWindows.insert(window.key)
                scan.notifications.append(notification)
                elements[notification.identifier] = node
            }
        }
    }
    return (scan, elements)
}

/// What one window's reads found, before its gone check settles whether
/// they count.
private enum WindowRead<Node: AccessibilityNode> {
    case application
    case panel
    case unreadable(layout: String)
    case idle(layout: String)
    case empty(layout: String)
    /// Each notification its groups show, with the group's element, and its
    /// layout when it holds a group with no identifier, which cannot be found
    /// again to close and so counts as a layout this launcher does not know.
    case groups([(ShownNotification, Node)], unrecognizedLayout: String?)
}

/// Reads `node` as a window, every read but its gone check.
private func readWindow<Node: AccessibilityNode>(_ node: Node) -> WindowRead<Node> {
    if node.role == applicationRole { return .application }
    if isPanel(node) { return .panel }
    let found = notificationGroups(in: node)
    if found.isEmpty {
        let layout = layoutOutline(node)
        if node.roleError != nil { return .unreadable(layout: layout) }
        return isIdleOnScreen(node) ? .idle(layout: layout) : .empty(layout: layout)
    }
    var notifications: [(ShownNotification, Node)] = []
    var unidentified = false
    for group in found {
        guard let identifier = group.identifier, !identifier.isEmpty else {
            unidentified = true
            continue
        }
        notifications.append((ShownNotification(identifier: identifier, description: group.nodeDescription,
                                                actions: group.rawActionNames.map(actionName)), group))
    }
    return .groups(notifications, unrecognizedLayout: unidentified ? layoutOutline(node) : nil)
}

/// How many elements a layout outline names at most, so one record stays
/// small however large the window's tree.
public let layoutOutlineLimit = 40

/// A window's layout as an unrecognized-window record shows it: each
/// element's `role/subrole#identifier`, its children in parentheses, in tree
/// order, cut off with `…` after `layoutOutlineLimit` elements. An element
/// whose role could not be read is `?`, with the error the read answered
/// (`?[AXError -25204]`). Descriptions are left out, since they carry the
/// notifications' text.
public func layoutOutline<Node: AccessibilityNode>(_ node: Node) -> String {
    var remaining = layoutOutlineLimit
    func render(_ node: Node) -> String {
        guard remaining > 0 else { return "…" }
        remaining -= 1
        var text = node.role ?? node.roleError.map { "?[AXError \($0)]" } ?? "?"
        if let subrole = node.subrole { text += "/\(subrole)" }
        if let identifier = node.identifier, !identifier.isEmpty { text += "#\(identifier)" }
        let children = node.children
        if !children.isEmpty {
            var parts: [String] = []
            for child in children {
                parts.append(render(child))
                if remaining == 0 { break }
            }
            if parts.count < children.count { parts.append("…") }
            text += "(\(parts.joined(separator: ",")))"
        }
        return text
    }
    return render(node)
}

/// Whether `node` is the panel: it holds the widgets' grid, or the
/// notification list without the overlay group, since a window on screen
/// holds a stack of alerts under that same list beside the overlay.
private func isPanel<Node: AccessibilityNode>(_ node: Node) -> Bool {
    holds(node) { $0.subrole == widgetGridSubrole }
        || (holds(node) { $0.identifier == notificationListIdentifier }
            && !holds(node) { $0.identifier == onScreenOverlayIdentifier })
}

/// Whether `node` is a window on screen holding no notification: it holds
/// the overlay group, and every element outside that group is a bare
/// container, carrying no identifier, description or action and no subrole
/// but a container's. Any other element, such as a notification whose
/// subrole macOS renamed, makes the window one this launcher does not
/// recognize.
func isIdleOnScreen<Node: AccessibilityNode>(_ node: Node) -> Bool {
    func bare(_ node: Node) -> Bool {
        if node.identifier == onScreenOverlayIdentifier { return true }
        guard let role = node.role, idleOnScreenContainerRoles.contains(role),
              node.subrole.map(idleOnScreenContainerSubroles.contains) ?? true,
              node.identifier?.isEmpty ?? true, node.nodeDescription?.isEmpty ?? true,
              node.rawActionNames.isEmpty else { return false }
        return node.children.allSatisfy(bare)
    }
    return holds(node) { $0.identifier == onScreenOverlayIdentifier } && bare(node)
}

/// Whether `node` or any element under it matches `matches`.
private func holds<Node: AccessibilityNode>(_ node: Node, _ matches: (Node) -> Bool) -> Bool {
    matches(node) || node.children.contains { holds($0, matches) }
}

/// Every notification group under `node`, outermost first; a notification's
/// own children are never searched.
private func notificationGroups<Node: AccessibilityNode>(in node: Node) -> [Node] {
    if node.role == "AXGroup", node.subrole?.hasPrefix(notificationSubrolePrefix) == true {
        return [node]
    }
    return node.children.flatMap { notificationGroups(in: $0) }
}

/// Answers whether macOS lets Zettel use the Accessibility API, as the
/// installer's `--check-accessibility` prints it.
public func accessibilityReport(trusted: Bool) -> (line: String, allowed: Bool) {
    trusted
        ? ("Zettel may use Accessibility", true)
        : ("Zettel may not use Accessibility (System Settings → Privacy & Security → Accessibility → Zettel)", false)
}

/// An AXUIElement read as an AccessibilityNode.
struct AXNode: AccessibilityNode {
    let element: AXUIElement

    private func attribute(_ name: String) -> AnyObject? {
        var value: AnyObject?
        guard AXUIElementCopyAttributeValue(element, name as CFString, &value) == .success else { return nil }
        return value
    }

    var role: String? { attribute(kAXRoleAttribute) as? String }
    var subrole: String? { attribute(kAXSubroleAttribute) as? String }
    var identifier: String? { attribute(kAXIdentifierAttribute) as? String }
    var nodeDescription: String? { attribute(kAXDescriptionAttribute) as? String }
    var rawActionNames: [String] {
        var names: CFArray?
        guard AXUIElementCopyActionNames(element, &names) == .success else { return [] }
        return (names as? [String]) ?? []
    }
    var children: [AXNode] { ((attribute(kAXChildrenAttribute) as? [AXUIElement]) ?? []).map(AXNode.init) }
    var roleError: Int32? {
        var value: AnyObject?
        let read = AXUIElementCopyAttributeValue(element, kAXRoleAttribute as CFString, &value)
        return read == .success ? nil : read.rawValue
    }
}

/// An Accessibility call that failed, with the API's own error code.
public struct AccessibilityError: Error, CustomStringConvertible {
    public let call: String
    public let code: Int32
    public var description: String { "\(call) failed with AXError \(code)" }
}

/// Notification Center's windows on this Mac, read and acted on through the
/// Accessibility API. Lives on the main run loop: it calls `onChange` there,
/// once per turn of the run loop however many changes the turn saw.
public final class AccessibilityScreen: NotificationScreen {
    private let log: Logger
    /// Called when Notification Center's windows changed.
    public var onChange: (() -> Void)?
    private var observer: AXObserver?
    private var application: AXUIElement?
    private var watchedPID: pid_t = 0
    private var elements: [String: AXNode] = [:]
    private var changePending = false
    private var tokens: [NSObjectProtocol] = []

    public init(log: Logger) {
        self.log = log
    }

    /// Starts watching: now, whenever macOS grants Zettel Accessibility, and
    /// whenever Notification Center restarts.
    public func start() {
        tokens.append(DistributedNotificationCenter.default().addObserver(
            forName: NSNotification.Name("com.apple.accessibility.api"), object: nil, queue: .main
        ) { [weak self] _ in self?.attach(because: "macOS changed which apps may use Accessibility") })
        tokens.append(NSWorkspace.shared.notificationCenter.addObserver(
            forName: NSWorkspace.didLaunchApplicationNotification, object: nil, queue: .main
        ) { [weak self] note in
            let app = note.userInfo?[NSWorkspace.applicationUserInfoKey] as? NSRunningApplication
            guard app?.bundleIdentifier == notificationCenterBundleID else { return }
            self?.attach(because: "Notification Center restarted")
        })
        attach(because: "the launcher started")
    }

    /// Observes the running Notification Center process, once Zettel may.
    private func attach(because reason: String) {
        guard AXIsProcessTrusted() else {
            log.error(CloserOp.close, "Zettel may not use Accessibility, so notifications are not closed; allow Zettel in System Settings → Privacy & Security → Accessibility",
                      ["reason": reason])
            return
        }
        guard let process = NSRunningApplication.runningApplications(withBundleIdentifier: notificationCenterBundleID).first else {
            log.error(CloserOp.close, "Notification Center is not running, so notifications are not closed until it starts",
                      ["reason": reason, "bundle": notificationCenterBundleID])
            return
        }
        if observer != nil && process.processIdentifier == watchedPID { return }
        detach()
        let pid = process.processIdentifier
        var created: AXObserver?
        let callback: AXObserverCallback = { _, _, _, refcon in
            guard let refcon else { return }
            Unmanaged<AccessibilityScreen>.fromOpaque(refcon).takeUnretainedValue().changed()
        }
        let made = AXObserverCreate(pid, callback, &created)
        guard made == .success, let created else {
            log.error(CloserOp.close, "creating the observer of Notification Center failed, so notifications are not closed",
                      ["pid": pid, "cause": "\(AccessibilityError(call: "AXObserverCreate", code: made.rawValue))"])
            return
        }
        let app = AXUIElementCreateApplication(pid)
        let refcon = Unmanaged.passUnretained(self).toOpaque()
        for name in [kAXWindowCreatedNotification, kAXLayoutChangedNotification] {
            let added = AXObserverAddNotification(created, app, name as CFString, refcon)
            guard added == .success else {
                log.error(CloserOp.close, "watching Notification Center failed, so notifications are not closed",
                          ["pid": pid, "notification": name, "cause": "\(AccessibilityError(call: "AXObserverAddNotification", code: added.rawValue))"])
                return
            }
        }
        CFRunLoopAddSource(CFRunLoopGetMain(), AXObserverGetRunLoopSource(created), .defaultMode)
        observer = created
        application = app
        watchedPID = pid
        log.info(CloserOp.close, "watching Notification Center for notifications to close", ["pid": pid, "reason": reason])
        changed()
    }

    private func detach() {
        if let observer {
            CFRunLoopRemoveSource(CFRunLoopGetMain(), AXObserverGetRunLoopSource(observer), .defaultMode)
        }
        observer = nil
        application = nil
        watchedPID = 0
        elements = [:]
    }

    /// Coalesces a burst of changes (opening the panel raises hundreds) into
    /// one call of onChange on the run loop's next turn.
    private func changed() {
        guard !changePending else { return }
        changePending = true
        RunLoop.main.perform { [weak self] in
            guard let self else { return }
            self.changePending = false
            self.onChange?()
        }
    }

    public func scan() throws -> ScreenScan {
        guard let application else { return ScreenScan(notifications: []) }
        var value: AnyObject?
        let read = AXUIElementCopyAttributeValue(application, kAXWindowsAttribute as CFString, &value)
        guard read == .success else {
            throw AccessibilityError(call: "AXUIElementCopyAttributeValue(AXWindows)", code: read.rawValue)
        }
        let windows = ((value as? [AXUIElement]) ?? []).map { (key: "window-\(CFHash($0))", node: AXNode(element: $0)) }
        let result = scanWindows(windows)
        elements = result.elements
        return result.scan
    }

    public func perform(_ action: String, on identifier: String) throws {
        guard let node = elements[identifier] else {
            throw AccessibilityError(call: "perform \(action) on \(identifier), which the last scan did not find", code: AXError.invalidUIElement.rawValue)
        }
        guard let raw = node.rawActionNames.first(where: { actionName($0) == action }) else {
            throw AccessibilityError(call: "perform \(action) on \(identifier), which no longer offers it", code: AXError.actionUnsupported.rawValue)
        }
        let done = AXUIElementPerformAction(node.element, raw as CFString)
        guard done == .success else {
            throw AccessibilityError(call: "AXUIElementPerformAction(\(action))", code: done.rawValue)
        }
    }
}

/// Deadlines on the main run loop's clock.
public final class RunLoopDeadlines: DeadlineScheduler {
    public init() {}

    public func now() -> Date { Date() }

    public func schedule(at date: Date, _ fire: @escaping () -> Void) -> ScheduledCall {
        let timer = Timer(fire: date, interval: 0, repeats: false) { _ in fire() }
        RunLoop.main.add(timer, forMode: .common)
        return TimerCall(timer: timer)
    }

    private final class TimerCall: ScheduledCall {
        let timer: Timer
        init(timer: Timer) { self.timer = timer }
        func cancel() { timer.invalidate() }
    }
}
