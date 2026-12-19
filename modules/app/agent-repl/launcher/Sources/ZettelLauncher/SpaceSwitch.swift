import Foundation

// Instant Space switching. macOS slides between Spaces (each native fullscreen
// app is a Space) for about a second. The launcher takes over the Control-Left
// and Control-Right shortcuts and performs the switch itself by posting the
// Dock swipe gesture a trackpad swipe between Spaces makes, with a progress too
// small to show and a velocity high enough to commit, so macOS completes the
// change at once. This file is the logic, behind two boundaries
// (`SwipePoster`, `SpaceLayoutReader`); SpaceSwitchSystem.swift holds their
// real implementations and the event tap.

public enum SpaceDirection: Equatable, Sendable {
    case left, right
}

/// Where the active Space stands among its display's Spaces.
public struct SpaceLayout: Equatable, Sendable {
    public let count: Int
    public let index: Int

    public init(count: Int, index: Int) {
        self.count = count
        self.index = index
    }

    /// The layout after a switch toward `direction`, nil at the first or last Space.
    public func moved(_ direction: SpaceDirection) -> SpaceLayout? {
        let target = direction == .left ? index - 1 : index + 1
        guard target >= 0, target < count else { return nil }
        return SpaceLayout(count: count, index: target)
    }
}

/// The phases of a Dock swipe, as the gesture field carries them.
public enum SwipePhase: Int64, Equatable, Sendable {
    case began = 1
    case changed = 2
    case ended = 4
}

/// One synthetic Dock swipe event: the fields that vary. The constant ones
/// are `DockSwipeFields`.
public struct DockSwipeEvent: Equatable, Sendable {
    public let phase: SwipePhase
    public let progress: Double
    public let velocity: Double
}

/// The CGEvent fields a Dock swipe sets (the numbers are the undocumented
/// gesture fields the open-source InstantSpaceSwitcher reads from real swipes).
public enum DockSwipeFields {
    public static let eventType: UInt32 = 55
    public static let hidType: UInt32 = 110
    public static let motion: UInt32 = 123
    public static let progress: UInt32 = 124
    public static let velocityX: UInt32 = 129
    public static let velocityY: UInt32 = 130
    public static let phase: UInt32 = 132
    /// kCGSEventDockControl.
    public static let dockControlType: Int64 = 30
    /// kIOHIDEventTypeDockSwipe.
    public static let dockSwipeHIDType: Int64 = 23
    /// Horizontal motion.
    public static let horizontal: Int64 = 1
}

/// The smallest signed progress, 1/65536: nothing is left to animate, and the
/// velocity commits the switch (measured on macOS 26.2: the Space is the
/// active one about 20 ms after the post, where a native Control-Left takes
/// about 1000 ms).
public let swipeProgressMagnitude = 0.000016
/// The velocity every phase carries, as InstantSpaceSwitcher's default.
public let swipeVelocityMagnitude = 2000.0

/// The three events of one switch toward `direction`: began, changed, ended
/// (with only two, Mission Control opens).
public func dockSwipeEvents(_ direction: SpaceDirection) -> [DockSwipeEvent] {
    let sign = direction == .right ? 1.0 : -1.0
    return [SwipePhase.began, .changed, .ended].map {
        DockSwipeEvent(phase: $0, progress: sign * swipeProgressMagnitude, velocity: sign * swipeVelocityMagnitude)
    }
}

/// Posts the events of one switch to the system, in order.
public protocol SwipePoster {
    func post(_ events: [DockSwipeEvent]) throws
}

/// Reads where the active Space stands.
public protocol SpaceLayoutReader {
    func read() throws -> SpaceLayout
}

/// Whether the operating system's major version is one this gesture is known
/// to work on: macOS 27 needs the Dock's events rewritten, which the launcher
/// does not do.
public func spaceSwitchSupported(majorVersion: Int) -> Bool {
    majorVersion < 27
}

/// One key event the tap saw.
public struct KeyPress: Equatable, Sendable {
    public let keyCode: Int64
    public let flags: UInt64
    public let isDown: Bool

    public init(keyCode: Int64, flags: UInt64, isDown: Bool) {
        self.keyCode = keyCode
        self.flags = flags
        self.isDown = isDown
    }
}

/// The CGEventFlags bits the shortcut reads.
public enum KeyFlags {
    public static let shift: UInt64 = 0x20000
    public static let control: UInt64 = 0x40000
    public static let option: UInt64 = 0x80000
    public static let command: UInt64 = 0x100000
}

public enum SpaceKeyCode {
    public static let left: Int64 = 123
    public static let right: Int64 = 124
}

/// The Space switch a key press asks for: Control-Left or Control-Right, with
/// no Shift, Option or Command (the arrow keys also carry the Fn and numeric
/// pad bits, which are allowed).
public func spaceShortcut(_ press: KeyPress) -> SpaceDirection? {
    guard press.flags & KeyFlags.control != 0,
          press.flags & (KeyFlags.shift | KeyFlags.option | KeyFlags.command) == 0 else { return nil }
    switch press.keyCode {
    case SpaceKeyCode.left: return .left
    case SpaceKeyCode.right: return .right
    default: return nil
    }
}

/// What the tap does with a key event.
public enum KeyDisposition: Equatable, Sendable {
    case passThrough
    case swallow
}

public enum SpaceSwitchOp {
    public static let switchSpace = "launcher.space_switch"
}

/// Performs the Space switch each Control-Left and Control-Right asks for.
/// A switch that cannot be made is logged here, once, and the key is still
/// swallowed: macOS's own slide never stands in for it.
public final class SpaceSwitcher: @unchecked Sendable {
    /// How long a switch's target stands in for the layout read: macOS makes
    /// the Space active about 20 ms after the post (measured on macOS 26.2),
    /// and a read in between would report the Space left behind. Three times
    /// that.
    public static let predictionTTL = 0.06

    let layout: SpaceLayoutReader
    let poster: SwipePoster
    let now: () -> TimeInterval
    /// Runs the switch after the tap's callback has returned: macOS drops
    /// gesture events posted from inside a key tap's callback (measured on
    /// macOS 26.2: a switch posted there never happened).
    let schedule: (@escaping () -> Void) -> Void
    let log: Logger
    private let lock = NSLock()
    private var swallowedDown: Set<Int64> = []
    private var predicted: (layout: SpaceLayout, at: TimeInterval)?

    public init(layout: SpaceLayoutReader, poster: SwipePoster, now: @escaping () -> TimeInterval,
                schedule: @escaping (@escaping () -> Void) -> Void, log: Logger) {
        self.layout = layout
        self.poster = poster
        self.now = now
        self.schedule = schedule
        self.log = log
    }

    /// Decides one key event: a Control-arrow key down performs its switch and
    /// is swallowed (at the first or last Space too, so macOS's own bounce
    /// never plays), and the matching key up is swallowed with it.
    public func handle(_ press: KeyPress) -> KeyDisposition {
        if !press.isDown {
            return locked { swallowedDown.remove(press.keyCode) != nil } ? .swallow : .passThrough
        }
        guard let direction = spaceShortcut(press) else { return .passThrough }
        locked { _ = swallowedDown.insert(press.keyCode) }
        // Scheduled outside the lock: a schedule that runs the switch at once
        // takes the lock itself.
        schedule { [self] in locked { switchSpace(direction) } }
        return .swallow
    }

    private func locked<T>(_ body: () -> T) -> T {
        lock.lock()
        defer { lock.unlock() }
        return body()
    }

    private func current() throws -> SpaceLayout {
        if let predicted, now() - predicted.at < SpaceSwitcher.predictionTTL { return predicted.layout }
        return try layout.read()
    }

    private func switchSpace(_ direction: SpaceDirection) {
        let from: SpaceLayout
        do {
            from = try current()
        } catch {
            log.error(SpaceSwitchOp.switchSpace, "could not read the Spaces, so {direction} switched nothing", ["direction": "\(direction)", "cause": "\(error)"])
            return
        }
        guard let to = from.moved(direction) else {
            log.debug(SpaceSwitchOp.switchSpace, "at the end of the Spaces, {direction} switched nothing", ["direction": "\(direction)", "count": from.count, "index": from.index])
            return
        }
        do {
            try poster.post(dockSwipeEvents(direction))
        } catch {
            log.error(SpaceSwitchOp.switchSpace, "posting the Dock swipe for {direction} failed, so it switched nothing", ["direction": "\(direction)", "from_index": from.index, "count": from.count, "cause": "\(error)"])
            return
        }
        predicted = (to, now())
    }

    /// macOS disabled the tap (`reason` names why): events posted while it was
    /// off never arrived, so the layout is read anew and no key is owed a swallow.
    public func tapDisabled(reason: String) {
        lock.lock()
        defer { lock.unlock() }
        predicted = nil
        swallowedDown.removeAll()
        log.error(SpaceSwitchOp.switchSpace, "macOS disabled the Space switch event tap ({reason}); the launcher enables it again", ["reason": reason])
    }
}

/// The Space layout of the display `preferred` names (else the first), read
/// from the answer of CGSCopyManagedDisplaySpaces.
public func parseSpaceLayout(displays: [[String: Any]], activeSpace: UInt64, preferred: String?) throws -> SpaceLayout {
    guard !displays.isEmpty else { throw SpaceLayoutError(description: "macOS listed no displays") }
    let display = displays.first { preferred != nil && ($0["Display Identifier"] as? String) == preferred } ?? displays[0]
    guard let spaces = display["Spaces"] as? [[String: Any]], !spaces.isEmpty else {
        throw SpaceLayoutError(description: "the display \(display["Display Identifier"] as? String ?? "?") lists no Spaces")
    }
    let ids = spaces.compactMap { ($0["id64"] as? NSNumber)?.uint64Value }
    guard ids.count == spaces.count else { throw SpaceLayoutError(description: "a Space of the display carries no id64") }
    let current = (display["Current Space"] as? [String: Any]).flatMap { ($0["id64"] as? NSNumber)?.uint64Value } ?? activeSpace
    guard let index = ids.firstIndex(of: current) else {
        throw SpaceLayoutError(description: "the active Space \(current) is not among the display's Spaces \(ids)")
    }
    return SpaceLayout(count: ids.count, index: index)
}

public struct SpaceLayoutError: Error, Equatable, CustomStringConvertible {
    public let description: String
}
