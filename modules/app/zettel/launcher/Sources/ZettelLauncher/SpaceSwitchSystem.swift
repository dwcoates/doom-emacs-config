import ApplicationServices
import CoreGraphics
import Foundation

// The real boundaries of SpaceSwitch.swift: the CGS Space reader, the CGEvent
// poster and the event tap. Private CGS calls are the only way to read the
// Spaces' order; they are the same ones the Dock's own tools use.

@_silgen_name("CGSMainConnectionID") private func CGSMainConnectionID() -> Int32
@_silgen_name("CGSGetActiveSpace") private func CGSGetActiveSpace(_ connection: Int32) -> UInt64
@_silgen_name("CGSCopyManagedDisplaySpaces") private func CGSCopyManagedDisplaySpaces(_ connection: Int32, _ display: CFString?) -> CFArray?

/// Reads the Spaces of the display under the pointer through CGS.
public struct CGSSpaceLayoutReader: SpaceLayoutReader {
    public init() {}

    public func read() throws -> SpaceLayout {
        let connection = CGSMainConnectionID()
        guard connection != 0 else { throw SpaceLayoutError(description: "CGSMainConnectionID answered 0") }
        let active = CGSGetActiveSpace(connection)
        guard active != 0 else { throw SpaceLayoutError(description: "CGSGetActiveSpace answered 0") }
        guard let displays = CGSCopyManagedDisplaySpaces(connection, nil) as? [[String: Any]] else {
            throw SpaceLayoutError(description: "CGSCopyManagedDisplaySpaces answered no displays")
        }
        return try parseSpaceLayout(displays: displays, activeSpace: active, preferred: Self.pointerDisplay())
    }

    /// The identifier of the display the pointer is on, as CGS names displays.
    static func pointerDisplay() -> String? {
        guard let location = CGEvent(source: nil)?.location else { return nil }
        var display: CGDirectDisplayID = 0
        var found: UInt32 = 0
        guard CGGetDisplaysWithPoint(location, 1, &display, &found) == .success, found > 0,
              let uuid = CGDisplayCreateUUIDFromDisplayID(display)?.takeRetainedValue() else { return nil }
        return CFUUIDCreateString(nil, uuid) as String?
    }
}

public struct SwipePostError: Error, Equatable, CustomStringConvertible {
    public let description: String
}

/// Posts the Dock swipe events to the session event tap. Posting without the
/// Accessibility permission is dropped silently by macOS, so it is checked first.
public struct CGEventSwipePoster: SwipePoster {
    let trusted: () -> Bool

    public init(trusted: @escaping () -> Bool = { AXIsProcessTrusted() }) {
        self.trusted = trusted
    }

    public func post(_ events: [DockSwipeEvent]) throws {
        guard trusted() else {
            throw SwipePostError(description: "macOS refuses to let Zettel post events: it lacks the Accessibility permission")
        }
        for swipe in events {
            guard let event = CGEvent(source: nil) else { throw SwipePostError(description: "CGEvent(source:) made no event") }
            let field = { (raw: UInt32) in CGEventField(rawValue: raw)! }
            event.setIntegerValueField(field(DockSwipeFields.eventType), value: DockSwipeFields.dockControlType)
            event.setIntegerValueField(field(DockSwipeFields.hidType), value: DockSwipeFields.dockSwipeHIDType)
            event.setIntegerValueField(field(DockSwipeFields.phase), value: swipe.phase.rawValue)
            event.setDoubleValueField(field(DockSwipeFields.progress), value: swipe.progress)
            event.setIntegerValueField(field(DockSwipeFields.motion), value: DockSwipeFields.horizontal)
            event.setDoubleValueField(field(DockSwipeFields.velocityX), value: swipe.velocity)
            event.setDoubleValueField(field(DockSwipeFields.velocityY), value: swipe.velocity)
            event.post(tap: .cgSessionEventTap)
        }
    }
}

public struct SpaceSwitchTapError: Error, Equatable, CustomStringConvertible {
    public let description: String
}

/// The event tap that hands Control-Left and Control-Right to the switcher.
public final class SpaceSwitchTap {
    public typealias Callback = (CGEventType, CGEvent) -> CGEvent?
    /// Makes the tap: nil when macOS refuses (no Accessibility permission).
    public typealias Create = (CGEventMask, @escaping CGEventTapCallBack, UnsafeMutableRawPointer) -> CFMachPort?

    let switcher: SpaceSwitcher
    let log: Logger
    private var port: CFMachPort?
    private var source: CFRunLoopSource?

    public init(switcher: SpaceSwitcher, log: Logger) {
        self.switcher = switcher
        self.log = log
    }

    public static let systemCreate: Create = { mask, callback, refcon in
        CGEvent.tapCreate(tap: .cgSessionEventTap, place: .headInsertEventTap, options: .defaultTap,
                          eventsOfInterest: mask, callback: callback, userInfo: refcon)
    }

    /// The tap's reaction to one event: what the switcher decides, or a
    /// re-enable when macOS disabled the tap. nil swallows the event.
    func react(type: CGEventType, event: CGEvent) -> CGEvent? {
        switch type {
        case .tapDisabledByTimeout, .tapDisabledByUserInput:
            switcher.tapDisabled(reason: type == .tapDisabledByTimeout ? "it was too slow" : "user input")
            if let port { CGEvent.tapEnable(tap: port, enable: true) }
            return event
        case .keyDown, .keyUp:
            let press = KeyPress(keyCode: event.getIntegerValueField(.keyboardEventKeycode),
                                 flags: event.flags.rawValue, isDown: type == .keyDown)
            return switcher.handle(press) == .swallow ? nil : event
        default:
            return event
        }
    }

    /// Installs the tap on the main run loop. A refused tap is logged and thrown.
    public func start(create: Create = SpaceSwitchTap.systemCreate) throws {
        let mask: CGEventMask = (1 << CGEventType.keyDown.rawValue) | (1 << CGEventType.keyUp.rawValue)
        let callback: CGEventTapCallBack = { _, type, event, refcon in
            let tap = Unmanaged<SpaceSwitchTap>.fromOpaque(refcon!).takeUnretainedValue()
            return tap.react(type: type, event: event).map { Unmanaged.passUnretained($0) }
        }
        guard let port = create(mask, callback, Unmanaged.passUnretained(self).toOpaque()) else {
            log.error(SpaceSwitchOp.switchSpace, "macOS refused the Space switch event tap; Zettel needs the Accessibility permission", [:])
            throw SpaceSwitchTapError(description: "CGEvent.tapCreate answered no tap")
        }
        self.port = port
        let source = CFMachPortCreateRunLoopSource(nil, port, 0)
        self.source = source
        CFRunLoopAddSource(CFRunLoopGetMain(), source, .commonModes)
        CGEvent.tapEnable(tap: port, enable: true)
        log.info(SpaceSwitchOp.switchSpace, "Control-Left and Control-Right switch Spaces instantly", [:])
    }
}
