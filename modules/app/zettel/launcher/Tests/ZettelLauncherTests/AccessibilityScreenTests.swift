import ApplicationServices
import Foundation
import XCTest
@testable import ZettelLauncher

/// An Accessibility element of a scripted tree.
struct FakeNode: AccessibilityNode {
    var role: String?
    var subrole: String?
    var identifier: String?
    var nodeDescription: String?
    var rawActionNames: [String] = []
    var children: [FakeNode] = []
    var roleError: Int32?
}

/// When a scripted window is torn down: it answers its first `readsLeft`
/// reads, and every read after them answers as a gone element would.
final class Teardown {
    var readsLeft: Int
    /// How many reads it answered.
    private(set) var reads = 0

    init(readsLeft: Int = .max) {
        self.readsLeft = readsLeft
    }

    /// Spends one read, answering whether the window was still there for it.
    func read() -> Bool {
        reads += 1
        guard readsLeft > 0 else { return false }
        readsLeft -= 1
        return true
    }
}

/// A scripted element of a window that `teardown` tears down partway
/// through its reads.
struct TearingNode: AccessibilityNode {
    let shape: FakeNode
    let teardown: Teardown

    var role: String? { teardown.read() ? shape.role : nil }
    var subrole: String? { teardown.read() ? shape.subrole : nil }
    var identifier: String? { teardown.read() ? shape.identifier : nil }
    var nodeDescription: String? { teardown.read() ? shape.nodeDescription : nil }
    var rawActionNames: [String] { teardown.read() ? shape.rawActionNames : [] }
    var children: [TearingNode] {
        teardown.read() ? shape.children.map { TearingNode(shape: $0, teardown: teardown) } : []
    }
    var roleError: Int32? { teardown.read() ? shape.roleError : AXError.invalidUIElement.rawValue }
}

let closeRaw = "Name:Close\nTarget:0x0\nSelector:(null)"

/// A notification's group as macOS 26.2 draws it (measured 2026-11-25).
func notificationGroup(_ identifier: String?, _ description: String, subrole: String = "AXNotificationCenterBanner") -> FakeNode {
    FakeNode(role: "AXGroup", subrole: subrole, identifier: identifier, nodeDescription: description,
             rawActionNames: ["AXPress", "Name:Show Details\nTarget:0x0\nSelector:(null)", closeRaw],
             children: [FakeNode(role: "AXStaticText", identifier: "title"), FakeNode(role: "AXStaticText", identifier: "body")])
}

/// A window on screen: Notification Center's hosting groups around a scroll
/// area holding the notifications directly, beside the overlay group
/// (measured 2026-12-03).
func bannerWindow(_ groups: [FakeNode]) -> FakeNode {
    FakeNode(role: "AXWindow", subrole: "AXSystemDialog", children: [
        FakeNode(role: "AXGroup", subrole: "AXHostingView", children: [
            FakeNode(role: "AXGroup", children: [
                FakeNode(role: "AXScrollArea", children: groups),
                FakeNode(role: "AXGroup", identifier: onScreenOverlayIdentifier),
            ]),
        ]),
    ])
}

/// A window on screen while several alerts of one app stack: they sit under
/// the notification list group, after its heading and buttons (measured on
/// macOS 26.2, 2026-12-03).
func stackedAlertsWindow(_ groups: [FakeNode]) -> FakeNode {
    bannerWindow([
        FakeNode(role: "AXGroup", identifier: notificationListIdentifier, children: [
            FakeNode(role: "AXHeading", nodeDescription: "Zettel"),
            FakeNode(role: "AXButton", nodeDescription: "Confirm Show Less"),
            FakeNode(role: "AXButton", nodeDescription: "Clear"),
        ] + groups),
    ])
}

/// The panel the user opens from the menu bar: its history sits under the
/// notification list group, after its heading and button, beside the
/// widgets' grid, with the overlay group beside the scroll area (measured on
/// macOS 26.2, 2026-12-15).
func panelWindow(_ groups: [FakeNode]) -> FakeNode {
    FakeNode(role: "AXWindow", subrole: "AXSystemDialog", children: [
        FakeNode(role: "AXGroup", subrole: "AXHostingView", children: [
            FakeNode(role: "AXGroup", children: [
                FakeNode(role: "AXScrollArea", children: [
                    FakeNode(role: "AXGroup", identifier: notificationListIdentifier, children: [
                        FakeNode(role: "AXHeading"),
                        FakeNode(role: "AXButton"),
                    ] + groups),
                    FakeNode(role: "AXOpaqueProviderGroup", subrole: widgetGridSubrole, children: [
                        FakeNode(role: "AXGroup", identifier: "widget-local:com.apple.clock:com.apple.clock.WorldClockWidget:com.apple.mobiletimer.WorldClock"),
                    ]),
                ]),
                FakeNode(role: "AXGroup", identifier: onScreenOverlayIdentifier),
            ]),
        ]),
    ])
}

/// The panel holding its history under the notification list with neither
/// the widgets' grid nor the overlay group.
func panelWithoutWidgetsWindow(_ groups: [FakeNode]) -> FakeNode {
    FakeNode(role: "AXWindow", subrole: "AXSystemDialog", children: [
        FakeNode(role: "AXGroup", subrole: "AXHostingView", children: [
            FakeNode(role: "AXScrollArea", children: [
                FakeNode(role: "AXGroup", identifier: notificationListIdentifier, children: groups),
            ]),
        ]),
    ])
}

final class ScanWindowsTests: XCTestCase {
    func testANotificationOnScreenIsFoundWithItsActions() {
        // Arrange
        let windows = [(key: "w1", node: bannerWindow([notificationGroup("A", "Slack, New message, hi")]))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [
            ShownNotification(identifier: "A", description: "Slack, New message, hi", actions: ["AXPress", "Show Details", "Close"]),
        ], notificationWindows: ["w1"]))
        XCTAssertEqual(result.elements["A"]?.nodeDescription, "Slack, New message, hi")
    }

    func testThePanelsHistoryBesideTheWidgetsAndOverlayIsNeverPartOfTheScan() {
        // Arrange: the full panel, whose history holds a notification with
        // no identifier too.
        let windows = [(key: "p", node: panelWindow([
            notificationGroup("H", "Slack, Old, message"),
            notificationGroup(nil, "Zettel, Older, message"),
        ]))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: []))
        XCTAssertTrue(result.elements.isEmpty)
    }

    func testThePanelsHistoryWithoutWidgetsOrOverlayIsNeverPartOfTheScan() {
        // Arrange
        let windows = [(key: "p", node: panelWithoutWidgetsWindow([notificationGroup("H", "Slack, Old, message")]))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: []))
        XCTAssertTrue(result.elements.isEmpty)
    }

    func testAlertsStackedOnScreenUnderTheListAreFound() {
        // Arrange
        let windows = [(key: "w1", node: stackedAlertsWindow([
            notificationGroup("A", "Zettel, a, b", subrole: "AXNotificationCenterAlert"),
            notificationGroup("B", "Zettel, c, d", subrole: "AXNotificationCenterAlert"),
        ]))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan.notifications.map(\.identifier), ["A", "B"])
        XCTAssertEqual(result.scan.notificationWindows, ["w1"])
        XCTAssertEqual(Set(result.elements.keys), ["A", "B"])
    }

    func testAStackIsOneNotification() {
        // Arrange
        let stack = notificationGroup("S", "Slack, New message, hi, stacked", subrole: "AXNotificationCenterBannerStack")
        let windows = [(key: "w1", node: bannerWindow([stack]))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan.notifications.map(\.identifier), ["S"])
    }

    func testEveryWindowsNotificationsAreFound() {
        // Arrange
        let windows = [
            (key: "w1", node: bannerWindow([notificationGroup("A", "Slack, a, b")])),
            (key: "w2", node: bannerWindow([notificationGroup("B", "Messages, c, d")])),
        ]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan.notifications.map(\.identifier), ["A", "B"])
        XCTAssertEqual(result.scan.notificationWindows, ["w1", "w2"])
        XCTAssertTrue(result.scan.unrecognizedWindows.isEmpty)
        XCTAssertTrue(result.scan.emptyWindows.isEmpty)
    }

    func testAWindowWithNoNotificationGroupIsEmpty() {
        // Arrange: a group whose subrole no longer names a notification.
        let renamed = FakeNode(role: "AXGroup", subrole: "AXSomethingNew", identifier: "A", nodeDescription: "Slack, a, b")
        let windows = [(key: "w1", node: bannerWindow([renamed]))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [], emptyWindows: ["w1": layoutOutline(windows[0].node)]))
    }

    func testANotificationWithNoIdentifierMakesItsWindowUnrecognized() {
        // Arrange
        let windows = [(key: "w1", node: bannerWindow([notificationGroup(nil, "Slack, a, b"), notificationGroup("B", "Slack, c, d")]))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan.notifications.map(\.identifier), ["B"])
        XCTAssertEqual(Array(result.scan.unrecognizedWindows.keys), ["w1"])
        XCTAssertTrue(result.scan.emptyWindows.isEmpty)
    }

    func testTheApplicationElementListedAmongTheWindowsIsNoWindow() {
        // Arrange: the entry macOS 26.2 listed among Notification Center's
        // windows (seen 2026-11-29): its application element, holding the
        // menu bar, beside a banner.
        let application = FakeNode(role: applicationRole, children: [
            FakeNode(role: "AXMenuBar", identifier: "_NS:430", children: [FakeNode(role: "AXMenuBarItem")]),
        ])
        let windows = [
            (key: "app", node: application),
            (key: "w1", node: bannerWindow([notificationGroup("A", "Slack, a, b")])),
        ]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [
            ShownNotification(identifier: "A", description: "Slack, a, b", actions: ["AXPress", "Show Details", "Close"]),
        ], notificationWindows: ["w1"], applicationEntries: ["app"]))
    }

    func testAWindowGoneBeforeItIsReadIsVanishedNotUnrecognized() {
        // Arrange: a window that closed between the window list's read and
        // its own (seen 2026-12-03), beside a banner.
        let windows = [
            (key: "gone", node: FakeNode(roleError: AXError.invalidUIElement.rawValue)),
            (key: "w1", node: bannerWindow([notificationGroup("A", "Slack, a, b")])),
        ]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [
            ShownNotification(identifier: "A", description: "Slack, a, b", actions: ["AXPress", "Show Details", "Close"]),
        ], notificationWindows: ["w1"], vanishedWindows: ["gone"]))
    }

    func testAWindowTornDownAfterItsFirstReadIsVanishedNotUnreadable() {
        // Arrange: a window that answered one read and was gone for the rest
        // (seen 2026-12-15 19:40:38 and 19:54:51 UTC as an unreadable window
        // laid out as `?[AXError -25202]`).
        let windows = [(key: "w1", node: TearingNode(shape: FakeNode(role: "AXWindow"), teardown: Teardown(readsLeft: 1)))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [], vanishedWindows: ["w1"]))
    }

    func testAWindowTornDownByItsLastReadIsVanishedWithNoNotifications() {
        // Arrange: count the reads a banner's window answers, then script it
        // torn down for the last of them alone.
        let shape = bannerWindow([notificationGroup("A", "Slack, a, b")])
        let live = Teardown()
        _ = scanWindows([(key: "w1", node: TearingNode(shape: shape, teardown: live))])
        let windows = [(key: "w1", node: TearingNode(shape: shape, teardown: Teardown(readsLeft: live.reads - 1)))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [], vanishedWindows: ["w1"]))
        XCTAssertTrue(result.elements.isEmpty)
    }

    func testAWindowThereForEveryReadShowsItsNotifications() {
        // Arrange
        let windows = [(key: "w1", node: TearingNode(shape: bannerWindow([notificationGroup("A", "Slack, a, b")]), teardown: Teardown()))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [
            ShownNotification(identifier: "A", description: "Slack, a, b", actions: ["AXPress", "Show Details", "Close"]),
        ], notificationWindows: ["w1"]))
    }

    func testAWindowWhoseRoleCannotBeReadIsUnreadableWithItsError() {
        // Arrange: a window answering `?` with no children (seen in the
        // launcher's log, 2026-12-15), its role read failing short of gone.
        let windows = [(key: "w1", node: FakeNode(roleError: AXError.cannotComplete.rawValue))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [], unreadableWindows: ["w1": "?[AXError -25204]"]))
    }

    func testAWindowWhoseRoleCannotBeReadStillShowsTheNotificationsItHolds() {
        // Arrange
        var window = bannerWindow([notificationGroup("A", "Slack, a, b")])
        window.role = nil
        window.roleError = AXError.cannotComplete.rawValue

        // Act
        let result = scanWindows([(key: "w1", node: window)])

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [
            ShownNotification(identifier: "A", description: "Slack, a, b", actions: ["AXPress", "Show Details", "Close"]),
        ], notificationWindows: ["w1"]))
    }

    func testAWindowOnScreenHoldingNoNotificationIsIdleWithItsLayout() {
        // Arrange: the window macOS 26.2 leaves for a moment after a Close
        // (measured 2026-11-26), and at times opens so in place of the one it
        // closed (seen 2026-12-18): the banner's group without its subrole.
        let windows = [(key: "w1", node: bannerWindow([FakeNode(role: "AXGroup")]))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [], idleWindows: [
            "w1": "AXWindow/AXSystemDialog(AXGroup/AXHostingView(AXGroup(AXScrollArea(AXGroup),AXGroup#widgets-overlay-view)))",
        ]))
    }

    func testAWindowOnScreenHoldingSomethingElseIsEmptyNotIdle() {
        // Arrange: the type-to-Siri field drawn in the on-screen window
        // (seen 2026-12-03).
        let siri = FakeNode(role: "AXGroup", subrole: "AXFloatingWindow", identifier: "SiriWindow", children: [
            FakeNode(role: "AXList", identifier: "SiriView"),
        ])
        let windows = [(key: "w1", node: bannerWindow([siri]))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [], emptyWindows: ["w1": layoutOutline(windows[0].node)]))
    }

    func testAStackedAlertsWindowWithItsAlertsGoneIsEmptyNotThePanel() {
        // Arrange: the stack's list left with no alert in it.
        let windows = [(key: "w1", node: stackedAlertsWindow([]))]

        // Act
        let result = scanWindows(windows)

        // Assert
        XCTAssertEqual(result.scan, ScreenScan(notifications: [], emptyWindows: ["w1": layoutOutline(windows[0].node)]))
    }
}

final class IsIdleOnScreenTests: XCTestCase {
    func testTheOnScreenWindowHoldingABareGroupIsIdle() {
        XCTAssertTrue(isIdleOnScreen(bannerWindow([FakeNode(role: "AXGroup")])))
    }

    func testTheOnScreenWindowWithAnEmptyScrollAreaIsIdle() {
        XCTAssertTrue(isIdleOnScreen(bannerWindow([])))
    }

    func testTheOverlaysOwnChildrenDoNotCount() {
        // Arrange
        let window = FakeNode(role: "AXWindow", subrole: "AXSystemDialog", children: [
            FakeNode(role: "AXGroup", identifier: onScreenOverlayIdentifier, children: [FakeNode(role: "AXButton")]),
        ])

        // Act, Assert
        XCTAssertTrue(isIdleOnScreen(window))
    }

    func testBareContainersWithoutTheOverlayAreNotIdle() {
        let window = FakeNode(role: "AXWindow", subrole: "AXSystemDialog", children: [
            FakeNode(role: "AXScrollArea", children: [FakeNode(role: "AXGroup")]),
        ])
        XCTAssertFalse(isIdleOnScreen(window))
    }

    func testAnElementThatIsNoContainerIsNotIdle() {
        XCTAssertFalse(isIdleOnScreen(bannerWindow([FakeNode(role: "AXStaticText")])))
    }

    func testAContainerWithAnotherSubroleIsNotIdle() {
        XCTAssertFalse(isIdleOnScreen(bannerWindow([FakeNode(role: "AXGroup", subrole: "AXSomethingNew")])))
    }

    func testAContainerWithAnIdentifierIsNotIdle() {
        XCTAssertFalse(isIdleOnScreen(bannerWindow([FakeNode(role: "AXGroup", identifier: "A")])))
    }

    func testAContainerWithADescriptionIsNotIdle() {
        XCTAssertFalse(isIdleOnScreen(bannerWindow([FakeNode(role: "AXGroup", nodeDescription: "Slack, a, b")])))
    }

    func testAContainerOfferingAnActionIsNotIdle() {
        XCTAssertFalse(isIdleOnScreen(bannerWindow([FakeNode(role: "AXGroup", rawActionNames: [closeRaw])])))
    }

    func testAnElementWhoseRoleCannotBeReadIsNotIdle() {
        XCTAssertFalse(isIdleOnScreen(bannerWindow([FakeNode(roleError: AXError.cannotComplete.rawValue)])))
    }
}

final class LayoutOutlineTests: XCTestCase {
    func testDescriptionsAreLeftOut() {
        XCTAssertEqual(layoutOutline(notificationGroup("A", "Slack, secret, text")),
                       "AXGroup/AXNotificationCenterBanner#A(AXStaticText#title,AXStaticText#body)")
    }

    func testAnElementWithNoRoleIsAQuestionMark() {
        XCTAssertEqual(layoutOutline(FakeNode(role: nil)), "?")
    }

    func testAnElementWhoseRoleReadFailedCarriesTheError() {
        XCTAssertEqual(layoutOutline(FakeNode(roleError: AXError.cannotComplete.rawValue)), "?[AXError -25204]")
    }

    func testALargeTreeIsCutOffAtTheLimit() {
        // Arrange
        let wide = FakeNode(role: "AXGroup", children: Array(repeating: FakeNode(role: "AXStaticText"), count: layoutOutlineLimit + 5))

        // Act
        let outline = layoutOutline(wide)

        // Assert: the group and limit - 1 texts, then the cut.
        XCTAssertEqual(outline.components(separatedBy: "AXStaticText").count - 1, layoutOutlineLimit - 1)
        XCTAssertTrue(outline.hasSuffix(",…)"))
    }
}

final class ActionNameTests: XCTestCase {
    func testACustomActionIsItsName() {
        XCTAssertEqual(actionName(closeRaw), "Close")
    }

    func testAStandardActionIsItself() {
        XCTAssertEqual(actionName("AXPress"), "AXPress")
    }
}

final class AccessibilityReportTests: XCTestCase {
    func testATrustedAppMayUseAccessibility() {
        XCTAssertEqual(accessibilityReport(trusted: true).line, "Zettel may use Accessibility")
        XCTAssertTrue(accessibilityReport(trusted: true).allowed)
    }

    func testAnUntrustedAppIsToldWhereToAllowIt() {
        XCTAssertFalse(accessibilityReport(trusted: false).allowed)
        XCTAssertTrue(accessibilityReport(trusted: false).line.contains("Privacy & Security → Accessibility"))
    }
}

final class AccessibilityNodeTests: XCTestCase {
    func testAnElementIsGoneWhenItsRoleReadAnswersInvalidUIElement() {
        XCTAssertTrue(FakeNode(roleError: AXError.invalidUIElement.rawValue).isGone)
    }

    func testAnElementWhoseRoleReadFailedOtherwiseIsNotGone() {
        XCTAssertFalse(FakeNode(roleError: AXError.cannotComplete.rawValue).isGone)
    }

    func testAnElementWhoseRoleWasReadIsNotGone() {
        XCTAssertFalse(FakeNode(role: "AXWindow").isGone)
    }
}
