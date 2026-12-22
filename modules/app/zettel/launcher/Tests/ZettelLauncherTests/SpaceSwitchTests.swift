import CoreGraphics
import XCTest
@testable import ZettelLauncher

private struct StubError: Error, CustomStringConvertible { let description = "boom" }

private final class FakeLayout: SpaceLayoutReader {
    var layout: Result<SpaceLayout, Error>
    var reads = 0
    init(_ layout: Result<SpaceLayout, Error>) { self.layout = layout }
    func read() throws -> SpaceLayout { reads += 1; return try layout.get() }
}

private final class FakePoster: SwipePoster {
    var posted: [[DockSwipeEvent]] = []
    var failure: Error?
    func post(_ events: [DockSwipeEvent]) throws {
        if let failure { throw failure }
        posted.append(events)
    }
}

final class SpaceSwitchTests: XCTestCase {
    private var clock = 0.0
    private let log = RecordingLogger()

    private func switcher(_ layout: FakeLayout, _ poster: FakePoster) -> SpaceSwitcher {
        SpaceSwitcher(layout: layout, poster: poster, now: { [unowned self] in clock }, schedule: { $0() }, log: log)
    }

    private func press(_ code: Int64, down: Bool = true, flags: UInt64 = KeyFlags.control) -> KeyPress {
        KeyPress(keyCode: code, flags: flags, isDown: down)
    }

    // MARK: gesture event construction

    func testASwitchIsThreeEventsBeganChangedEnded() {
        XCTAssertEqual(dockSwipeEvents(.right).map(\.phase), [.began, .changed, .ended])
    }

    func testRightCarriesPositiveProgressAndVelocity() {
        for event in dockSwipeEvents(.right) {
            XCTAssertEqual(event.progress, 0.000016)
            XCTAssertEqual(event.velocity, 2000)
        }
    }

    func testLeftCarriesNegativeProgressAndVelocity() {
        for event in dockSwipeEvents(.left) {
            XCTAssertEqual(event.progress, -0.000016)
            XCTAssertEqual(event.velocity, -2000)
        }
    }

    func testThePhaseRawValuesAreTheGestureFieldValues() {
        XCTAssertEqual([SwipePhase.began, .changed, .ended].map(\.rawValue), [1, 2, 4])
    }

    func testTheSystemPosterRefusesWithoutAccessibilityAndPostsNothing() {
        XCTAssertThrowsError(try CGEventSwipePoster(trusted: { false }).post(dockSwipeEvents(.left))) {
            XCTAssertTrue("\($0)".contains("Accessibility"))
        }
    }

    // MARK: shortcut handling

    func testControlArrowsAreTheShortcuts() {
        XCTAssertEqual(spaceShortcut(press(123)), .left)
        XCTAssertEqual(spaceShortcut(press(124)), .right)
    }

    func testFnAndNumericPadBitsOfAnArrowKeyAreAllowed() {
        XCTAssertEqual(spaceShortcut(press(123, flags: KeyFlags.control | 0x800000 | 0x200000)), .left)
    }

    func testOtherModifiersOrKeysAreNotShortcuts() {
        XCTAssertNil(spaceShortcut(press(123, flags: 0)))
        XCTAssertNil(spaceShortcut(press(123, flags: KeyFlags.control | KeyFlags.shift)))
        XCTAssertNil(spaceShortcut(press(123, flags: KeyFlags.control | KeyFlags.option)))
        XCTAssertNil(spaceShortcut(press(123, flags: KeyFlags.control | KeyFlags.command)))
        XCTAssertNil(spaceShortcut(press(125)))
    }

    func testAShortcutKeyDownSwitchesAndIsSwallowed() {
        let poster = FakePoster()
        let s = switcher(FakeLayout(.success(SpaceLayout(count: 3, index: 1))), poster)
        XCTAssertEqual(s.handle(press(124)), .swallow)
        XCTAssertEqual(poster.posted, [dockSwipeEvents(.right)])
    }

    func testTheMatchingKeyUpIsSwallowedOnce() {
        let s = switcher(FakeLayout(.success(SpaceLayout(count: 3, index: 1))), FakePoster())
        _ = s.handle(press(124))
        XCTAssertEqual(s.handle(press(124, down: false, flags: 0)), .swallow)
        XCTAssertEqual(s.handle(press(124, down: false, flags: 0)), .passThrough)
    }

    func testOtherKeysPassThroughUntouched() {
        let poster = FakePoster()
        let s = switcher(FakeLayout(.success(SpaceLayout(count: 3, index: 1))), poster)
        XCTAssertEqual(s.handle(press(0, flags: 0)), .passThrough)
        XCTAssertEqual(s.handle(press(124, flags: KeyFlags.command | KeyFlags.control)), .passThrough)
        XCTAssertTrue(poster.posted.isEmpty)
    }

    func testAtTheFirstSpaceLeftDoesNothingButIsSwallowed() {
        let poster = FakePoster()
        let s = switcher(FakeLayout(.success(SpaceLayout(count: 3, index: 0))), poster)
        XCTAssertEqual(s.handle(press(123)), .swallow)
        XCTAssertTrue(poster.posted.isEmpty)
    }

    func testAtTheLastSpaceRightDoesNothingButIsSwallowed() {
        let poster = FakePoster()
        let s = switcher(FakeLayout(.success(SpaceLayout(count: 3, index: 2))), poster)
        XCTAssertEqual(s.handle(press(124)), .swallow)
        XCTAssertTrue(poster.posted.isEmpty)
    }

    func testAPredictionStandsInForTheLayoutWithinItsTTL() {
        let layout = FakeLayout(.success(SpaceLayout(count: 2, index: 0)))
        let poster = FakePoster()
        let s = switcher(layout, poster)
        _ = s.handle(press(124))
        clock = SpaceSwitcher.predictionTTL / 2
        _ = s.handle(press(124))
        XCTAssertEqual(poster.posted.count, 1, "the second right is past the last Space the first reached")
        XCTAssertEqual(layout.reads, 1)
    }

    func testTheLayoutIsReadAgainAfterTheTTL() {
        let layout = FakeLayout(.success(SpaceLayout(count: 3, index: 0)))
        let s = switcher(layout, FakePoster())
        _ = s.handle(press(124))
        clock = SpaceSwitcher.predictionTTL + 0.01
        _ = s.handle(press(124))
        XCTAssertEqual(layout.reads, 2)
    }

    func testAnOverlongSpaceCountIsBoundedByLayoutMoved() {
        XCTAssertNil(SpaceLayout(count: 1, index: 0).moved(.left))
        XCTAssertNil(SpaceLayout(count: 1, index: 0).moved(.right))
        XCTAssertEqual(SpaceLayout(count: 3, index: 1).moved(.left), SpaceLayout(count: 3, index: 0))
    }

    func testSupportedBelowMacOS27Only() {
        XCTAssertTrue(spaceSwitchSupported(majorVersion: 26))
        XCTAssertFalse(spaceSwitchSupported(majorVersion: 27))
    }

    func testTheSwitchIsPostedOnlyWhenTheScheduledWorkRuns() {
        var pending: [() -> Void] = []
        let poster = FakePoster()
        let s = SpaceSwitcher(layout: FakeLayout(.success(SpaceLayout(count: 3, index: 1))), poster: poster,
                              now: { 0 }, schedule: { pending.append($0) }, log: log)
        XCTAssertEqual(s.handle(press(124)), .swallow)
        XCTAssertTrue(poster.posted.isEmpty, "the tap's callback returns before anything is posted")
        pending.forEach { $0() }
        XCTAssertEqual(poster.posted.count, 1)
    }

    // MARK: layout parsing

    private func display(_ id: String, spaces: [UInt64], current: UInt64?) -> [String: Any] {
        var d: [String: Any] = ["Display Identifier": id, "Spaces": spaces.map { ["id64": NSNumber(value: $0)] }]
        if let current { d["Current Space"] = ["id64": NSNumber(value: current)] }
        return d
    }

    func testTheLayoutIsTheIndexOfTheCurrentSpace() throws {
        let layout = try parseSpaceLayout(displays: [display("A", spaces: [10, 20, 30], current: 20)], activeSpace: 10, preferred: nil)
        XCTAssertEqual(layout, SpaceLayout(count: 3, index: 1))
    }

    func testThePreferredDisplayIsChosen() throws {
        let layout = try parseSpaceLayout(displays: [display("A", spaces: [1, 2], current: 1), display("B", spaces: [7, 8, 9], current: 9)], activeSpace: 1, preferred: "B")
        XCTAssertEqual(layout, SpaceLayout(count: 3, index: 2))
    }

    func testTheActiveSpaceStandsInWithoutACurrentSpaceEntry() throws {
        let layout = try parseSpaceLayout(displays: [display("A", spaces: [5, 6], current: nil)], activeSpace: 6, preferred: nil)
        XCTAssertEqual(layout.index, 1)
    }

    func testLayoutErrors() {
        let cases: [(String, [[String: Any]], String)] = [
            ("no displays", [], "no displays"),
            ("no spaces", [display("A", spaces: [], current: 1)], "no Spaces"),
            ("current not listed", [display("A", spaces: [1, 2], current: 3)], "not among"),
            ("an id64 is missing", [["Display Identifier": "A", "Spaces": [["id64": NSNumber(value: 1)], [String: Any]()]]], "no id64"),
        ]
        for (name, displays, expected) in cases {
            XCTAssertThrowsError(try parseSpaceLayout(displays: displays, activeSpace: 1, preferred: nil), name) {
                XCTAssertTrue("\($0)".contains(expected), "\(name): \($0)")
            }
        }
    }

    // MARK: error paths and their canonical log

    func testAnUnreadableLayoutLogsAnErrorPostsNothingAndSwallowsTheKey() {
        let poster = FakePoster()
        let s = switcher(FakeLayout(.failure(StubError())), poster)
        XCTAssertEqual(s.handle(press(124)), .swallow)
        XCTAssertTrue(poster.posted.isEmpty)
        let record = log.first(.error, "could not read the Spaces, so right switched nothing")
        XCTAssertEqual(record?.operation, "launcher.space_switch")
        XCTAssertEqual(record?.context["cause"], "boom")
    }

    func testARefusedPostLogsAnErrorWithItsContextAndSwallowsTheKey() {
        let poster = FakePoster()
        poster.failure = StubError()
        let s = switcher(FakeLayout(.success(SpaceLayout(count: 3, index: 1))), poster)
        XCTAssertEqual(s.handle(press(123)), .swallow)
        let record = log.first(.error, "posting the Dock swipe for left failed, so it switched nothing")
        XCTAssertEqual(record?.context["from_index"], "1")
        XCTAssertEqual(record?.context["count"], "3")
        XCTAssertEqual(record?.context["cause"], "boom")
    }

    func testARefusedPostLeavesNoPrediction() {
        let layout = FakeLayout(.success(SpaceLayout(count: 3, index: 1)))
        let poster = FakePoster()
        poster.failure = StubError()
        let s = switcher(layout, poster)
        _ = s.handle(press(123))
        poster.failure = nil
        _ = s.handle(press(123))
        XCTAssertEqual(layout.reads, 2)
        XCTAssertEqual(poster.posted.count, 1)
    }

    func testTheEdgeIsLoggedAtDebug() {
        let s = switcher(FakeLayout(.success(SpaceLayout(count: 2, index: 1))), FakePoster())
        _ = s.handle(press(124))
        XCTAssertEqual(log.first(.debug, "at the end of the Spaces, right switched nothing")?.context["index"], "1")
    }

    func testADisabledTapLogsAnErrorAndForgetsItsState() {
        let layout = FakeLayout(.success(SpaceLayout(count: 3, index: 0)))
        let s = switcher(layout, FakePoster())
        _ = s.handle(press(124))
        s.tapDisabled(reason: "it was too slow")
        XCTAssertNotNil(log.first(.error, "macOS disabled the Space switch event tap (it was too slow); the launcher enables it again"))
        XCTAssertEqual(s.handle(press(124, down: false, flags: 0)), .passThrough)
        _ = s.handle(press(124))
        XCTAssertEqual(layout.reads, 2)
    }

    func testARefusedTapIsLoggedAndThrown() {
        let tap = SpaceSwitchTap(switcher: switcher(FakeLayout(.success(SpaceLayout(count: 1, index: 0))), FakePoster()), log: log)
        XCTAssertThrowsError(try tap.start(create: { _, _, _ in nil }))
        XCTAssertNotNil(log.first(.error, "macOS refused the Space switch event tap; Zettel needs the Accessibility permission"))
    }
}
