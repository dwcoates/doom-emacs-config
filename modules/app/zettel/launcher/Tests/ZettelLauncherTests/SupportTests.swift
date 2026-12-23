import Foundation
import UserNotifications
import XCTest
import ZettelProto
@testable import ZettelLauncher

/// The repository's Zettel root, from this file's place in it.
let zettelRoot = URL(fileURLWithPath: #filePath)
    .deletingLastPathComponent().deletingLastPathComponent().deletingLastPathComponent().deletingLastPathComponent()

final class LogTests: XCTestCase {
    /// The cross-language contract (proto/vocab/log-timestamp.json) holds
    /// this renderer to the same answer as Go's, TypeScript's and elisp's.
    func testTheTimestampMatchesTheSharedContract() throws {
        // Arrange
        let vocab = try JSONSerialization.jsonObject(
            with: Data(contentsOf: zettelRoot.appendingPathComponent("proto/vocab/log-timestamp.json"))) as! [String: Any]
        let example = vocab["example"] as! [String: Any]
        let instant = ISO8601DateFormatter.withFractionalSeconds.date(from: example["instant"] as! String)!

        // Act
        let rendered = logTimestamp(instant, zone: TimeZone(identifier: "UTC")!)

        // Assert
        XCTAssertEqual(rendered, example["rendered_in_utc"] as! String)
        let pattern = try NSRegularExpression(pattern: vocab["pattern"] as! String)
        let local = logTimestamp(Date())
        XCTAssertNotNil(pattern.firstMatch(in: local, range: NSRange(local.startIndex..., in: local)), "\(local) breaks the pattern")
    }

    func testTheExecutablesBuildIsItsContentHash() throws {
        // Arrange
        let file = FileManager.default.temporaryDirectory.appendingPathComponent(UUID().uuidString)
        try Data("abc".utf8).write(to: file)

        // Act
        let build = try executableBuild(at: file)

        // Assert: SHA-256("abc"), the value Go's buildreport.HashFile answers.
        XCTAssertEqual(build, "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
    }

    func testANegativeOffsetIsSigned() {
        // Act
        let rendered = logTimestamp(Date(timeIntervalSince1970: 0), zone: TimeZone(secondsFromGMT: -5 * 3600)!)

        // Assert
        XCTAssertEqual(rendered, "1969-12-31T19:00:00.000000-05:00")
    }

    func testALineCarriesEveryRequiredField() throws {
        // Act
        let entry = LogEntry(level: .error, operation: "launcher.x", site: "074892b7d933", template: "m", message: "m",
                             context: ["post": UInt64(7), "cause": "c"])
        let line = logLine(entry, at: Date(timeIntervalSince1970: 0), pid: 9, zone: TimeZone(identifier: "UTC")!)

        // Assert
        let object = try JSONSerialization.jsonObject(with: line) as! [String: Any]
        XCTAssertEqual(object["runtime"] as? String, "launcher")
        XCTAssertEqual(object["level"] as? String, "error")
        XCTAssertEqual(object["verbosity"] as? String, "normal")
        XCTAssertEqual(object["operation"] as? String, "launcher.x")
        XCTAssertEqual(object["message"] as? String, "m")
        XCTAssertEqual(object["site"] as? String, "074892b7d933")
        XCTAssertEqual(object["template"] as? String, "m")
        XCTAssertEqual(object["pid"] as? Int, 9)
        XCTAssertEqual(object["timestamp"] as? String, "1970-01-01T00:00:00.000000+00:00")
        let context = object["context"] as! [String: Any]
        XCTAssertEqual(context["post"] as? Int, 7)
        XCTAssertEqual(context["cause"] as? String, "c")
    }

    func testTheFileLoggerAppendsOneLinePerRecord() throws {
        // Arrange
        let path = FileManager.default.temporaryDirectory.appendingPathComponent(UUID().uuidString).appendingPathComponent("launcher.log")
        let logger = FileLogger(path: path)

        // Act
        logger.info("launcher.x", "one")
        logger.info("launcher.x", "two")

        // Assert
        let lines = try String(contentsOf: path, encoding: .utf8).split(separator: "\n")
        XCTAssertEqual(lines.count, 2)
        XCTAssertTrue(lines[1].contains("\"message\":\"two\""))
    }

    func testTheFileLoggerRotatesBeforeCrossingItsCap() throws {
        // Arrange
        let dir = FileManager.default.temporaryDirectory.appendingPathComponent(UUID().uuidString)
        let path = dir.appendingPathComponent("launcher.log")
        let logger = FileLogger(path: path, cap: 300)

        // Act
        for n in 0..<12 { logger.info("launcher.x", "record {n}", ["n": n]) }

        // Assert
        let current = try String(contentsOf: path, encoding: .utf8)
        XCTAssertTrue(current.contains("record 11"))
        XCTAssertLessThanOrEqual(try Data(contentsOf: path).count, 300)
        XCTAssertTrue(FileManager.default.fileExists(atPath: path.path + ".1"))
        XCTAssertFalse(FileManager.default.fileExists(atPath: path.path + ".6"), "more than five generations were kept")
    }
}

extension ISO8601DateFormatter {
    static let withFractionalSeconds: ISO8601DateFormatter = {
        let f = ISO8601DateFormatter()
        f.formatOptions = [.withInternetDateTime, .withFractionalSeconds]
        return f
    }()
}

final class DaemonAddressTests: XCTestCase {
    func testAnAdvertisementNamesItsAddressAndPid() {
        XCTAssertEqual(parseAdvertisement("127.0.0.1:5000\npid=42\n"), DaemonAdvertisement(address: "127.0.0.1:5000", pid: 42))
    }

    func testALegacyAdvertisementNamesNoPid() {
        XCTAssertEqual(parseAdvertisement("127.0.0.1:5000\n"), DaemonAdvertisement(address: "127.0.0.1:5000", pid: nil))
    }

    func testAnEmptyAdvertisementNamesNothing() {
        XCTAssertNil(parseAdvertisement(""))
        XCTAssertNil(parseAdvertisement("\n\n"))
    }

    func testAMissingFileIsNoAdvertisement() {
        XCTAssertNil(readAdvertisement(stateDir: URL(fileURLWithPath: "/nonexistent-\(UUID().uuidString)")))
    }

    func testTheWatcherReportsTheStandingAndEveryChangedAdvertisement() async throws {
        // Arrange
        let dir = FileManager.default.temporaryDirectory.appendingPathComponent(UUID().uuidString)
        try FileManager.default.createDirectory(at: dir, withIntermediateDirectories: true)
        try "127.0.0.1:1\npid=1\n".write(to: advertisementPath(stateDir: dir), atomically: true, encoding: .utf8)
        let seen = AdvertisementLog()
        let watcher = AdvertisementWatcher(stateDir: dir) { ad in Task { await seen.add(ad) } }

        // Act
        try watcher.start()
        await seen.wait(count: 1)
        try "127.0.0.1:2\npid=2\n".write(to: advertisementPath(stateDir: dir), atomically: true, encoding: .utf8)
        await seen.wait(count: 2)
        try FileManager.default.removeItem(at: advertisementPath(stateDir: dir))
        await seen.wait(count: 3)

        // Assert
        let all = await seen.all
        XCTAssertEqual(all, [DaemonAdvertisement(address: "127.0.0.1:1", pid: 1), DaemonAdvertisement(address: "127.0.0.1:2", pid: 2), nil])
    }

    actor AdvertisementLog {
        private(set) var all: [DaemonAdvertisement?] = []
        private var waiters: [(Int, CheckedContinuation<Void, Never>)] = []
        func add(_ ad: DaemonAdvertisement?) {
            all.append(ad)
            let ready = waiters.filter { all.count >= $0.0 }
            waiters.removeAll { all.count >= $0.0 }
            ready.forEach { $0.1.resume() }
        }
        func wait(count: Int) async {
            if all.count >= count { return }
            await withCheckedContinuation { waiters.append((count, $0)) }
        }
    }
}

final class ConnectTests: XCTestCase {
    func testTheProtocolsErrorIsReadBareOrUnderError() {
        XCTAssertEqual(connectError(fromJSON: Data(#"{"code":"invalid_argument","message":"no"}"#.utf8)),
                       ConnectError(code: "invalid_argument", message: "no"))
        XCTAssertEqual(connectError(fromJSON: Data(#"{"error":{"code":"aborted","message":"x"}}"#.utf8)),
                       ConnectError(code: "aborted", message: "x"))
        XCTAssertNil(connectError(fromJSON: Data("{}".utf8)), "a clean end-of-stream frame read as an error")
        XCTAssertEqual(connectError(fromJSON: Data("not json".utf8))?.code, "unknown")
    }
}

/// Asserted against proto/vocab/home.json, the contract every runtime's
/// resolver shares.
final class HomeTests: XCTestCase {
    func contract() throws -> [String: Any] {
        try JSONSerialization.jsonObject(
            with: Data(contentsOf: zettelRoot.appendingPathComponent("proto/vocab/home.json"))) as! [String: Any]
    }

    /// The contract's cases on this app's one platform.
    func cases() throws -> [[String: Any]] {
        (try contract()["cases"] as! [[String: Any]]).filter { $0["platform"] as! String == "darwin" }
    }

    func testTheVariablesAreTheContracts() throws {
        XCTAssertEqual(ZettelHome.homeVariable, try contract()["home_env"] as! String)
        XCTAssertEqual(ZettelHome.stateVariable, try contract()["state_env"] as! String)
    }

    func testEveryCaseOfTheContractResolvesOrIsRefused() throws {
        for item in try cases() {
            let name = item["name"] as! String
            let resolve = { try ZettelHome(environment: ["ZETTEL_HOME": item["env"] as! String], userHome: item["user_home"] as! String) }
            if item["refused"] as? Bool == true {
                XCTAssertThrowsError(try resolve(), name)
            } else {
                XCTAssertEqual(try resolve().directory.path, item["home"] as? String, name)
            }
        }
    }

    func testARelativeStateDirectoryIsRefused() {
        XCTAssertThrowsError(try ZettelHome(environment: ["ZETTEL_STATE_DIR": "state"], userHome: "/Users/someone"))
    }
}

final class OptionsTests: XCTestCase {
    let home = URL(fileURLWithPath: "/Users/someone")

    func testTheDefaultsAreTheDaemonsStateRootTheLogTheHeldSocketAndTheRunDirectory() throws {
        let options = try parseOptions([], environment: ["ZETTEL_HOME": "/h"], home: home)
        XCTAssertEqual(options, Options(stateDir: URL(fileURLWithPath: "/h/state"),
                                        logPath: URL(fileURLWithPath: "/h/log/launcher.log"),
                                        holder: "/h/sock/launcher-holder.sock",
                                        runDir: URL(fileURLWithPath: "/h/run"),
                                        resident: false))
    }

    func testTheRunDirectoryFollowsTheServicesEnvironment() throws {
        let options = try parseOptions([], environment: ["ZETTEL_LOCK_DIR": "/tmp/run"], home: home)
        XCTAssertEqual(options.runDir, URL(fileURLWithPath: "/tmp/run"))
    }

    func testTheStateRootFollowsTheDaemonsEnvironment() throws {
        let options = try parseOptions([], environment: ["ZETTEL_STATE_DIR": "/tmp/state"], home: home)
        XCTAssertEqual(options.stateDir, URL(fileURLWithPath: "/tmp/state"))
    }

    func testEveryFlagIsRead() throws {
        let options = try parseOptions(["--resident", "--state-dir", "/s", "--log", "/l", "--holder", "/h.sock", "--run-dir", "/r", "-psn_0_1"],
                                       environment: [:], home: home)
        XCTAssertEqual(options, Options(stateDir: URL(fileURLWithPath: "/s"), logPath: URL(fileURLWithPath: "/l"), holder: "/h.sock",
                                        runDir: URL(fileURLWithPath: "/r"), resident: true))
    }

    func testThePermissionModesAreRead() throws {
        XCTAssertEqual(try parseOptions(["--check-notifications"], environment: [:], home: home).mode, .checkNotifications)
        XCTAssertEqual(try parseOptions(["--request-notifications"], environment: [:], home: home).mode, .requestNotifications)
        XCTAssertEqual(try parseOptions(["--check-accessibility"], environment: [:], home: home).mode, .checkAccessibility)
        XCTAssertEqual(try parseOptions(["--request-accessibility"], environment: [:], home: home).mode, .requestAccessibility)
        XCTAssertEqual(try parseOptions([], environment: [:], home: home).mode, .run)
    }

    func testAFlagMissingItsValueIsRefused() {
        XCTAssertThrowsError(try parseOptions(["--log"], environment: [:], home: home)) {
            XCTAssertEqual($0 as? OptionsError, OptionsError(description: "--log needs a path"))
        }
    }

    func testAnUnknownArgumentIsRefused() {
        XCTAssertThrowsError(try parseOptions(["--wat"], environment: [:], home: home)) {
            XCTAssertEqual($0 as? OptionsError, OptionsError(description: "unknown argument --wat"))
        }
    }
}

final class NotificationCenterTests: XCTestCase {
    func testThePostResultOfEachAnswer() {
        XCTAssertEqual(postResult(for: nil), .posted)
        XCTAssertEqual(postResult(for: NSError(domain: UNErrorDomain, code: UNError.Code.notificationsNotAllowed.rawValue)),
                       .notAllowed("the notification center refused: notifications are not allowed"))
        if case .failed(let text) = postResult(for: NSError(domain: "X", code: 3, userInfo: [NSLocalizedDescriptionKey: "bad"])) {
            XCTAssertEqual(text, "X 3: bad")
        } else {
            XCTFail("another error was not a failure")
        }
    }

    func testABannersContentCarriesItsTextAndClickTokenAndNoSound() throws {
        // Arrange
        let banner = bannerRequest().banner

        // Act
        let content = try notificationContent(for: banner)

        // Assert
        XCTAssertEqual(content.title, "✅ ws")
        XCTAssertEqual(content.body, "done")
        XCTAssertNil(content.sound)
        let token = try XCTUnwrap(clickToken(from: content.userInfo))
        XCTAssertEqual(try Zettel_V1_DesktopBannerClickToken(serializedBytes: token), banner.click)
    }

    /// Settings that draw a banner: allowed, alerts on, banner style.
    let drawn = DisplaySettings(authorization: .authorized, alert: .enabled, style: .banner)

    func testOnlySettingsThatDrawABannerLetItOnScreen() {
        let cases: [(String, DisplaySettings, String?)] = [
            ("banner style", drawn, nil),
            ("alert style", DisplaySettings(authorization: .authorized, alert: .enabled, style: .alert), nil),
            ("denied", DisplaySettings(authorization: .denied, alert: .enabled, style: .banner), "notifications are denied"),
            ("never asked", DisplaySettings(authorization: .notDetermined, alert: .enabled, style: .banner),
             "notifications were never allowed (run Zettel --request-notifications)"),
            ("provisional", DisplaySettings(authorization: .provisional, alert: .enabled, style: .banner),
             "notifications are delivered quietly (provisional), never drawn"),
            ("alerts off", DisplaySettings(authorization: .authorized, alert: .disabled, style: .banner), "alerts are off"),
            ("alerts unsupported", DisplaySettings(authorization: .authorized, alert: .notSupported, style: .banner),
             "alerts are not supported"),
            ("style None", DisplaySettings(authorization: .authorized, alert: .enabled, style: .none), "the alert style is None"),
        ]
        for (name, settings, want) in cases {
            XCTAssertEqual(offScreenSetting(settings), want, name)
        }
    }

    func testABannerKeptOffScreenIsNeverHandedToMacOS() async {
        // Arrange
        var added = 0

        // Act
        let result = await gatedPost(DisplaySettings(authorization: .denied, alert: .enabled, style: .banner), bundle: "app.zettel", focus: noFocus) { added += 1 }

        // Assert
        XCTAssertEqual(result, .notAllowed("notifications are denied"))
        XCTAssertEqual(added, 0)
    }

    func testABannerOnScreenIsPostedOnceMacOSTakesIt() async {
        // Arrange
        var added = 0

        // Act
        let result = await gatedPost(drawn, bundle: "app.zettel", focus: noFocus) { added += 1 }

        // Assert
        XCTAssertEqual(result, .posted)
        XCTAssertEqual(added, 1)
    }

    func testABannerMacOSRefusesAnswersItsError() async {
        // Act
        let result = await gatedPost(drawn, bundle: "app.zettel", focus: noFocus) { throw NSError(domain: "X", code: 3, userInfo: [NSLocalizedDescriptionKey: "bad"]) }

        // Assert
        XCTAssertEqual(result, .failed("X 3: bad"))
    }

    /// A Focus state with no Focus on.
    let noFocus: () throws -> FocusState = { FocusState(active: [], modes: [:]) }

    func testABannerAFocusSilencesIsPostedButNotOnScreen() async {
        // Arrange
        var added = 0
        var fixture = FocusStoreFixture()
        fixture.active = ["com.apple.focus.work"]

        // Act
        let result = await gatedPost(drawn, bundle: "app.zettel", focus: { try fixture.parse() }) { added += 1 }

        // Assert
        XCTAssertEqual(result, .silenced(.focus("Work")))
        XCTAssertEqual(added, 1)
    }

    func testABannerAFocusAllowsIsPosted() async {
        // Arrange
        let fixture = FocusStoreFixture()

        // Act
        let result = await gatedPost(drawn, bundle: "com.example.allowed", focus: { try fixture.parse() }) {}

        // Assert
        XCTAssertEqual(result, .posted)
    }

    func testABannerWhoseFocusStateCannotBeReadIsPostedButNotOnScreen() async {
        // Arrange
        var added = 0

        // Act
        let result = await gatedPost(drawn, bundle: "app.zettel", focus: { throw FocusReadError("Assertions.json is not JSON") }) { added += 1 }

        // Assert
        XCTAssertEqual(result, .silenced(.focusUnreadable("Assertions.json is not JSON")))
        XCTAssertEqual(added, 1)
    }

    func testTheCheckReportsTheSameAnswerAPostGets() {
        let cases: [(String, DisplaySettings)] = [
            ("drawn", drawn),
            ("denied", DisplaySettings(authorization: .denied, alert: .enabled, style: .banner)),
            ("style None", DisplaySettings(authorization: .authorized, alert: .enabled, style: .none)),
        ]
        for (name, settings) in cases {
            // Act
            let report = displayReport(settings)

            // Assert
            XCTAssertEqual(report.allowed, offScreenSetting(settings) == nil, name)
            if let setting = offScreenSetting(settings) {
                XCTAssertEqual(report.line, "Zettel's banners stay off screen: \(setting) (System Settings → Notifications → Zettel)", name)
            } else {
                XCTAssertEqual(report.line, "Zettel may notify", name)
            }
        }
    }

    func testANotificationWithNoTokenHasNone() {
        XCTAssertNil(clickToken(from: [:]))
    }
}
