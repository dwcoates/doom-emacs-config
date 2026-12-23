import Foundation
import XCTest
@testable import ZettelLauncher

/// The Emacs app a click or an open by hand brings forward (Emacs.swift).
final class EmacsApplicationTests: XCTestCase {
    func testTheBundleNamesThePinnedApp() throws {
        // Act
        let app = try emacsApplication(info: [emacsApplicationKey: "/Applications/Zettel Emacs.app"])

        // Assert
        XCTAssertEqual(app.path, "/Applications/Zettel Emacs.app")
    }

    func testABundleWithoutTheKeyIsRefused() {
        let cases: [(String, [String: Any]?)] = [
            ("no info", nil),
            ("no key", ["CFBundleIdentifier": "app.zettel"]),
            ("empty", [emacsApplicationKey: ""]),
            ("not a string", [emacsApplicationKey: 7]),
        ]
        for (name, info) in cases {
            XCTAssertThrowsError(try emacsApplication(info: info), name) { error in
                XCTAssertTrue("\(error)".contains("names no Emacs app under \(emacsApplicationKey)"), "\(name): \(error)")
            }
        }
    }

    func testTheBundleNamesItsInstallsLaunchAgent() throws {
        XCTAssertEqual(try launchAgent(info: [launchAgentKey: "app.zettel.launcher.ab"]), "app.zettel.launcher.ab")
    }

    func testABundleWithoutALaunchAgentIsRefused() {
        let cases: [(String, [String: Any]?)] = [("no info", nil), ("empty", [launchAgentKey: ""]), ("not a string", [launchAgentKey: 7])]
        for (name, info) in cases {
            XCTAssertThrowsError(try launchAgent(info: info), name) { error in
                XCTAssertTrue("\(error)".contains("names no launchd agent under \(launchAgentKey)"), "\(name): \(error)")
            }
        }
    }

    func testARelativePathIsRefused() {
        XCTAssertThrowsError(try emacsApplication(info: [emacsApplicationKey: "Emacs.app"])) { error in
            XCTAssertTrue("\(error)".contains("is not an absolute path"), "\(error)")
        }
    }

    /// The shipped bundle plist leaves the key to bin/build-launcher.sh, which
    /// takes it from the emacs requirement: one source for the pinned app.
    func testTheCommittedPlistLeavesTheKeyToTheBuild() throws {
        let plist = try String(contentsOf: zettelRoot.appendingPathComponent("launcher/Bundle/Info.plist"), encoding: .utf8)
        XCTAssertFalse(plist.contains(emacsApplicationKey))
    }

    /// No source resolves Emacs by its bundle ID, which every Emacs build shares.
    func testNoSourceResolvesEmacsByBundleID() throws {
        let sources = zettelRoot.appendingPathComponent("launcher/Sources")
        let files = FileManager.default.enumerator(at: sources, includingPropertiesForKeys: nil)!
            .compactMap { $0 as? URL }.filter { $0.pathExtension == "swift" }
        for file in files {
            let text = try String(contentsOf: file, encoding: .utf8)
            XCTAssertFalse(text.contains("urlForApplication(withBundleIdentifier"), file.lastPathComponent)
        }
    }
}

final class EmacsForwarderTests: XCTestCase {
    struct OpenFailed: Error {}

    let app = URL(fileURLWithPath: "/Applications/Zettel Emacs.app")

    func forwarder(exists: Bool, failure: Error?, opened: @escaping (URL) -> Void, log: RecordingLogger) -> EmacsForwarder {
        EmacsForwarder(app: app, exists: { _ in exists }, open: { url, done in opened(url); done(failure) }, log: log)
    }

    func testAnInstalledAppIsOpenedAtItsPinnedPath() {
        // Arrange
        let log = RecordingLogger()
        var opened: [URL] = []
        let forwarder = forwarder(exists: true, failure: nil, opened: { opened.append($0) }, log: log)

        // Act
        forwarder.bringForward(because: "a banner was clicked")

        // Assert
        XCTAssertEqual(opened, [app])
        let record = log.first(.debug, "brought Emacs forward")
        XCTAssertEqual(record?.context["app"], "/Applications/Zettel Emacs.app")
        XCTAssertEqual(record?.context["reason"], "a banner was clicked")
    }

    func testAMissingAppOpensNothingAndLogsAnError() {
        // Arrange
        let log = RecordingLogger()
        var opened: [URL] = []
        let forwarder = forwarder(exists: false, failure: nil, opened: { opened.append($0) }, log: log)

        // Act
        forwarder.bringForward(because: "Zettel was opened by hand")

        // Assert
        XCTAssertEqual(opened, [])
        let record = log.first(.error, "the pinned Emacs app is not installed; nothing was brought forward")
        XCTAssertEqual(record?.context["app"], "/Applications/Zettel Emacs.app")
        XCTAssertEqual(record?.context["reason"], "Zettel was opened by hand")
        XCTAssertEqual(log.records.count, 1)
    }

    func testAFailedOpenLogsItsCause() {
        // Arrange
        let log = RecordingLogger()
        let forwarder = forwarder(exists: true, failure: OpenFailed(), opened: { _ in }, log: log)

        // Act
        forwarder.bringForward(because: "a banner was clicked")

        // Assert
        let record = log.first(.error, "bringing Emacs forward failed")
        XCTAssertEqual(record?.context["app"], "/Applications/Zettel Emacs.app")
        XCTAssertEqual(record?.context["cause"], "OpenFailed()")
        XCTAssertNil(log.first(.debug, "brought Emacs forward"))
    }
}
