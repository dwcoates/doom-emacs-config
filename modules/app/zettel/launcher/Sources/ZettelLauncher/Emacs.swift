import Foundation

/// The Info.plist key under which bin/build-launcher.sh bakes the path of the
/// Emacs app Zettel's installer pins (requirements.json, the `emacs`
/// entry's install.source.darwin.app) into Zettel.app.
public let emacsApplicationKey = "ZettelEmacsApplication"

public struct EmacsApplicationError: Error, Equatable, CustomStringConvertible {
    public let description: String
}

/// The Emacs app the launcher brings forward, read from the bundle's
/// Info.plist (`emacsApplicationKey`).
///
/// NEVER RESOLVED BY BUNDLE ID: every Emacs build is `org.gnu.Emacs`, and
/// LaunchServices answered a build without xwidgets
/// (Emacs-30.2-noxwidgets.app) among a machine's eleven, so each banner click
/// launched that Emacs, which loaded Zettel and could not host its gui
/// (2026-12-15, elisp.frontend.editor-cannot-host-gui). The pinned path names
/// the one app Zettel runs in, and opening it activates that app when it
/// already runs.
public func emacsApplication(info: [String: Any]?) throws -> URL {
    guard let path = info?[emacsApplicationKey] as? String, !path.isEmpty else {
        throw EmacsApplicationError(description: "the bundle names no Emacs app under \(emacsApplicationKey); bin/build-launcher.sh writes it")
    }
    guard path.hasPrefix("/") else {
        throw EmacsApplicationError(description: "the bundle's Emacs app \(path) is not an absolute path")
    }
    return URL(fileURLWithPath: path, isDirectory: true)
}

/// The bundle's key for the launchd agent this install runs the launcher as,
/// which bin/build-launcher.sh writes: another install on the same machine runs
/// its own under another label.
public let launchAgentKey = "ZettelLaunchAgent"

/// The launchd agent the bundle's INFO names. A bundle without one was not
/// built by build-launcher.sh.
public func launchAgent(info: [String: Any]?) throws -> String {
    guard let label = info?[launchAgentKey] as? String, !label.isEmpty else {
        throw EmacsApplicationError(description: "the bundle names no launchd agent under \(launchAgentKey); bin/build-launcher.sh writes it")
    }
    return label
}

/// Brings the pinned Emacs app forward: opens it, which activates it when it
/// runs and starts it when it does not. An app missing from its path is an
/// ERROR and brings nothing forward; no other Emacs ever stands in for it.
public final class EmacsForwarder: @unchecked Sendable {
    public typealias Open = (URL, @escaping @Sendable (Error?) -> Void) -> Void

    let app: URL
    let exists: (URL) -> Bool
    let open: Open
    let log: Logger

    public init(app: URL, exists: @escaping (URL) -> Bool, open: @escaping Open, log: Logger) {
        self.app = app
        self.exists = exists
        self.open = open
        self.log = log
    }

    public func bringForward(because reason: String) {
        guard exists(app) else {
            log.error("launcher.app", "the pinned Emacs app is not installed; nothing was brought forward",
                      ["reason": reason, "app": app.path])
            return
        }
        open(app) { [log, app] error in
            if let error {
                log.error("launcher.app", "bringing Emacs forward failed", ["reason": reason, "app": app.path, "cause": "\(error)"])
            } else {
                log.debug("launcher.app", "brought Emacs forward", ["reason": reason, "app": app.path])
            }
        }
    }
}
