import Foundation

/// Where Zettel keeps everything it installs or stores: Swift's one resolver of
/// proto/vocab/home.json's contract, which every other runtime's resolver is
/// asserted against too.
public struct ZettelHome: Equatable {
    /// Names the home directory, overriding the platform's default.
    public static let homeVariable = "ZETTEL_HOME"
    /// Names the state directory, overriding the home's own.
    public static let stateVariable = "ZETTEL_STATE_DIR"

    /// The home itself.
    public let directory: URL
    /// The daemon's state directory.
    public let state: URL

    /// The home of the user whose home directory is `userHome`.
    public init(environment: [String: String], userHome: String) throws {
        if let named = environment[Self.homeVariable], !named.isEmpty {
            directory = try Self.absolute(Self.homeVariable, named)
        } else {
            guard userHome.hasPrefix("/") else {
                throw OptionsError(description: "the user's home directory \"\(userHome)\" is no absolute path to put Zettel's under; set HOME or \(Self.homeVariable)")
            }
            directory = URL(fileURLWithPath: userHome).appendingPathComponent("Library/Application Support/Zettel")
        }
        if let named = environment[Self.stateVariable], !named.isEmpty {
            state = try Self.absolute(Self.stateVariable, named)
        } else {
            state = directory.appendingPathComponent("state")
        }
    }

    /// A path in the home.
    public func path(_ relative: String) -> URL { directory.appendingPathComponent(relative) }

    private static func absolute(_ name: String, _ path: String) throws -> URL {
        guard path.hasPrefix("/") else {
            throw OptionsError(description: "\(name) is \"\(path)\", which is not an absolute path")
        }
        return URL(fileURLWithPath: path)
    }
}
