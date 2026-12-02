// The Wi-Fi helper's command line, apart from main.swift so it is tested
// (test-args.swift, bin/test-wifi-helper.sh).

// Invocation is one verb and its flags.
struct Invocation: Equatable {
    let verb: String
    let out: String
    // name is the hotspot verb's hotspot or the join verb's known network;
    // nil for every other verb.
    let name: String?
    // from is the network the daemon read the interface on when it chose the
    // join, which the join may leave (joinGuard, hotspot.swift); nil when it
    // read the interface on none. Only hotspot and join take it.
    var from: String? = nil
}

// parseArgs reads ARGS (the arguments after the program): `scan --out FILE`,
// `authorize --out FILE`, `hotspot --name NAME [--from NETWORK] --out FILE`,
// or `join --name NAME [--from NETWORK] --out FILE`, the flags in any order.
// Anything else is nil: an unknown verb or flag, a flag given twice or
// without its value, a hotspot or join without a name, or another verb with
// a name or a from.
func parseArgs(_ args: [String]) -> Invocation? {
    guard let verb = args.first, ["scan", "authorize", "hotspot", "join"].contains(verb), args.count % 2 == 1 else { return nil }
    var flags: [String: String] = [:]
    for i in stride(from: 1, to: args.count, by: 2) {
        let flag = args[i]
        guard ["--out", "--name", "--from"].contains(flag), flags[flag] == nil, !args[i + 1].isEmpty else { return nil }
        flags[flag] = args[i + 1]
    }
    let joins = verb == "hotspot" || verb == "join"
    guard let out = flags["--out"], joins == (flags["--name"] != nil), joins || flags["--from"] == nil else { return nil }
    return Invocation(verb: verb, out: out, name: flags["--name"], from: flags["--from"])
}
