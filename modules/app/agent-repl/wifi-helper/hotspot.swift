// The Wi-Fi helper's hotspot join, apart from main.swift so its decisions are
// tested (test-hotspot.swift, bin/test-wifi-helper.sh) against fakes of the
// two things it drives: sharingd's Instant Hotspot (HotspotPhones) and the
// Wi-Fi radio (HotspotRadio). sharing.swift is the real pair.
//
// THE PHONE IS ASKED FIRST, THEN JOINED (owner ruling, 2026-11-26). An idle
// iPhone stops broadcasting its hotspot, so a join by name alone found
// nothing ("Could not find network"), and the password the Mac had saved for
// it in 2023 no longer joined (-3900 tmpErr). sharingd asks the phone over
// Bluetooth to start the hotspot, which it did with the lid closed and the
// screen off, and answers the hotspot's network name and current password;
// the radio then joins that network with that password. Measured 2026-11-26
// 13:04-13:07 on this host, lid closed: the ask took 1.1-1.6s in five tries,
// the scan for the name 4.1-4.2s, and a join with the password 9.0s.
//
// THE JOIN VERB JOINS A KNOWN NETWORK (owner ruling, 2026-12-02): a network
// in macOS's preferred list, with the credentials macOS holds for it
// (joinKnown). The daemon asks for it once a known network has been in sight
// for over 30 seconds while the Mac is on the hotspot or on nothing.
//
// NEITHER JOIN TAKES A NETWORK FROM UNDER ANOTHER (owner ruling, 2026-12-02;
// joinGuard): each names the network the daemon read the interface on when it
// chose the join (`--from`, or none), and associates only while the
// interface is still on that network or on none. The hotspot join checks
// right after the phone's wake and right before its associate; the known
// join before its scan and right before its associate. A known network macOS
// joined during the 2-8s of wake and scan (2026-12-02: it stayed on the
// hotspot with 282 Burger Guest saved and in range) is therefore never
// dropped by the hotspot's associate: IMPOSSIBLE for a join macOS finished
// before the last check. One macOS finishes in the microseconds between that
// check and CoreWLAN's associate is only UNLIKELY; the daemon's switch
// (supersede.go) leaves the hotspot for it once it has been in sight 30s.

import Foundation

// A phone sharingd heard that offers Instant Hotspot.
struct HotspotPhone {
    let name: String
    // handle is sharingd's own device object, handed back to enable.
    let handle: AnyObject?
}

// What sharingd answers once the phone's hotspot is on.
struct HotspotCredentials {
    let ssid: String
    let password: String?
    let channel: Int?
}

// HotspotPhones is sharingd's Instant Hotspot: the phones it hears, and an ask
// that one start its hotspot. Each call is bounded by WITHIN and answers
// .failure(why) when it cannot.
protocol HotspotPhones {
    func phones(within: TimeInterval) -> Result<[HotspotPhone], HotspotFailure>
    func enable(_ phone: HotspotPhone, within: TimeInterval) -> Result<HotspotCredentials, HotspotFailure>
}

// HotspotRadio is the Wi-Fi interface: the network it is joined to, a scan
// for one network by name, and a join of the network it found.
protocol HotspotRadio {
    func current() -> String?
    func find(ssid: String, within: TimeInterval) -> Result<AnyObject, HotspotFailure>
    func join(_ network: AnyObject, password: String?, within: TimeInterval) -> Result<Void, HotspotFailure>
    // joinSaved joins the network SSID macOS already holds credentials for,
    // those credentials supplied by macOS itself.
    func joinSaved(ssid: String, within: TimeInterval) -> Result<Void, HotspotFailure>
}

struct HotspotFailure: Error, Equatable {
    let detail: String
}

// HotspotAnswer is the hotspot verb's say, which the daemon reads
// (darwinhost.go's hotspotAnswer): the stage it ended at, the network it
// joined or tried, the failure's detail, and each step's duration.
struct HotspotAnswer: Encodable, Equatable {
    // stage is one of HotspotStage's names.
    let stage: String
    var network: String?
    var error: String?
    // phones_heard names every phone sharingd heard, when none matched.
    var phones_heard: [String]?
    // joined_by is "macos" when macOS's own auto-join took the network
    // before the helper's join; nil when the helper joined it, or nothing did.
    var joined_by: String?
    // current is the network the interface was on when joinGuard refused the
    // join (on_other_network); nil otherwise.
    var current: String?
    var browse_ms: Int?
    var enable_ms: Int?
    var scan_ms: Int?
    var join_ms: Int?
}

// HotspotStage is where a hotspot join ended.
enum HotspotStage: String {
    // joined: the hotspot's network was joined.
    case joined
    // browse_failed: sharingd could not be asked which phones it hears.
    case browseFailed = "browse_failed"
    // no_phone: sharingd heard no phone of the hotspot's name.
    case noPhone = "no_phone"
    // enable_failed: the phone did not start its hotspot.
    case enableFailed = "enable_failed"
    // not_visible: the radio did not see the hotspot's network once it was on.
    case notVisible = "not_visible"
    // join_failed: the radio did not join it.
    case joinFailed = "join_failed"
    // on_other_network: the interface was on a network the daemon did not
    // read it on, so nothing was joined (joinGuard).
    case onOtherNetwork = "on_other_network"
}

// HotspotBounds bound each step: two to three times its measured time (the
// header's measurements), the browse twice the 3.0s sharingd took to hear a
// phone that had just come back in range (2026-11-26 13:01:03-13:01:06).
// knownJoin bounds the known join (a scan and a join in one): 2.5 times the
// 14.1s a scan and a join take at worst, the 4.2s scan plus the 9.9s airportd
// took to join a saved network with the credentials it holds (five auto-joins,
// 2026-12-02 13:56-15:38 on this host: 0.57s to 9.9s). The measurement is of
// the parts: no known join has been measured whole, since the first one
// failed (joinKnown).
struct HotspotBounds {
    var browse: TimeInterval = 6
    var enable: TimeInterval = 4
    var scan: TimeInterval = 9
    var join: TimeInterval = 20
    var knownJoin: TimeInterval = 35
}

// sameHotspotName matches two names as macOS writes them: an iPhone names its
// hotspot with a curly apostrophe the configured name may spell straight
// (the daemon's sameNetwork).
func sameHotspotName(_ a: String, _ b: String) -> Bool {
    func plain(_ s: String) -> String { s.replacingOccurrences(of: "\u{2019}", with: "'") }
    return !a.isEmpty && plain(a) == plain(b)
}

// joinHotspot asks the phone named NAME to start its hotspot, then joins the
// network it names with the password it gives, unless the interface is on a
// network other than FROM (joinGuard). Each step's duration is measured on
// ELAPSED, which answers the milliseconds since its own call.
func joinHotspot(named name: String, from: String? = nil, phones: HotspotPhones, radio: HotspotRadio,
                 bounds: HotspotBounds = HotspotBounds(), elapsed: () -> () -> Int) -> HotspotAnswer {
    let browse = elapsed()
    let heard = phones.phones(within: bounds.browse)
    let browseMs = browse()
    var answer: HotspotAnswer
    switch heard {
    case .failure(let why):
        return HotspotAnswer(stage: HotspotStage.browseFailed.rawValue, error: why.detail, browse_ms: browseMs)
    case .success(let list):
        guard let phone = list.first(where: { sameHotspotName($0.name, name) }) else {
            return HotspotAnswer(stage: HotspotStage.noPhone.rawValue, phones_heard: list.map(\.name), browse_ms: browseMs)
        }
        answer = HotspotAnswer(stage: "", browse_ms: browseMs)
        let enable = elapsed()
        let enabled = phones.enable(phone, within: bounds.enable)
        answer.enable_ms = enable()
        guard case .success(let credentials) = enabled else {
            if case .failure(let why) = enabled { answer.error = why.detail }
            return answer.at(.enableFailed)
        }
        answer.network = credentials.ssid
        // MACOS'S OWN AUTO-JOIN MAY TAKE THE HOTSPOT FIRST: the hotspot is a
        // saved network, and macOS joined it 2.1s after the phone started it
        // (2026-11-26 14:20:42.8-14:20:44.8), before this scan would have
        // ended. A second join of the network already joined is never made,
        // and THE GUARD RIGHT AFTER THE WAKE keeps any other network macOS
        // joined while the phone woke (joinGuard).
        if let stop = joinGuard(credentials.ssid, from: from, radio, &answer) {
            return stop
        }
        let scan = elapsed()
        let found = radio.find(ssid: credentials.ssid, within: bounds.scan)
        answer.scan_ms = scan()
        guard case .success(let network) = found else {
            if case .failure(let why) = found { answer.error = why.detail }
            return answer.at(.notVisible)
        }
        // THE GUARD RIGHT BEFORE THE ASSOCIATE: a network macOS joined during
        // the scan is kept.
        if let stop = joinGuard(credentials.ssid, from: from, radio, &answer) {
            return stop
        }
        return associate(network, password: credentials.password, radio: radio, within: bounds.join, answer: answer, elapsed: elapsed)
    }
}

// joinKnown joins the known network SSID with the credentials macOS holds for
// it, unless the interface is on a network other than FROM (joinGuard): the
// guard, then HotspotRadio.joinSaved, which scans and joins in one step.
//
// THE ASSOCIATE OF A SCANNED CWNetwork WITH NO PASSWORD IS NOT USED: it failed
// with tmpErr after 843ms on a secured known network, having already dropped
// the hotspot (2026-12-02 17:46:14, the first live known join), because
// CoreWLAN's associate takes no credentials from the keychain. joinSaved goes
// through macOS's own join, which does.
func joinKnown(_ ssid: String, from: String?, radio: HotspotRadio,
               bounds: HotspotBounds = HotspotBounds(), elapsed: () -> () -> Int) -> HotspotAnswer {
    var answer = HotspotAnswer(stage: "", network: ssid)
    // THE GUARD RIGHT BEFORE THE JOIN: a network macOS joined meanwhile is kept.
    if let stop = joinGuard(ssid, from: from, radio, &answer) {
        return stop
    }
    let join = elapsed()
    let joined = radio.joinSaved(ssid: ssid, within: bounds.knownJoin)
    answer.join_ms = join()
    if case .failure(let why) = joined {
        answer.error = why.detail
        return answer.at(.joinFailed)
    }
    return answer.at(.joined)
}

// associate is either join's last step: RADIO joins NETWORK (find's answer)
// with PASSWORD within WITHIN, ANSWER gaining the step's time and, when it
// fails, why.
func associate(_ network: AnyObject, password: String?, radio: HotspotRadio, within: TimeInterval,
               answer: HotspotAnswer, elapsed: () -> () -> Int) -> HotspotAnswer {
    var answer = answer
    let join = elapsed()
    let joined = radio.join(network, password: password, within: within)
    answer.join_ms = join()
    if case .failure(let why) = joined {
        answer.error = why.detail
        return answer.at(.joinFailed)
    }
    return answer.at(.joined)
}

// joinGuard is THE ONE check each join makes before it may associate with
// SSID: the answer that ends the join, or nil when it may go on. The
// interface already on SSID answers joined by macOS: a second join of the
// network joined is never made. The interface on any network other than FROM
// (the network the daemon read it on when it chose the join; nil, none)
// answers on_other_network naming that network, and nothing is joined. On no
// network, it may go on: no join is dropped.
func joinGuard(_ ssid: String, from: String?, _ radio: HotspotRadio, _ answer: inout HotspotAnswer) -> HotspotAnswer? {
    guard let on = radio.current() else { return nil }
    if sameHotspotName(on, ssid) {
        answer.joined_by = "macos"
        return answer.at(.joined)
    }
    if let from, sameHotspotName(on, from) {
        return nil
    }
    answer.current = on
    return answer.at(.onOtherNetwork)
}

extension HotspotAnswer {
    // at answers this answer ended at STAGE.
    func at(_ stage: HotspotStage) -> HotspotAnswer {
        HotspotAnswer(stage: stage.rawValue, network: network, error: error, phones_heard: phones_heard,
                      joined_by: joined_by, current: current, browse_ms: browse_ms, enable_ms: enable_ms, scan_ms: scan_ms, join_ms: join_ms)
    }
}

// hotspotCredentials reads sharingd's enable answer: the hotspot's info, or why not.
func hotspotCredentials(info: AnyObject?, error: AnyObject?) -> Result<HotspotCredentials, HotspotFailure> {
    guard let info = info as? NSObject else {
        let why = (error as? NSError)?.localizedDescription ?? error.map { "\($0)" } ?? "no hotspot and no error"
        return .failure(HotspotFailure(detail: "the phone did not start its hotspot: \(why)"))
    }
    guard let ssid = info.value(forKey: "name") as? String, !ssid.isEmpty else {
        return .failure(HotspotFailure(detail: "sharingd's hotspot info names no network: \(info)"))
    }
    return .success(HotspotCredentials(ssid: ssid, password: info.value(forKey: "password") as? String,
                                       channel: (info.value(forKey: "channel") as? NSNumber)?.intValue))
}

// awaiting starts work through START, handing it the one callback that
// answers it, and waits for that answer: its result, or .failure naming WHAT
// and the bound when none came within WITHIN. A late answer is dropped: the
// helper exits once it answers, ending the work with it.
func awaiting<T>(_ what: String, within: TimeInterval,
                 _ start: (@escaping (Result<T, HotspotFailure>) -> Void) -> Void) -> Result<T, HotspotFailure> {
    let done = DispatchSemaphore(value: 0)
    let lock = NSLock()
    var result: Result<T, HotspotFailure>?
    start { r in
        lock.lock()
        if result == nil {
            result = r
        }
        lock.unlock()
        done.signal()
    }
    guard done.wait(timeout: .now() + within) == .success else {
        return .failure(HotspotFailure(detail: "\(what) did not answer within \(within)s"))
    }
    lock.lock()
    defer { lock.unlock() }
    return result!
}

// bounded runs WORK off the calling thread and answers its result
// (awaiting).
func bounded<T>(_ what: String, within: TimeInterval, _ work: @escaping () -> Result<T, HotspotFailure>) -> Result<T, HotspotFailure> {
    awaiting(what, within: within) { answer in
        DispatchQueue.global().async { answer(work()) }
    }
}
