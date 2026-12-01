// The Wi-Fi helper's hotspot join, apart from main.swift so its decisions are
// tested (test-hotspot.swift, bin/test-wifi-helper.sh) against fakes of the
// two things it drives: sharingd's Instant Hotspot (HotspotPhones) and the
// Wi-Fi radio (HotspotRadio). sharing.swift is the real pair.
//
// THE PHONE IS ASKED, AND MACOS JOINS (owner rulings, 2026-11-26 and
// 2026-12-01). An idle iPhone stops broadcasting its hotspot, so sharingd
// asks the phone over Bluetooth to start it (as the Wi-Fi menu's Instant
// Hotspot does), which it did with the lid closed and the screen off. macOS
// then joins the hotspot itself, through its own saved profile; the helper
// never joins a network, so it never rewrites that profile. The helper waits
// for macOS's join, heard as the Wi-Fi interface's network changing.
// Measured on this host: the ask took 1.1-1.6s in five tries (2026-11-26
// 13:04-13:07, lid closed); macOS joined 2.0s after the phone started its
// hotspot (2026-11-26 14:20:42.8-14:20:44.8), and had already joined when
// the ask answered after 1.6s (2026-12-01 12:15:22).

import Foundation

// A phone sharingd heard that offers Instant Hotspot.
struct HotspotPhone {
    let name: String
    // handle is sharingd's own device object, handed back to enable.
    let handle: AnyObject?
}

// What sharingd answers once the phone's hotspot is on: the network macOS
// then joins. Its password is never read: macOS joins with its own.
struct HotspotCredentials: Equatable {
    let ssid: String
    let channel: Int?
}

// HotspotPhones is sharingd's Instant Hotspot: the phones it hears, and an ask
// that one start its hotspot. Each call is bounded by WITHIN and answers
// .failure(why) when it cannot.
protocol HotspotPhones {
    func phones(within: TimeInterval) -> Result<[HotspotPhone], HotspotFailure>
    func enable(_ phone: HotspotPhone, within: TimeInterval) -> Result<HotspotCredentials, HotspotFailure>
}

// HotspotRadio is the Wi-Fi interface: the network it is joined to, and a
// wait, bounded by WITHIN, for macOS to join the network named SSID.
protocol HotspotRadio {
    func current() -> String?
    func awaitJoin(ssid: String, within: TimeInterval) -> Result<Void, HotspotFailure>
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
    var browse_ms: Int?
    var enable_ms: Int?
    // join_wait_ms is how long the helper waited for macOS's join once the
    // phone started its hotspot.
    var join_wait_ms: Int?
}

// HotspotStage is where a hotspot join ended.
enum HotspotStage: String {
    // joined: macOS joined the hotspot's network once the phone started it.
    case joined
    // browse_failed: sharingd could not be asked which phones it hears.
    case browseFailed = "browse_failed"
    // no_phone: sharingd heard no phone of the hotspot's name.
    case noPhone = "no_phone"
    // enable_failed: the phone did not start its hotspot.
    case enableFailed = "enable_failed"
    // not_joined: the phone started its hotspot, and macOS did not join it.
    case notJoined = "not_joined"
}

// HotspotBounds bound each step: two to three times its measured time (the
// header's measurements), the browse twice the 3.0s sharingd took to hear a
// phone that had just come back in range (2026-11-26 13:01:03-13:01:06), and
// the wait for macOS's join 2.5 times the 2.0s it took.
struct HotspotBounds {
    var browse: TimeInterval = 6
    var enable: TimeInterval = 4
    var joinWait: TimeInterval = 5
}

// sameHotspotName matches two names as macOS writes them: an iPhone names its
// hotspot with a curly apostrophe the configured name may spell straight
// (the daemon's sameNetwork).
func sameHotspotName(_ a: String, _ b: String) -> Bool {
    func plain(_ s: String) -> String { s.replacingOccurrences(of: "\u{2019}", with: "'") }
    return !a.isEmpty && plain(a) == plain(b)
}

// joinHotspot asks the phone named NAME to start its hotspot, then waits for
// macOS to join the network sharingd names. Each step's duration is measured
// on ELAPSED, which answers the milliseconds since its own call.
func joinHotspot(named name: String, phones: HotspotPhones, radio: HotspotRadio,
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
        let wait = elapsed()
        let joined = radio.awaitJoin(ssid: credentials.ssid, within: bounds.joinWait)
        answer.join_wait_ms = wait()
        if case .failure(let why) = joined {
            answer.error = why.detail
            return answer.at(.notJoined)
        }
        return answer.at(.joined)
    }
}

extension HotspotAnswer {
    // at answers this answer ended at STAGE.
    func at(_ stage: HotspotStage) -> HotspotAnswer {
        HotspotAnswer(stage: stage.rawValue, network: network, error: error, phones_heard: phones_heard,
                      browse_ms: browse_ms, enable_ms: enable_ms, join_wait_ms: join_wait_ms)
    }
}

// awaitNetwork waits, bounded by WITHIN, until CURRENT names SSID: it reads
// CURRENT once, then again each time CHANGED is signalled (the interface's
// network changed), so a join is heard as an event and never polled. The
// caller starts the events CHANGED stands for BEFORE this first read, so a
// join between the two is never missed.
func awaitNetwork(_ ssid: String, current: () -> String?, changed: DispatchSemaphore,
                  within: TimeInterval) -> Result<Void, HotspotFailure> {
    let deadline = DispatchTime.now() + within
    while !(current().map { sameHotspotName($0, ssid) } ?? false) {
        if changed.wait(timeout: deadline) == .timedOut {
            return .failure(HotspotFailure(detail: "macOS did not join \(ssid) within \(within)s of the phone starting its hotspot"))
        }
    }
    return .success(())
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
    return .success(HotspotCredentials(ssid: ssid, channel: (info.value(forKey: "channel") as? NSNumber)?.intValue))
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
