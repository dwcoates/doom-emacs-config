// WebRetention -- the standalone WKWebView program that measures what each
// unloaded workspace page leaves behind in the host's web content process.
//
// It loads the real webhost from the retention server (serve.ts), keeps one
// RESIDENT page loaded and shown as the user's own page is, and then loads
// and unloads the other pages round after round exactly as Emacs drives the
// host: `ensure` loads a page's iframe, `show` shows it, and `remove` drops
// it (webapp/src/host/host.ts `removeFrame`). After every SAMPLE_EVERY rounds
// it collects the JavaScript garbage, lets the process settle, and writes one
// JSON line to stdout: the loads so far and `footprint -j`'s report of its
// own web content process. fit.ts fits a line per category through them.
//
// It runs its own WKWebView, so its own web content process, and never
// touches Emacs or Emacs's web process. Its window is ordered front without
// activating, so the page paints (an occluded window paints nothing) and the
// keyboard focus stays where it was.
//
// Usage: WebRetention <config.json>, where the config is serve.ts's
// RetentionPlan (host url, resident page, cycled pages, rounds and bounds).

import AppKit
import Foundation
import WebKit

struct Page: Decodable { let id: String; let url: String }

struct Plan: Decodable {
  let hostUrl: String
  let resident: Page
  let cycled: [Page]
  let rounds: Int
  let sampleEvery: Int
  /// Seconds a cycled page stays shown before it is removed.
  let dwellSeconds: Double
  /// Seconds after a collection before the footprint is read.
  let settleSeconds: Double
  /// The bound on one page's load-to-drawn, MEASURED by the caller (run.sh).
  let drawnBoundSeconds: Double
}

func fail(_ message: String) -> Never {
  FileHandle.standardError.write("WebRetention: \(message)\n".data(using: .utf8)!)
  exit(1)
}

func emit(_ object: [String: Any]) {
  let data = try! JSONSerialization.data(withJSONObject: object, options: [.sortedKeys])
  FileHandle.standardOutput.write(data)
  FileHandle.standardOutput.write("\n".data(using: .utf8)!)
}

@MainActor
final class Driver: NSObject, WKNavigationDelegate {
  let plan: Plan
  let web: WKWebView
  let window: NSWindow
  var loads = 0
  /// The slowest load-to-drawn so far, in seconds, stated with each sample.
  var drawnMaxSeconds = 0.0

  init(plan: Plan) {
    self.plan = plan
    let config = WKWebViewConfiguration()
    web = WKWebView(frame: NSRect(x: 0, y: 0, width: 1100, height: 900), configuration: config)
    window = NSWindow(contentRect: NSRect(x: 40, y: 40, width: 1100, height: 900),
                      styleMask: [.titled], backing: .buffered, defer: false)
    super.init()
    window.title = "agent-repl page retention"
    window.contentView = web
    window.orderFrontRegardless()
  }

  /// Evaluate SCRIPT in the host and answer its string result.
  func eval(_ script: String) async -> String {
    do {
      let value = try await web.evaluateJavaScript(script)
      if let s = value as? String { return s }
      if let n = value as? NSNumber { return n.stringValue }
      return String(describing: value ?? "null")
    } catch {
      fail("the script \(script.prefix(80)) threw: \(error)")
    }
  }

  /// Call the host's METHOD with ARGS (each JSON-encoded), as Emacs does.
  func host(_ method: String, _ args: [Any]) async -> String {
    let encoded = args.map { arg -> String in
      let data = try! JSONSerialization.data(withJSONObject: [arg], options: [])
      let s = String(data: data, encoding: .utf8)!
      return String(s.dropFirst().dropLast())
    }
    return await eval("window.agentReplHost.\(method)(\(encoded.joined(separator: ",")))")
  }

  /// Wait until CHECK answers true, failing loudly after BOUND seconds.
  func await_(_ what: String, bound: Double, _ check: () async -> Bool) async {
    let deadline = Date().addingTimeInterval(bound)
    while Date() < deadline {
      if await check() { return }
      try? await Task.sleep(nanoseconds: 50_000_000)
    }
    fail("\(what) did not happen within its \(bound)s bound")
  }

  func waitDrawn(_ page: Page) async {
    let started = Date()
    defer { drawnMaxSeconds = max(drawnMaxSeconds, Date().timeIntervalSince(started)) }
    await await_("page \(page.id) drawing", bound: plan.drawnBoundSeconds) {
      // The host answers what the page drew, null until it has drawn.
      let answer = await host("drawn", [page.id])
      guard let data = answer.data(using: .utf8),
            let object = try? JSONSerialization.jsonObject(with: data) as? [String: Any] else {
        fail("the host's drawn answer does not parse: \(answer)")
      }
      return !(object["drawn"] is NSNull) && object["drawn"] != nil
    }
  }

  func load(_ page: Page) async {
    _ = await host("ensure", [page.id, page.url])
    loads += 1
  }

  func processId() -> Int32 {
    guard let pid = web.value(forKey: "_webProcessIdentifier") as? Int32, pid > 0 else {
      fail("the web view names no web content process")
    }
    return pid
  }

  /// Collect the JavaScript garbage in every web content process of the pool.
  func collect() {
    // The collection hook lives only on the process pool. `processPool` is
    // deprecated because creating SEVERAL pools no longer does anything; this
    // reads the one pool every view shares, by key, which the deprecation
    // does not concern.
    guard let pool = web.configuration.value(forKey: "processPool") as? NSObject else {
      fail("the web view's configuration names no process pool")
    }
    let selector = NSSelectorFromString("_garbageCollectJavaScriptObjectsForTesting")
    guard pool.responds(to: selector) else { fail("the process pool cannot collect garbage") }
    pool.perform(selector)
  }

  func sample(round: Int) async {
    collect()
    try? await Task.sleep(nanoseconds: UInt64(plan.settleSeconds * 1e9))
    let pid = processId()
    let out = FileManager.default.temporaryDirectory
      .appendingPathComponent("web-retention-\(getpid())-\(round).json")
    let task = Process()
    task.executableURL = URL(fileURLWithPath: "/usr/bin/footprint")
    task.arguments = ["-p", String(pid), "-j", out.path]
    task.standardOutput = FileHandle.nullDevice
    do { try task.run() } catch { fail("footprint did not start: \(error)") }
    task.waitUntilExit()
    if task.terminationStatus != 0 { fail("footprint -p \(pid) exited \(task.terminationStatus)") }
    guard let data = try? Data(contentsOf: out),
          let report = try? JSONSerialization.jsonObject(with: data) else {
      fail("footprint wrote no report to \(out.path)")
    }
    try? FileManager.default.removeItem(at: out)
    emit(["round": round, "loads": loads, "pid": Int(pid), "drawnMaxSeconds": drawnMaxSeconds, "report": report])
  }

  func run() async {
    guard let url = URL(string: plan.hostUrl) else { fail("the host url \(plan.hostUrl) does not parse") }
    web.load(URLRequest(url: url))
    let hostStarted = Date()
    await await_("the host starting", bound: plan.drawnBoundSeconds) {
      await eval("typeof window.agentReplHost") == "object"
    }
    FileHandle.standardError.write(
      "WebRetention: the host started in \(String(format: "%.2f", Date().timeIntervalSince(hostStarted)))s\n".data(using: .utf8)!)
    await load(plan.resident)
    _ = await host("show", [plan.resident.id])
    await waitDrawn(plan.resident)
    await sample(round: 0)
    for round in 1...plan.rounds {
      let page = plan.cycled[(round - 1) % plan.cycled.count]
      await load(page)
      _ = await host("show", [page.id])
      await waitDrawn(page)
      try? await Task.sleep(nanoseconds: UInt64(plan.dwellSeconds * 1e9))
      _ = await host("show", [plan.resident.id])
      _ = await host("remove", [page.id])
      if round % plan.sampleEvery == 0 { await sample(round: round) }
    }
    exit(0)
  }
}

guard CommandLine.arguments.count == 2 else { fail("usage: WebRetention <plan.json>") }
guard let planData = FileManager.default.contents(atPath: CommandLine.arguments[1]) else {
  fail("no plan at \(CommandLine.arguments[1])")
}
let plan: Plan
do { plan = try JSONDecoder().decode(Plan.self, from: planData) } catch { fail("the plan does not parse: \(error)") }

let app = NSApplication.shared
app.setActivationPolicy(.accessory)
let driver = MainActor.assumeIsolated { Driver(plan: plan) }
Task { @MainActor in await driver.run() }
app.run()
