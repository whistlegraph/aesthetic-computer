import Foundation

@main struct RuntimeChecks {
    static func main() throws {
        let page = URL(string: "https://aesthetic.computer/rax~@jeffrey")!
        let loopback = URL(string: "http://127.0.0.1:18432/\(UUID().uuidString)/")!
        for engine in RuntimeRequest.Engine.allCases {
            for target in [page, loopback] {
                let wrapper = RuntimeRequest(engine: engine, target: target)!
                let decoded = RuntimeRequest(url: wrapper.url)!
                precondition(decoded.engine == engine && decoded.target == target)
                precondition(decoded.benchmark == (target == loopback))
                precondition(RuntimeRequest(url: URL(string: wrapper.url.absoluteString + "&page=https://aesthetic.computer/")!) == nil)
                for small in [true, false] {
                    for fast in [true, false] {
                        let candidate = RuntimeRequest(engine: engine, target: target, test60Hz: fast, windowed: small)
                        if (small && target != loopback) || (fast && (!engine.blink || target != loopback)) {
                            precondition(candidate == nil)
                        } else {
                            let parsed = RuntimeRequest(url: candidate!.url)!
                            precondition(parsed.test60Hz == fast && parsed.windowed == small)
                            if fast { precondition(parsed.profile != wrapper.profile && parsed.profile.hasSuffix("-60-test")) }
                        }
                    }
                }
            }
        }
        for invalid in ["file:///tmp/run", "https://aesthetic.computer.invalid/", "https://user@aesthetic.computer/",
                        "https://aesthetic.computer/?code=private", "https://aesthetic.computer/rax#fragment",
                        "http://aesthetic.computer/", "https://aesthetic.computer:8080/", "http://localhost:9090/",
                        "http://127.0.0.1:12345/anything/", "http://127.0.0.1:80/\(UUID().uuidString)/",
                        loopback.absoluteString + "extra", "javascript:alert(1)"] {
            precondition(RuntimeRequest(engine: .chrome, target: URL(string: invalid)!) == nil)
        }
        for invalid in ["acruntime://unknown?page=https://aesthetic.computer/",
                        "acruntime://chrome/run?page=https://aesthetic.computer/",
                        "acruntime://chrome?argument=--user-data-dir",
                        "other://firefox?page=https://aesthetic.computer/"] {
            precondition(RuntimeRequest(url: URL(string: invalid)!) == nil)
        }
        let phase = BowlResult.Phase(fps: 60, ms: 10000, p95: 18, worst: 19, work95: 6,
                                     frames: 600, draws: 600, late: 0, stalls: 0, skipped: 0)
        let middle = BowlResult.Phase(fps: 60, ms: 20000, p95: 18, worst: 19, work95: 6,
                                      frames: 1200, draws: 1200, late: 0, stalls: 0, skipped: 0)
        let total = BowlResult.Phase(fps: 60, ms: 40000, p95: 18, worst: 19, work95: 6,
                                     frames: 2400, draws: 2400, late: 0, stalls: 0, skipped: 0)
        func sample(stereo: Bool = false, width: Int = 1408, scale: Double = 0.6,
                    impact: BowlResult.Phase? = nil) -> BowlResult {
            BowlResult(renderer: "webgpu", engineVersion: nil, width: width, height: 881, density: 1,
                       scale: scale, stereo: stereo, foreground: true, total: total, approach: phase, impact: impact ?? middle, pool: phase)
        }
        precondition(sample().valid)
        precondition(!sample(stereo: true).valid)
        precondition(!sample(width: 704).valid)
        precondition(!sample(scale: 0.5).valid)
        precondition(!sample(impact: phase).valid)
        let decoded = try JSONDecoder().decode(BowlResult.self, from: JSONEncoder().encode(sample()))
        precondition(decoded.valid)
        print("AC runtime URLs and bowl result checks passed")
    }
}
