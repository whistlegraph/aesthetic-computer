import Foundation

// A renderer receives a public AC address, or the one-time loopback URL
// of the bundled benchmark. No profile, executable, flags or scripts come
// from the address.
struct RuntimeRequest {
    enum Engine: String, CaseIterable {
        case chrome, canary, firefox, nightly, chromium, webkitBuild

        var identifier: String {
            switch self {
            case .chrome: return "com.google.Chrome"
            case .canary: return "com.google.Chrome.canary"
            case .firefox: return "org.mozilla.firefox"
            case .nightly: return "org.mozilla.nightly"
            case .chromium: return "computer.aesthetic.runtime.chromium"
            case .webkitBuild: return "computer.aesthetic.runtime.webkit"
            }
        }
        var label: String {
            switch self {
            case .chrome: return "Chrome"
            case .canary: return "Chrome Canary"
            case .firefox: return "Gecko (Firefox)"
            case .nightly: return "Gecko Nightly"
            case .chromium: return "Chromium (CEF)"
            case .webkitBuild: return "WebKit Nightly"
            }
        }
        var bundledApp: String? {
            switch self {
            case .chromium: return "ACChromium.app"
            case .webkitBuild: return "ACWebKit.app"
            default: return nil
            }
        }
        var gecko: Bool { self == .firefox || self == .nightly }
        var blink: Bool { self == .chrome || self == .canary || self == .chromium }
    }

    let engine: Engine
    let target: URL
    let benchmark: Bool
    let test60Hz: Bool
    let windowed: Bool
    var profile: String { engine.rawValue + (test60Hz ? "-60-test" : benchmark ? "-test" : "") }

    init?(engine: Engine, target: URL, test60Hz: Bool = false, windowed: Bool = false) {
        guard target.user == nil, target.password == nil,
              target.query == nil, target.fragment == nil,
              target.absoluteString.count <= 8192 else { return nil }
        if target.scheme == "https" {
            guard target.host == "aesthetic.computer", target.port == nil || target.port == 443,
                  target.absoluteString.hasPrefix("https://aesthetic.computer/") else { return nil }
            benchmark = false
        } else {
            guard target.scheme == "http", target.host == "127.0.0.1",
                  let port = target.port, (1024...65535).contains(port),
                  let uuid = UUID(uuidString: target.lastPathComponent),
                  target.absoluteString == "http://127.0.0.1:\(port)/\(uuid.uuidString)/" else { return nil }
            benchmark = true
        }
        guard !test60Hz || (benchmark && engine.blink), !windowed || benchmark else { return nil }
        self.engine = engine
        self.target = target
        self.test60Hz = test60Hz
        self.windowed = windowed
    }

    var url: URL {
        var parts = URLComponents()
        parts.scheme = "acruntime"
        parts.host = engine.rawValue.lowercased()
        parts.queryItems = [URLQueryItem(name: "page", value: target.absoluteString)]
        if test60Hz { parts.queryItems?.append(URLQueryItem(name: "testHz", value: "60")) }
        if windowed { parts.queryItems?.append(URLQueryItem(name: "window", value: "small")) }
        return parts.url!
    }

    init?(url: URL) {
        guard url.scheme == "acruntime", let host = url.host, let engine = Engine.allCases.first(where: { $0.rawValue.lowercased() == host }),
              let parts = URLComponents(url: url, resolvingAgainstBaseURL: false),
              parts.path.isEmpty, parts.fragment == nil, parts.port == nil, parts.user == nil, parts.password == nil,
              let items = parts.queryItems, (1...3).contains(items.count), items[0].name == "page",
              let address = items[0].value, let target = URL(string: address) else { return nil }
        let fast = items.contains(URLQueryItem(name: "testHz", value: "60"))
        let small = items.contains(URLQueryItem(name: "window", value: "small"))
        guard items.count == 1 + (fast ? 1 : 0) + (small ? 1 : 0) else { return nil }
        self.init(engine: engine, target: target, test60Hz: fast, windowed: small)
    }
}
