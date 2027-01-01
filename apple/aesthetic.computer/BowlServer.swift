#if os(macOS)
import Foundation
import Network

// One short-lived loopback listener per measurement. It serves only the
// bundled scene and accepts one numeric result. No AC bridge or login.
struct BowlResult: Codable {
    static func validVersion(_ version: String) -> Bool {
        (1...40).contains(version.count) && version.allSatisfy { $0.isNumber || $0 == "." }
    }
    struct Phase: Codable {
        let fps, ms, p95, worst, work95: Double
        let frames, draws, late, stalls, skipped: Int

        var valid: Bool {
            (1...120_000).contains(ms) && (1...60000).contains(frames) &&
            (0...frames).contains(draws) && skipped == frames - draws &&
            (0...frames).contains(late) && (0...late).contains(stalls) &&
            (0...ms).contains(p95) && (p95...ms).contains(worst) &&
            (0...120000).contains(work95) && abs(fps - Double(draws) * 1000 / ms) < 0.1
        }
    }
    let renderer: String
    let engineVersion: String?
    let width, height, density: Int
    let scale: Double
    let stereo: Bool
    let foreground: Bool
    let total, approach, impact, pool: Phase

    var valid: Bool {
        let phases = [approach, impact, pool]
        return ["webgpu", "webgl2", "canvas2d"].contains(renderer) &&
            width == 1408 && height == 881 && density == 1 && scale == 0.6 && !stereo &&
            (engineVersion.map(Self.validVersion) ?? true) &&
            total.valid && total.ms >= 40000 && phases.allSatisfy(\.valid) &&
            abs(phases.reduce(0) { $0 + $1.ms } - total.ms) < 0.1 &&
            [\Phase.frames, \.draws, \.skipped, \.late, \.stalls].allSatisfy { key in
                phases.reduce(0) { $0 + $1[keyPath: key] } == total[keyPath: key]
            }
    }
}

final class BowlServer {
    private let listener: NWListener
    private let directory: URL
    private let windowed: Bool
    private let prefix = "/" + UUID().uuidString + "/"
    private let queue = DispatchQueue(label: "computer.aesthetic.bowl", qos: .userInitiated)
    private var connections: [ObjectIdentifier: NWConnection] = [:]
    private weak var runtime: NWConnection?
    private var finished = false
    private var report: ((BowlResult?, String?) -> Void)?

    init(directory: URL, windowed: Bool = false) throws {
        self.directory = directory
        self.windowed = windowed
        let options = NWParameters.tcp
        options.requiredLocalEndpoint = .hostPort(host: "127.0.0.1", port: .any)
        listener = try NWListener(using: options)
    }

    private var version: ((String) -> Void)?

    func start(ready: @escaping (URL) -> Void, version: @escaping (String) -> Void,
               report: @escaping (BowlResult?, String?) -> Void) {
        self.version = version
        self.report = report
        listener.stateUpdateHandler = { [weak self] state in
            guard let self, !self.finished else { return }
            switch state {
            case .ready:
                if let port = self.listener.port, let url = URL(string: "http://127.0.0.1:\(port)\(self.prefix)") {
                    DispatchQueue.main.async { ready(url) }
                }
            case .failed(let error): self.finish(nil, error.localizedDescription)
            default: break
            }
        }
        listener.newConnectionHandler = { [weak self] connection in
            guard let self, !self.finished, self.connections.count < 12 else { connection.cancel(); return }
            let id = ObjectIdentifier(connection)
            self.connections[id] = connection
            connection.stateUpdateHandler = { [weak self] state in
                switch state {
                case .cancelled, .failed: self?.connections[id] = nil
                default: break
                }
            }
            connection.start(queue: self.queue)
            self.queue.asyncAfter(deadline: .now() + 15) { [weak self, weak connection] in
                if connection !== self?.runtime { connection?.cancel() }
            }
            self.read(connection, Data())
        }
        listener.start(queue: queue)
    }

    func stop() { queue.async { self.finish(nil, nil) } }

    private func finish(_ result: BowlResult?, _ error: String?) {
        guard !finished else { return }
        finished = true
        listener.cancel()
        for connection in connections.values { connection.cancel() }
        connections.removeAll()
        if let report, result != nil || error != nil {
            DispatchQueue.main.async { report(result, error) }
        }
        report = nil
        version = nil
    }

    private func read(_ connection: NWConnection, _ received: Data) {
        connection.receive(minimumIncompleteLength: 1, maximumLength: 16384) { [weak self] part, _, done, error in
            guard let self, !self.finished, error == nil, let part, !part.isEmpty,
                  part.count + received.count <= 16384 else { connection.cancel(); return }
            let data = received + part
            func more() {
                if done { connection.cancel() } else { self.read(connection, data) }
            }
            guard let split = data.range(of: Data("\r\n\r\n".utf8)) else { more(); return }
            guard let port = self.listener.port, let head = String(data: data[..<split.lowerBound], encoding: .utf8)
            else { connection.cancel(); return }
            let lines = head.components(separatedBy: "\r\n")
            let request = lines[0].split(separator: " ")
            let host = "127.0.0.1:\(port)"
            func header(_ name: String) -> String? {
                let matches = lines.dropFirst().filter { $0.lowercased().hasPrefix(name + ":") }
                guard matches.count == 1, let value = matches.first else { return nil }
                return String(value.dropFirst(name.count + 1)).trimmingCharacters(in: .whitespaces)
            }
            guard request.count == 3, request[1].hasPrefix(self.prefix), header("host") == host,
                  header("transfer-encoding") == nil else { self.reply(connection, 404); return }
            let file = String(request[1].dropFirst(self.prefix.count))
            // One open request ties a test process to its controller without
            // polling during the timing sample. Finish and Stop both close it.
            if request[0] == "GET", file == "lifetime", self.runtime == nil {
                self.runtime = connection
                if let build = header("x-ac-version"), BowlResult.validVersion(build),
                   let version = self.version {
                    DispatchQueue.main.async { version(build) }
                }
                connection.receive(minimumIncompleteLength: 1, maximumLength: 1) { [weak self] _, _, _, _ in
                    self?.finish(nil, "Runtime closed before reporting a result.")
                }
                return
            }
            if request[0] == "GET", ["", "bench.mjs", "bowl-worker.mjs"].contains(file) {
                let url = self.directory.appendingPathComponent(file.isEmpty ? "index.html" : file)
                guard var bytes = try? Data(contentsOf: url, options: .mappedIfSafe) else {
                    self.reply(connection, 404)
                    self.finish(nil, "Missing benchmark resource")
                    return
                }
                if file.isEmpty && self.windowed {
                    let html = String(decoding: bytes, as: UTF8.self).replacingOccurrences(of: "<html ", with: "<html data-windowed ")
                    bytes = Data(html.utf8)
                }
                self.reply(connection, 200, file.isEmpty ? "text/html; charset=utf-8" : "text/javascript", bytes)
                return
            }
            guard request[0] == "POST", file == "result", header("origin") == "http://" + host,
                  header("content-type") == "application/json",
                  let length = Int(header("content-length") ?? ""), (1...8192).contains(length)
            else { self.reply(connection, 404); return }
            let body = data[split.upperBound...]
            if body.count < length { more(); return }
            guard body.count == length else { self.reply(connection, 400); return }
            let decoder = JSONDecoder()
            if let result = try? decoder.decode(BowlResult.self, from: body), result.valid, result.foreground || self.windowed {
                self.reply(connection, 200) { self.finish(result, nil) }
            } else if let message = try? decoder.decode([String: String].self, from: body)["error"] {
                self.reply(connection, 200) { self.finish(nil, String(message.prefix(160))) }
            } else { self.reply(connection, 400) { self.finish(nil, "Unexpected benchmark result") } }
        }
    }

    private func reply(_ connection: NWConnection, _ status: Int, _ type: String = "text/plain",
                       _ body: Data = Data(), complete: (() -> Void)? = nil) {
        let headers = [
            "HTTP/1.1 \(status) " + (status == 200 ? "OK" : "Error"),
            "Content-Type: \(type)", "Content-Length: \(body.count)",
            "Cache-Control: no-store", "X-Content-Type-Options: nosniff",
            "Referrer-Policy: no-referrer", "Connection: close",
            "Content-Security-Policy: default-src 'none'; script-src 'self'; style-src 'unsafe-inline'; worker-src 'self'; img-src 'self' blob: data:; connect-src 'self'; frame-ancestors 'none'; base-uri 'none'",
        ]
        let head = Data((headers.joined(separator: "\r\n") + "\r\n\r\n").utf8)
        connection.send(content: head + body, completion: .contentProcessed { _ in
            connection.cancel()
            complete?()
        })
    }
}
#endif
