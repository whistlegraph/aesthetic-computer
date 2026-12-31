// Gate.swift — Signal and the club's login through a gate (../gate), for the
// gate's owner.
//
// A gate is a computer whose signal-cli is a linked device of one person's
// Signal account. NCCd on another Mac signs in there with an aesthetic.computer
// login instead of linking this Mac too: Signal allows only five linked
// devices. The gate passes only the club's groups, as the same JSON lines the
// engine gives, so the rest of the app sees no difference. A gate that keeps
// its owner's club login (gate/nela.mjs) also signs this Mac's wiki and code in,
// and NCC's login page never shows.
//
// The aesthetic.computer login is Aesel's app at hi.aesthetic.computer (Auth0,
// PKCE), back to http://localhost:44233/callback from the browser, as on Linux
// (linux/src/aclogin.rs). The refresh token is kept in the login Keychain; the
// access token is kept in memory only, and renewed a minute before it runs out.

import AppKit
import CryptoKit
import Foundation
import Network
import WebKit

struct GateError: Error {
    let message: String
    var ended = false          // the aesthetic.computer login has ended: sign in again
}

// One request, waited for. Never on the main queue.
enum Net {
    static func send(_ req: URLRequest) throws -> (status: Int, data: Data) {
        let done = DispatchSemaphore(value: 0)
        var out: (Int, Data)?
        var failure: Error?
        URLSession.shared.dataTask(with: req) { d, r, e in
            if let e { failure = e } else { out = ((r as? HTTPURLResponse)?.statusCode ?? 0, d ?? Data()) }
            done.signal()
        }.resume()
        done.wait()
        if let failure { throw failure }
        return out ?? (0, Data())
    }
}

// ─── the aesthetic.computer login ───────────────────────────────────────────

enum ACLogin {
    static let auth = "https://hi.aesthetic.computer"
    static let clientId = "LVdZaMbyXctkGfZDnpzDATB5nR0ZhmMt"
    static let port: UInt16 = 44233
    static let redirect = "http://localhost:44233/callback"
    static let ended = "the aesthetic.computer login has ended; sign in again"
    enum Role { case gate, ask }
    private static func query(_ role: Role) -> [CFString: Any] {
        let service = Paths.id + (role == .gate ? ".ac" : ".ask")
        return [kSecClass: kSecClassGenericPassword, kSecAttrService: service, kSecAttrAccount: "refresh"]
    }

    static func kept(_ role: Role) -> String? {
        var q = query(role)
        q[kSecReturnData] = true
        var out: CFTypeRef?
        guard SecItemCopyMatching(q as CFDictionary, &out) == errSecSuccess, let d = out as? Data,
              let s = String(data: d, encoding: .utf8), !s.isEmpty else { return nil }
        return s
    }
    static func keep(_ refresh: String, role: Role) {
        let query = query(role)
        SecItemDelete(query as CFDictionary)
        var add = query
        add[kSecValueData] = Data(refresh.utf8)
        add[kSecAttrLabel] = role == .gate ? "NCCd aesthetic.computer login" : "NCCd Aesel login"
        SecItemAdd(add as CFDictionary, nil)
    }
    static func forget(_ role: Role = .gate) { SecItemDelete(query(role) as CFDictionary) }

    // The kept login. It is renewed on first use, not here, so a Mac that starts
    // offline still starts. Test aid: NCC_GATE_TOKEN is an access token, used as
    // it is and never kept.
    static func resume(_ role: Role = .gate) -> ACSession? {
        if role == .gate, let t = ProcessInfo.processInfo.environment["NCC_GATE_TOKEN"], !t.isEmpty { return ACSession(refresh: "", access: t) }
        return kept(role).map { ACSession(refresh: $0, role: role) }
    }

    static func token(_ body: [String: String]) throws -> [String: Any] {
        var req = URLRequest(url: URL(string: auth + "/oauth/token")!, timeoutInterval: 20)
        req.httpMethod = "POST"
        req.setValue("application/json", forHTTPHeaderField: "Content-Type")
        req.httpBody = try JSONSerialization.data(withJSONObject: body)
        let r: (status: Int, data: Data)
        do { r = try Net.send(req) } catch { throw GateError(message: "aesthetic.computer did not answer (\(error.localizedDescription))") }
        if [400, 401, 403].contains(r.status) { throw GateError(message: ended, ended: true) }
        guard r.status == 200, let j = try? JSONSerialization.jsonObject(with: r.data) as? [String: Any] else {
            throw GateError(message: "aesthetic.computer answered \(r.status)")
        }
        return j
    }
}

final class ACSession: @unchecked Sendable {
    private let lock = NSLock()
    private var access: String
    private var until: Date
    private var refresh: String

    private let role: ACLogin.Role
    init(refresh: String, access: String? = nil, role: ACLogin.Role = .gate) {
        self.role = role
        self.refresh = refresh
        self.access = access ?? ""
        until = access == nil ? .distantPast : Date().addingTimeInterval(3600)
    }

    fileprivate func remember() {
        if !refresh.isEmpty { ACLogin.keep(refresh, role: role) }
    }

    // Once signed out, a concurrent refresh cannot recreate the saved login.
    func signOut() {
        lock.lock()
        defer { lock.unlock() }
        access = ""
        refresh = ""
        ACLogin.forget(role)
    }

    // A token for the gate, renewed when it has less than a minute left. Blocking.
    func bearer() throws -> String {
        lock.lock()
        defer { lock.unlock() }
        if !access.isEmpty, Date().addingTimeInterval(60) < until { return access }
        guard !refresh.isEmpty else { throw GateError(message: ACLogin.ended, ended: true) }
        try adopt(ACLogin.token(["grant_type": "refresh_token", "client_id": ACLogin.clientId, "refresh_token": refresh]))
        return access
    }

    // The gate refused the token: the next bearer() asks for a new one.
    func stale() {
        lock.lock()
        access = ""
        lock.unlock()
    }

    fileprivate func adopt(_ t: [String: Any]) throws {
        guard let a = t["access_token"] as? String else { throw GateError(message: "aesthetic.computer gave no access token") }
        access = a
        until = Date().addingTimeInterval((t["expires_in"] as? Double) ?? 3600)
        // Auth0 may rotate the refresh token: the new one is kept.
        if let r = t["refresh_token"] as? String, r != refresh {
            refresh = r
            ACLogin.keep(r, role: role)
        }
    }
}

// Signing in: the browser goes to aesthetic.computer and comes back to this
// Mac's port 44233, where this waits (five minutes at most).
final class ACSignIn {
    let url: URL
    private let verifier: String
    private let state: String
    private let listener: NWListener
    private let q = DispatchQueue(label: "nccd.aclogin")
    private var done: ((Result<ACSession, GateError>) -> Void)?
    private var over = false, trading = false

    private static func b64(_ d: Data) -> String {
        d.base64EncodedString().replacingOccurrences(of: "+", with: "-").replacingOccurrences(of: "/", with: "_").replacingOccurrences(of: "=", with: "")
    }
    private static func random(_ n: Int) -> Data {
        var bytes = [UInt8](repeating: 0, count: n)
        _ = SecRandomCopyBytes(kSecRandomDefault, n, &bytes)
        return Data(bytes)
    }

    private let role: ACLogin.Role
    init(role: ACLogin.Role = .gate) throws {
        self.role = role
        verifier = Self.b64(Self.random(32))
        state = Self.b64(Self.random(16))
        let challenge = Self.b64(Data(SHA256.hash(data: Data(verifier.utf8))))
        var c = URLComponents(string: ACLogin.auth + "/authorize")!
        c.queryItems = [
            .init(name: "response_type", value: "code"), .init(name: "client_id", value: ACLogin.clientId),
            .init(name: "redirect_uri", value: ACLogin.redirect), .init(name: "scope", value: "openid profile email offline_access"),
            .init(name: "state", value: state), .init(name: "code_challenge", value: challenge),
            .init(name: "code_challenge_method", value: "S256"),
        ]
        url = c.url!
        let port = NWEndpoint.Port(rawValue: ACLogin.port)!
        let params = NWParameters.tcp
        params.requiredLocalEndpoint = .hostPort(host: "127.0.0.1", port: port)
        do { listener = try NWListener(using: params, on: port) } catch { throw Self.busy }
    }
    deinit { listener.cancel() }

    private static let busy = GateError(message: "port 44233 is in use: finish or close the other aesthetic.computer login (Aesel's) and try again")

    func start(done: @escaping (Result<ACSession, GateError>) -> Void) {
        self.done = done
        listener.stateUpdateHandler = { [weak self] s in
            if case .failed = s { self?.end(.failure(Self.busy)) }
        }
        listener.newConnectionHandler = { [weak self] conn in self?.serve(conn) }
        listener.start(queue: q)
        q.asyncAfter(deadline: .now() + 300) { [weak self] in self?.end(.failure(GateError(message: "the browser did not come back from aesthetic.computer"))) }
    }

    func cancel() { q.async { [weak self] in self?.end(.failure(GateError(message: "signing in was cancelled"))) } }

    private func serve(_ conn: NWConnection) {
        conn.start(queue: q)
        conn.receive(minimumIncompleteLength: 1, maximumLength: 16384) { [weak self] data, _, _, _ in
            let head = data.flatMap { String(data: $0, encoding: .utf8) } ?? ""
            let target = head.split(separator: " ").dropFirst().first.map(String.init) ?? ""
            let parts = URLComponents(string: "http://localhost" + target)
            func item(_ n: String) -> String? { parts?.queryItems?.first { $0.name == n }?.value }
            var page = "This is NCCd's sign-in address."
            var code: String?, refused: String?
            if let self, parts?.path == "/callback" {
                if item("state") != self.state {
                    page = "This is not the sign-in NCCd started."
                } else if let c = item("code") {
                    page = "Signed in. You can go back to NCCd."
                    code = c
                } else {
                    let why = item("error_description") ?? item("error") ?? "no code came back"
                    page = "Not signed in: " + why
                    refused = "aesthetic.computer said: " + why
                }
            }
            let safe = page.replacingOccurrences(of: "&", with: "&amp;").replacingOccurrences(of: "<", with: "&lt;")
            // The shared aesthetic.computer sign-in card; the inline rule is what shows when that sheet cannot be fetched.
            let body = "<!doctype html><meta charset=utf-8><meta name=viewport content=\"width=device-width,initial-scale=1\"><title>NCCd</title><style>body{font:16px ui-monospace,monospace;padding:2em}</style><link rel=stylesheet href=\"https://aesthetic.computer/auth0/page.css\"><body class=ac-page><main class=ac-card><p>\(safe)</p></main></body>"
            let reply = "HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: \(body.utf8.count)\r\nConnection: close\r\n\r\n" + body
            conn.send(content: Data(reply.utf8), completion: .contentProcessed { _ in conn.cancel() })
            if let code { self?.trade(code) } else if let refused { self?.end(.failure(GateError(message: refused))) }
        }
    }

    // The code for tokens; the refresh token is kept.
    private func trade(_ code: String) {
        guard !over, !trading else { return }
        trading = true
        let verifier = self.verifier, role = self.role
        DispatchQueue.global().async { [weak self] in
            let r: Result<ACSession, GateError>
            do {
                let t = try ACLogin.token(["grant_type": "authorization_code", "client_id": ACLogin.clientId,
                                           "code_verifier": verifier, "code": code, "redirect_uri": ACLogin.redirect])
                guard let refresh = t["refresh_token"] as? String else { throw GateError(message: "aesthetic.computer gave no refresh token") }
                let s = ACSession(refresh: refresh, role: role)
                try s.adopt(t)
                r = .success(s)
            } catch {
                r = .failure((error as? GateError) ?? GateError(message: error.localizedDescription))
            }
            self?.q.async { self?.end(r) }
        }
    }

    private func end(_ r: Result<ACSession, GateError>) {
        guard !over else { return }
        over = true
        if case .success(let session) = r { session.remember() }
        listener.cancel()
        let done = self.done
        self.done = nil
        DispatchQueue.main.async { done?(r) }
    }
}

// ─── the gate ───────────────────────────────────────────────────────────────

// Which gate this Mac uses, and the account it gave: Paths.root/gate.json.
enum GateFile {
    static var url: URL { Paths.root.appendingPathComponent("gate.json") }

    static func read() -> (base: String, account: SignalAccount?)? {
        guard let d = try? Data(contentsOf: url), let j = try? JSONSerialization.jsonObject(with: d) as? [String: String],
              let base = j["gate"], base.hasPrefix("https://") else { return nil }
        let account = j["uuid"].flatMap { $0.isEmpty ? nil : SignalAccount(number: j["number"] ?? "", uuid: $0) }
        return (base, account)
    }
    static func write(_ base: String, _ account: SignalAccount?) {
        var j = ["gate": base]
        if let account { j["uuid"] = account.uuid; j["number"] = account.number }
        guard let d = try? JSONSerialization.data(withJSONObject: j) else { return }
        try? d.write(to: url, options: .atomic)
        Vault.lock(url)
    }
    static func forget() { try? FileManager.default.removeItem(at: url) }
}

// "jasellite", from https://jasellite.aesthetic.computer/nccd
func gateName(_ base: String?) -> String {
    base.flatMap { URL(string: $0)?.host }.flatMap { $0.split(separator: ".").first.map(String.init) } ?? "the gate"
}

// The engine's side of a gate: the club's messages by long-poll, requests by
// POST, pictures and files fetched into the attachments folder before their
// message is handed on. Lines go to `onLine` on the main queue, as the engine's do.
final class GateClient {
    let base: String
    let session: ACSession
    var onLine: ((Data) -> Void)?
    private let q = DispatchQueue(label: "nccd.gate")
    private let lock = NSLock()
    private var stopped = false, ready = false

    init(base: String, session: ACSession) {
        self.base = base.hasSuffix("/") ? String(base.dropLast()) : base
        self.session = session
    }

    var name: String { gateName(base) }

    func start() { q.async { [weak self] in self?.poll() } }
    func stop() { lock.lock(); stopped = true; lock.unlock() }
    // The app has its circles: the messages may come now.
    func circlesReady() { lock.lock(); ready = true; lock.unlock() }
    private var isStopped: Bool { lock.lock(); defer { lock.unlock() }; return stopped }
    private var isReady: Bool { lock.lock(); defer { lock.unlock() }; return ready }

    // One request with the login; a refused token is renewed once. Blocking.
    func fetch(_ path: String, body: Any? = nil, timeout: TimeInterval = 45) throws -> Data {
        for first in [true, false] {
            let bearer = try session.bearer()
            var req = URLRequest(url: URL(string: base + path)!, timeoutInterval: timeout)
            req.setValue("Bearer " + bearer, forHTTPHeaderField: "Authorization")
            if let body {
                req.httpMethod = "POST"
                req.setValue("application/json", forHTTPHeaderField: "Content-Type")
                req.httpBody = try JSONSerialization.data(withJSONObject: body)
            }
            let r: (status: Int, data: Data)
            do { r = try Net.send(req) } catch { throw GateError(message: "\(name) did not answer (\(error.localizedDescription))") }
            if r.status == 200 { return r.data }
            if r.status == 401 {
                if first { session.stale(); continue }
                throw GateError(message: "\(name) did not take this aesthetic.computer login", ended: true)
            }
            throw GateError(message: "\(name) answered \(r.status)")
        }
        throw GateError(message: "\(name) did not take this aesthetic.computer login", ended: true)
    }

    func call(_ method: String, _ params: [String: Any], done: @escaping (Result<Any, SignalEngine.EngineError>) -> Void) {
        DispatchQueue.global().async { [weak self] in
            guard let self else { return }
            let r: Result<Any, SignalEngine.EngineError>
            do {
                let d = try self.fetch("/rpc", body: ["jsonrpc": "2.0", "id": "1", "method": method, "params": params], timeout: 90)
                let j = (try? JSONSerialization.jsonObject(with: d) as? [String: Any]) ?? [:]
                if let e = j["error"] as? [String: Any] {
                    r = .failure(.init(message: (e["message"] as? String) ?? "\(self.name) refused \(method)"))
                } else {
                    r = .success(j["result"] ?? NSNull())
                }
            } catch {
                r = .failure(.init(message: (error as? GateError)?.message ?? error.localizedDescription))
            }
            DispatchQueue.main.async { done(r) }
        }
    }

    // The owner's club login, if the gate keeps one: the cookies of the wiki,
    // Authentik and the forge. nil when it keeps none.
    func nela(fresh: Bool = false, done: @escaping (Result<[HTTPCookie]?, GateError>) -> Void) {
        DispatchQueue.global().async { [weak self] in
            guard let self else { return }
            let r: Result<[HTTPCookie]?, GateError>
            do {
                let d = try self.fetch("/nela" + (fresh ? "?fresh=1" : ""), timeout: 90)
                let j = (try? JSONSerialization.jsonObject(with: d) as? [String: Any]) ?? [:]
                r = .success(((j["cookies"] as? [[String: Any]]) ?? []).compactMap(Self.cookie))
            } catch let e as GateError where e.message.hasSuffix("answered 404") {
                r = .success(nil)
            } catch {
                r = .failure((error as? GateError) ?? GateError(message: error.localizedDescription))
            }
            DispatchQueue.main.async { done(r) }
        }
    }

    // A cookie as the gate gives it ({name, value, domain, hostOnly, path, expires, secure, httpOnly, sameSite}).
    static func cookie(_ c: [String: Any]) -> HTTPCookie? {
        guard let name = c["name"] as? String, let value = c["value"] as? String, let domain = c["domain"] as? String else { return nil }
        var p: [HTTPCookiePropertyKey: Any] = [
            .name: name, .value: value, .path: (c["path"] as? String) ?? "/",
            // a leading dot makes it the domain's and its subdomains' (Domain=); none, the host's alone
            .domain: (c["hostOnly"] as? Bool ?? true) ? domain : "." + domain,
        ]
        if let t = c["expires"] as? Double { p[.expires] = Date(timeIntervalSince1970: t) }
        if c["secure"] as? Bool == true { p[.secure] = "TRUE" }
        if c["httpOnly"] as? Bool == true { p[HTTPCookiePropertyKey("HttpOnly")] = "TRUE" }
        switch (c["sameSite"] as? String)?.lowercased() {
        case "lax": p[.sameSitePolicy] = HTTPCookieStringPolicy.sameSiteLax
        case "strict": p[.sameSitePolicy] = HTTPCookieStringPolicy.sameSiteStrict
        default: break
        }
        return HTTPCookie(properties: p)
    }

    private func say(_ method: String, _ params: [String: Any] = [:]) {
        guard let d = try? JSONSerialization.data(withJSONObject: ["jsonrpc": "2.0", "method": method, "params": params]) else { return }
        hand(d)
    }
    private func hand(_ line: Data) {
        DispatchQueue.main.async { [weak self] in
            guard let self, !self.isStopped else { return }
            self.onLine?(line)
        }
    }

    // Who the account is, then the club's messages as they come.
    private func poll() {
        var wait: Double = 2, offline = false
        func pause(_ why: String) -> Bool {          // false: stopped meanwhile
            if !offline { offline = true; say("offline", ["reason": why]) }
            for _ in 0..<Int(wait * 10) {
                if isStopped { return false }
                Thread.sleep(forTimeInterval: 0.1)
            }
            wait = min(wait * 2, 30)
            return !isStopped
        }
        while !isStopped {
            do {
                let hello = (try JSONSerialization.jsonObject(with: fetch("/hello", timeout: 20)) as? [String: Any]) ?? [:]
                say("account", ["uuid": hello["uuid"] ?? "", "number": hello["number"] ?? ""])
                break
            } catch let e as GateError where e.ended {
                return say("exit", ["reason": e.message])
            } catch {
                if !pause((error as? GateError)?.message ?? error.localizedDescription) { return }
            }
        }
        while !isStopped, !isReady { Thread.sleep(forTimeInterval: 0.1) }
        var after = 0, caughtUp = false
        while !isStopped {
            do {
                let d = try fetch("/events?after=\(after)", timeout: 45)
                guard let j = try JSONSerialization.jsonObject(with: d) as? [String: Any] else { continue }
                for e in (j["events"] as? [Any]) ?? [] {
                    let line: Data
                    if let s = e as? String { line = Data(s.utf8) } else if let o = try? JSONSerialization.data(withJSONObject: e) { line = o } else { continue }
                    fetchFiles(line)
                    hand(line)
                }
                if let seq = (j["seq"] as? NSNumber)?.intValue { after = seq }
                if offline || !caughtUp {
                    offline = false
                    wait = 2
                    caughtUp = true
                    say("caughtUp")
                }
            } catch let e as GateError where e.ended {
                return say("exit", ["reason": e.message])
            } catch {
                if !pause((error as? GateError)?.message ?? error.localizedDescription) { return }
            }
        }
    }

    // A message's pictures and files, into the attachments folder (as the engine puts them).
    private func fetchFiles(_ line: Data) {
        guard let j = try? JSONSerialization.jsonObject(with: line) as? [String: Any],
              let env = (j["params"] as? [String: Any])?["envelope"] as? [String: Any] else { return }
        let m = (env["dataMessage"] as? [String: Any]) ?? ((env["syncMessage"] as? [String: Any])?["sentMessage"] as? [String: Any])
        let dir = Config.shared.signalConfigDir.appendingPathComponent("attachments")
        try? FileManager.default.createDirectory(at: dir, withIntermediateDirectories: true)
        for a in (m?["attachments"] as? [[String: Any]]) ?? [] {
            guard let id = a["id"] as? String, !id.isEmpty, !id.hasPrefix("."),
                  id.allSatisfy({ $0.isASCII && ($0.isLetter || $0.isNumber || "._-".contains($0)) }) else { continue }
            let path = dir.appendingPathComponent(id)
            if FileManager.default.fileExists(atPath: path.path) || isStopped { continue }
            guard let d = try? fetch("/attachment/" + id, timeout: 120), d.count <= 200 << 20 else { continue }
            try? d.write(to: path, options: .atomic)
            Vault.lock(path)
        }
    }
}
