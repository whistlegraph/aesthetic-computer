import Foundation
import Security

@main struct NotebookProtectionChecks {
    static func main() throws {
        let root = FileManager.default.temporaryDirectory.appendingPathComponent(UUID().uuidString)
        let service = "computer.aesthetic.aesel.test." + UUID().uuidString
        let query: [String: Any] = [kSecClass as String: kSecClassGenericPassword, kSecAttrService as String: service]
        defer {
            SecItemDelete(query as CFDictionary)
            try? FileManager.default.removeItem(at: root)
        }
        try FileManager.default.createDirectory(at: root, withIntermediateDirectories: true)
        let primary = root.appendingPathComponent("session.json")
        let backup = root.appendingPathComponent("session.previous.json")
        func load() -> SessionStore {
            SessionStore(directory: root, tokenService: service, protectCheckpoints: true)
        }
        func mustReject(_ store: SessionStore) {
            precondition(store.issue != nil && store.seedJSON() == nil)
            do { try store.write(key: "draft", value: "do not overwrite"); preconditionFailure() } catch {}
        }
        let legacy = try JSONEncoder().encode([
            "draft": "private-first",
            "session": #"{"threadID":"draft-one","token":"legacy-secret","refresh_token":"legacy-refresh"}"#,
        ])
        try legacy.write(to: primary)
        try legacy.write(to: backup)
        let migrated = load()
        precondition(migrated.issue == nil)
        let seed = migrated.seedJSON()!
        precondition(seed.contains("private-first") && seed.contains("draft-one") && !seed.contains("legacy-"))
        for file in [primary, backup] {
            let bytes = try Data(contentsOf: file)
            precondition(bytes.range(of: Data("private-first".utf8)) == nil)
            precondition(bytes.range(of: Data("legacy-secret".utf8)) == nil)
        }
        try migrated.write(key: "draft", value: "private-second")
        migrated.clearToken()
        precondition(load().seedJSON()!.contains("private-second"), "Sign-out lost the notebook key")
        let good = try Data(contentsOf: primary)
        let prior = try Data(contentsOf: backup)
        precondition(good.range(of: Data("private-second".utf8)) == nil)
        precondition(prior.range(of: Data("private-first".utf8)) == nil)
        var damaged = good
        damaged[damaged.count - 1] ^= 1
        try damaged.write(to: primary)
        let recovered = load()
        precondition(recovered.issue != nil && recovered.seedJSON()!.contains("private-first"))
        try recovered.write(key: "draft", value: "private-third")
        precondition(load().seedJSON()!.contains("private-third"))

        // Neither switching generations nor putting back old JSON authenticates.
        try prior.write(to: primary)
        try good.write(to: backup)
        mustReject(load())
        try legacy.write(to: primary)
        try legacy.write(to: backup)
        mustReject(load())
        precondition(try! Data(contentsOf: primary) == legacy)
        try good.write(to: primary)
        try prior.write(to: backup)
        precondition(SecItemDelete(query as CFDictionary) == errSecSuccess)
        mustReject(load())
        precondition(try! Data(contentsOf: primary) == good)
        precondition(try! Data(contentsOf: backup) == prior)
        print("Encrypted notebook migration, recovery, tamper rejection and key loss checks passed")
    }
}
